# =============================================================================
# 03_stage2_tidymodels_stack.R - Stage 2: will next season be a bargain?
# -----------------------------------------------------------------------------
# Outcome   : bargain (factor) = realized-season fair value > AAV (Stage 1)
# Data      : contract-seasons 2021-22 .. 2025-26, 75% train players / 25% test
# Resampling: 10-fold CV repeated 5 times, grouped by player (same folds for
#             every model, which stacking requires)
# Models    : null | logistic regression (base) | lasso logistic |
#             random forest | XGBoost | stacked ensemble of all four
#             (meta-learner = non-negative lasso LOGISTIC regression)
# =============================================================================
source("analysis/00_setup.R")
future::plan(future::multisession, workers = 2)

seasons <- readRDS(file.path(PROC_DIR, "seasons_stage2.rds"))
lab     <- filter(seasons, labeled)
train2  <- filter(lab, set == "train")
split2  <- make_splits(list(analysis   = which(lab$set == "train"),
                            assessment = which(lab$set == "test")), data = lab)
score   <- filter(seasons, set == "score")

set.seed(SEED)
folds2 <- group_vfold_cv(train2, group = pkey, v = 10, repeats = 5)
saveRDS(folds2, file.path(PROC_DIR, "folds_stage2.rds"))

mets2 <- metric_set(roc_auc, accuracy, brier_class, mn_log_loss)

# ---- Recipes ---------------------------------------------------------------
# Base: the interpretable predictor set (original + VORP, xRAPM, OWS, assists)
rec_base <- recipe(bargain ~ ., data = select(lab, bargain, all_of(BASE_VARS))) |>
  step_impute_median(all_numeric_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_corr(all_numeric_predictors(), threshold = 0.9) |>
  step_normalize(all_numeric_predictors())

# Full: every engineered feature (per-36 rates, ratings, availability flags)
rec_full <- recipe(bargain ~ ., data = select(lab, bargain, all_of(FULL_VARS))) |>
  step_impute_median(all_numeric_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_corr(all_numeric_predictors(), threshold = 0.9) |>
  step_normalize(all_numeric_predictors())

# ---- Model specifications ------------------------------------------------------
spec_null  <- null_model() |> set_engine("parsnip") |> set_mode("classification")
spec_glm   <- logistic_reg() |> set_engine("glm")
spec_lasso <- logistic_reg(penalty = tune(), mixture = 1) |> set_engine("glmnet")
spec_rf    <- rand_forest(mtry = tune(), min_n = tune(), trees = 500) |>
  set_engine("ranger", importance = "impurity") |> set_mode("classification")
spec_xgb   <- boost_tree(trees = 500, tree_depth = tune(), learn_rate = tune(),
                         min_n = tune(), mtry = tune(), sample_size = tune()) |>
  set_engine("xgboost") |> set_mode("classification")

wfs <- list(
  null     = workflow(rec_base, spec_null),
  logistic = workflow(rec_base, spec_glm),
  lasso    = workflow(rec_full, spec_lasso),
  rf       = workflow(rec_full, spec_rf),
  xgb      = workflow(rec_full, spec_xgb)
)

n_full <- ncol(bake(prep(rec_full), new_data = NULL)) - 1

grids <- list(
  lasso = grid_regular(penalty(range = c(-4, 0)), levels = 30),
  rf    = grid_space_filling(mtry(c(2, n_full)), min_n(c(2, 30)), size = 10),
  xgb   = grid_space_filling(tree_depth(c(2, 6)), learn_rate(c(-3, -1)), min_n(c(2, 30)),
                             mtry(c(2, n_full)), sample_prop(c(0.5, 1)), size = 15)
)

ctrl_grid <- control_stack_grid()
ctrl_res  <- control_stack_resamples()

t0 <- Sys.time()
res <- list(
  null     = fit_resamples(wfs$null,     folds2, metrics = mets2, control = ctrl_res),
  logistic = fit_resamples(wfs$logistic, folds2, metrics = mets2, control = ctrl_res),
  lasso    = tune_grid(wfs$lasso, folds2, grid = grids$lasso, metrics = mets2, control = ctrl_grid),
  rf       = tune_grid(wfs$rf,    folds2, grid = grids$rf,    metrics = mets2, control = ctrl_grid),
  xgb      = tune_grid(wfs$xgb,   folds2, grid = grids$xgb,   metrics = mets2, control = ctrl_grid)
)
cat("Resampling took", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

# ---- CV results: best configuration of each model ---------------------------
best_cfg <- map(res, ~ if (".config" %in% names(collect_metrics(.x)) &&
                           n_distinct(collect_metrics(.x)$.config) > 1)
                         select_best(.x, metric = "roc_auc") else NULL)

cv_tbl <- imap_dfr(res, function(r, nm) {
  m <- collect_metrics(r)
  if (!is.null(best_cfg[[nm]])) m <- semi_join(m, best_cfg[[nm]], by = ".config")
  m |> select(.metric, mean, std_err) |> mutate(model = nm)
})

# ---- Test set: refit best config on all training rows, score once -------------
final_wfs <- imap(wfs, ~ if (is.null(best_cfg[[.y]])) .x else finalize_workflow(.x, best_cfg[[.y]]))
lfits     <- map(final_wfs, ~ last_fit(.x, split2, metrics = mets2))
test_tbl  <- imap_dfr(lfits, ~ collect_metrics(.x) |> select(.metric, .estimate) |> mutate(model = .y))
test_pred <- imap_dfr(lfits, ~ collect_predictions(.x) |>
                        transmute(model = .y, .row, bargain, p_bargain = .pred_bargain))

# ---- Stacked ensemble --------------------------------------------------------
set.seed(SEED)
model_stack <- stacks() |>
  add_candidates(res$logistic, name = "logistic") |>
  add_candidates(res$lasso,    name = "lasso") |>
  add_candidates(res$rf,       name = "rf") |>
  add_candidates(res$xgb,      name = "xgb") |>
  blend_predictions(metric = metric_set(roc_auc), times = 25) |>
  fit_members()

stack_weights <- collect_parameters(model_stack, "logistic") |> select(member, coef) |>
  bind_rows(collect_parameters(model_stack, "lasso") |> select(member, coef),
            collect_parameters(model_stack, "rf")    |> select(member, coef),
            collect_parameters(model_stack, "xgb")   |> select(member, coef)) |>
  filter(coef != 0) |> arrange(desc(coef))
print(stack_weights)

test_df    <- testing(split2)
stack_test <- predict(model_stack, test_df, type = "prob") |>
  bind_cols(select(test_df, bargain)) |>
  mutate(model = "stack", .row = which(lab$set == "test"), p_bargain = .pred_bargain)
test_pred <- bind_rows(test_pred, select(stack_test, model, .row, bargain, p_bargain))

# the stack's own resampled estimate: blend_predictions() bootstraps the
# out-of-fold member predictions 25 times for every penalty; we report the AUC at
# the chosen penalty (slightly optimistic - the weights were chosen on them)
stack_cv <- model_stack$metrics |>
  filter(.metric == "roc_auc", penalty == model_stack$penalty$penalty) |>
  transmute(.metric, mean, std_err, model = "stack")
cv_tbl <- bind_rows(cv_tbl, stack_cv)

# ---- Scores for the 2026-27 contracts --------------------------------------
score_pred <- imap_dfc(lfits[c("logistic", "lasso", "rf", "xgb")], function(lf, nm) {
  tibble(!!paste0("p_", nm) := predict(extract_workflow(lf), score, type = "prob")$.pred_bargain)
}) |>
  mutate(p_stack = predict(model_stack, score, type = "prob")$.pred_bargain)

# ---- Interpretation pieces -----------------------------------------------------
glm_coefs   <- tidy(extract_workflow(lfits$logistic)) |> filter(term != "(Intercept)")
lasso_coefs <- tidy(extract_workflow(lfits$lasso)) |> filter(term != "(Intercept)", estimate != 0)
rf_imp      <- extract_fit_engine(lfits$rf)$variable.importance |>
  enframe("term", "importance") |> arrange(desc(importance))

save_rds(list(cv = cv_tbl, test = test_tbl, test_pred = test_pred,
              best_cfg = best_cfg, stack_weights = stack_weights,
              score_pred = bind_cols(select(score, row_id), score_pred),
              glm_coefs = glm_coefs, lasso_coefs = lasso_coefs, rf_imp = rf_imp,
              lasso_path = collect_metrics(res$lasso)),
         "stage2_tidymodels")

print(cv_tbl |> filter(.metric %in% c("roc_auc", "accuracy")) |>
        pivot_wider(names_from = .metric, values_from = c(mean, std_err)))
print(test_tbl |> pivot_wider(names_from = .metric, values_from = .estimate))
print(stack_test |> roc_auc(bargain, p_bargain))
print(stack_cv)
