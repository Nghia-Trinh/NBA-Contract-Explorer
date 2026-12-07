# =============================================================================
# 04_pretrained_lasso.R - pretraining with the lasso (ptLasso)
# -----------------------------------------------------------------------------
# Idea (Craig et al., 2025): contracts come in groups whose pay is set in
# different ways. We use two groups:
#   Homegrown  : rookie-scale deals and early extensions with the same team
#   Open market: veteran free agents and minimum contracts (bid on by 30 teams)
#   1. "Pretrain" one lasso logistic regression on ALL contracts (overall model)
#   2. Fine-tune one lasso per contract group, starting from the overall model:
#      its linear predictor enters as an offset weighted by (1 - alpha), and
#      the variables it selected get a smaller penalty.
#   alpha = 0 -> overall model only, alpha = 1 -> fully separate group models;
#   alpha is chosen by cross-validation (cv.ptLasso).
# We evaluate the overall, separate and pretrained models on the SAME 50 player-
# grouped folds as the tidymodels candidates, then once on the test set.
# =============================================================================
source("analysis/00_setup.R")

seasons <- readRDS(file.path(PROC_DIR, "seasons_stage2.rds"))
folds2  <- readRDS(file.path(PROC_DIR, "folds_stage2.rds"))
lab     <- filter(seasons, labeled)
train2  <- filter(lab, set == "train")
test2   <- filter(lab, set == "test")
score   <- filter(seasons, set == "score")

# Two pretraining groups. Four contract types would leave the rookie (5 non-
# bargains in training) and minimum (0) groups with too few failures to
# fine-tune, so types are pooled by how the pay is set.
pt_group <- function(ct) factor(if_else(ct %in% c("Rookie scale", "Extension"),
                                        "Homegrown", "Open market"),
                                levels = c("Homegrown", "Open market"))

PT_VARS <- setdiff(FULL_VARS, "contract_type")    # groups enter as group intercepts
rec_pt <- recipe(bargain ~ ., data = select(lab, bargain, all_of(PT_VARS))) |>
  step_impute_median(all_numeric_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_corr(all_numeric_predictors(), threshold = 0.9) |>
  step_normalize(all_numeric_predictors())

to_xy <- function(prepped, df) {
  baked <- bake(prepped, new_data = df)
  list(x = as.matrix(select(baked, -bargain)),
       y = as.integer(df$bargain == "bargain"),
       g = as.integer(pt_group(df$contract_type)))
}

ALPHAS <- seq(0, 1, by = 0.2)

# Inner CV folds are stratified by group x outcome: the rookie group has only a
# handful of non-bargains, and a random fold could leave a group with none.
strat_folds <- function(g, y, k = 5) {
  f <- integer(length(y))
  for (cell in split(seq_along(y), interaction(g, y, drop = TRUE))) {
    f[cell] <- sample(rep_len(seq_len(k), length(cell)))
  }
  f
}

fit_pt <- function(tr, seed) {
  set.seed(seed)
  cv.ptLasso(tr$x, tr$y, groups = tr$g, family = "binomial",
             type.measure = "deviance", alphalist = ALPHAS,
             foldid = strat_folds(tr$g, tr$y))
}

predict_pt <- function(fit, te) {
  p <- predict(fit, xtest = te$x, groupstest = te$g, type = "response",
               alphatype = "fixed")
  tibble(overall = as.numeric(p$yhatoverall),
         separate = as.numeric(p$yhatind),
         pretrained = as.numeric(p$yhatpre))
}

auc_vec <- function(y, p) roc_auc_vec(factor(y, levels = c(1, 0)), p)
acc_vec <- function(y, p) mean((p >= 0.5) == (y == 1))

# ---- Cross-validation on the shared folds ------------------------------------
cv_rows <- map_dfr(seq_len(nrow(folds2)), function(i) {
  sp <- folds2$splits[[i]]
  an <- analysis(sp); as <- assessment(sp)
  prepped <- prep(rec_pt, training = an)
  tr <- to_xy(prepped, an); te <- to_xy(prepped, as)
  fit <- fit_pt(tr, SEED + i)
  pr  <- predict_pt(fit, te)
  imap_dfr(pr, ~ tibble(model = .y, roc_auc = auc_vec(te$y, .x),
                        accuracy = acc_vec(te$y, .x),
                        brier_class = mean((.x - te$y)^2))) |>
    mutate(resample = i, alphahat = fit$alphahat)
})

pt_cv <- cv_rows |>
  pivot_longer(c(roc_auc, accuracy, brier_class), names_to = ".metric") |>
  group_by(model, .metric) |>
  summarise(mean = mean(value), std_err = sd(value) / sqrt(n()), .groups = "drop")
print(pt_cv |> pivot_wider(names_from = .metric, values_from = c(mean, std_err)))
cat("alpha chosen across folds:\n"); print(table(cv_rows$alphahat[cv_rows$model == "pretrained"]))

# ---- Final fit on all training rows, test once --------------------------------
prepped <- prep(rec_pt, training = train2)
tr <- to_xy(prepped, train2); te <- to_xy(prepped, test2); sc <- to_xy(prepped, score)
pt_fit <- fit_pt(tr, SEED)
cat("final alphahat =", pt_fit$alphahat, "\n")

pr_test <- predict_pt(pt_fit, te)
pt_test <- imap_dfr(pr_test, ~ tibble(model = .y, roc_auc = auc_vec(te$y, .x),
                                      accuracy = acc_vec(te$y, .x),
                                      brier_class = mean((.x - te$y)^2)))
print(pt_test)

# coefficients: overall (pretrained) model and each group's fine-tuned model
pt_coefs <- tryCatch({
  best <- pt_fit$fit[[which(ALPHAS == pt_fit$alphahat)]]
  ov  <- coef(best$fitoverall, s = best$fitoverall.lambda %||% "lambda.1se")
  overall <- tibble(term = rownames(ov), overall = as.numeric(ov))
  pre <- map2_dfr(best$fitpre, levels(pt_group(character(0))), function(f, nm) {
    cc <- coef(f, s = "lambda.min")
    tibble(term = rownames(cc), group = nm, fine_tune = as.numeric(cc))
  }) |> pivot_wider(names_from = group, values_from = fine_tune)
  left_join(overall, pre, by = "term") |> filter(term != "(Intercept)")
}, error = function(e) { message("coef extraction: ", conditionMessage(e)); NULL })

save_rds(list(cv = pt_cv, cv_rows = cv_rows, test = pt_test,
              test_pred = bind_cols(test2 |> select(row_id, bargain), pr_test),
              score_pred = tibble(row_id = score$row_id,
                                  p_ptlasso = predict_pt(pt_fit, sc)$pretrained),
              alphahat = pt_fit$alphahat, coefs = pt_coefs,
              groups = levels(pt_group(character(0)))),
         "stage2_ptlasso")
