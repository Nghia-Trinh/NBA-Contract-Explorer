# =============================================================================
# 02_stage1_fair_value.R - Stage 1: what is a player's production worth?
# -----------------------------------------------------------------------------
# Outcome  : log(AAV) of each market signing (veteran FA, extension, minimum)
# Predictors: platform-year ORIGINAL metrics + age + position + signing season
#            (the signing season absorbs salary-cap growth, 2021 -> 2026)
# Model    : linear regression (lm) vs. a null model that predicts mean log(AAV)
# Resampling: 10-fold CV repeated 5 times, grouped by player, on the 75% train
# Output   : the fitted fair-value workflow, CV/test metrics, and two new
#            columns for Stage 2:
#              fv_gap  = fair value of LAST season's stats - log(AAV)
#              bargain = fair value of the REALIZED season  >  AAV
# =============================================================================
source("analysis/00_setup.R")

signings <- readRDS(file.path(PROC_DIR, "signings.rds"))
seasons  <- readRDS(file.path(PROC_DIR, "seasons.rds"))

STAGE1_VARS <- c("age_in_season", "pos_group", "market_season", ORIGINAL_STATS)

train1 <- filter(signings, set == "train")
split1 <- make_splits(list(analysis   = which(signings$set == "train"),
                           assessment = which(signings$set == "test")),
                      data = signings)

# ---- Recipe ---------------------------------------------------------------
rec_stage1 <- recipe(log_aav ~ ., data = select(signings, log_aav, all_of(STAGE1_VARS))) |>
  step_impute_median(all_numeric_predictors()) |>
  step_dummy(pos_group) |>
  step_zv(all_predictors()) |>
  step_corr(all_numeric_predictors(), threshold = 0.9) |>
  step_normalize(all_numeric_predictors())

wf_lm   <- workflow(rec_stage1, linear_reg() |> set_engine("lm"))
wf_null <- workflow(rec_stage1, null_model() |> set_engine("parsnip") |> set_mode("regression"))

set.seed(SEED)
folds1 <- group_vfold_cv(train1, group = pkey, v = 10, repeats = 5)

ctrl  <- control_resamples(save_pred = TRUE)
mets1 <- metric_set(rmse, rsq)
cv_lm   <- fit_resamples(wf_lm,   folds1, metrics = mets1, control = ctrl)
cv_null <- fit_resamples(wf_null, folds1, metrics = metric_set(rmse), control = ctrl)

# RMSE in $M: back-transform each out-of-fold prediction, then average per fold
dollar_rmse <- function(cv) {
  collect_predictions(cv) |>
    group_by(id, id2) |>
    summarise(rmse_m = sqrt(mean((exp(.pred) - exp(log_aav))^2)) / 1e6, .groups = "drop") |>
    summarise(mean = mean(rmse_m), se = sd(rmse_m) / sqrt(n()))
}

final1 <- last_fit(wf_lm, split1, metrics = mets1)
test_pred1 <- collect_predictions(final1)
fit1 <- extract_workflow(final1)

stage1_metrics <- tibble(
  model     = c("Null (mean log AAV)", "Linear regression"),
  cv_rmse_log  = c(collect_metrics(cv_null)$mean[1],
                   filter(collect_metrics(cv_lm), .metric == "rmse")$mean),
  cv_rsq       = c(NA, filter(collect_metrics(cv_lm), .metric == "rsq")$mean),
  cv_rmse_musd = c(dollar_rmse(cv_null)$mean, dollar_rmse(cv_lm)$mean),
  test_rmse_log = c(sqrt(mean((mean(train1$log_aav) - test_pred1$log_aav)^2)),
                    filter(collect_metrics(final1), .metric == "rmse")$.estimate),
  test_rsq     = c(NA, filter(collect_metrics(final1), .metric == "rsq")$.estimate),
  test_rmse_musd = c(sqrt(mean((exp(mean(train1$log_aav)) - exp(test_pred1$log_aav))^2)) / 1e6,
                     sqrt(mean((exp(test_pred1$.pred) - exp(test_pred1$log_aav))^2)) / 1e6)
)
print(stage1_metrics, width = Inf)

stage1_coefs <- tidy(fit1) |> filter(term != "(Intercept)") |> arrange(desc(abs(estimate)))
print(stage1_coefs)

# ---- Use the fitted Stage 1 model to build Stage 2 columns -------------------
fair_value <- function(df) predict(fit1, new_data = df)$.pred

prior_input <- seasons |> mutate(market_season = season_start)
real_input  <- seasons |>
  mutate(market_season = season_start) |>
  select(-all_of(ORIGINAL_STATS)) |>
  rename_with(~ sub("^real_", "", .x), starts_with("real_") & !matches("real_age|real_pos"))

seasons <- seasons |>
  mutate(
    fv_log_prior = fair_value(prior_input),         # value of the stats he brings in
    fv_gap       = fv_log_prior - log_aav,          # > 0: paid less than last year's worth
    fv_log_real  = if_else(labeled, fair_value(real_input), NA_real_),
    bargain_num  = as.integer(fv_log_real > log_aav),
    bargain      = factor(if_else(bargain_num == 1, "bargain", "not_bargain"),
                          levels = c("bargain", "not_bargain")),
    fair_value_prior = exp(fv_log_prior),
    fair_value_real  = exp(fv_log_real)
  )

cat("\nBargain rate (labeled rows):\n")
print(seasons |> filter(labeled) |> count(set, bargain) |> group_by(set) |> mutate(p = n / sum(n)))
print(seasons |> filter(labeled) |> group_by(contract_type) |> summarise(n = n(), bargain_rate = mean(bargain_num)))

saveRDS(seasons, file.path(PROC_DIR, "seasons_stage2.rds"))
save_rds(list(metrics = stage1_metrics, coefs = stage1_coefs,
              test_pred = test_pred1, fit = butcher::butcher(fit1)), "stage1")
