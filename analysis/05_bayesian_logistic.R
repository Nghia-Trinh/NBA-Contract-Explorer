# =============================================================================
# 05_bayesian_logistic.R - Bayesian logistic regression (rstanarm)
# -----------------------------------------------------------------------------
# Same predictors and recipe as the base logistic regression, so the only
# change is the estimation: weakly-informative Normal(0, 1) priors on the
# standardized coefficients (a ridge-like shrinkage - the same idea that turns
# plus-minus into regularized APM / xRAPM), fit with MCMC.
# What it adds for a front office: a credible interval around every player's
# P(bargain), and a price "what-if" that carries the uncertainty with it.
# =============================================================================
source("analysis/00_setup.R")
options(mc.cores = 2)

seasons <- readRDS(file.path(PROC_DIR, "seasons_stage2.rds"))
folds2  <- readRDS(file.path(PROC_DIR, "folds_stage2.rds"))
lab     <- filter(seasons, labeled)
train2  <- filter(lab, set == "train")
test2   <- filter(lab, set == "test")
score   <- filter(seasons, set == "score")

rec_base <- recipe(bargain ~ ., data = select(lab, bargain, all_of(BASE_VARS))) |>
  step_impute_median(all_numeric_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_corr(all_numeric_predictors(), threshold = 0.9) |>
  step_normalize(all_numeric_predictors())

baked_df <- function(prepped, df) {
  bake(prepped, new_data = df) |>
    mutate(y = as.integer(bargain == "bargain")) |>
    select(-bargain)
}

PRIOR    <- normal(0, 1)
PRIOR_IC <- normal(0, 2.5)

fit_bayes <- function(d, chains = 4, iter = 2000, seed = SEED) {
  stan_glm(y ~ ., data = d, family = binomial(link = "logit"),
           prior = PRIOR, prior_intercept = PRIOR_IC,
           chains = chains, iter = iter, seed = seed, refresh = 0)
}

auc_vec <- function(y, p) roc_auc_vec(factor(y, levels = c(1, 0)), p)

# ---- Cross-validation on the shared folds (2 chains x 1000 to keep it quick) --
cv_rows <- map_dfr(seq_len(nrow(folds2)), function(i) {
  sp <- folds2$splits[[i]]
  prepped <- prep(rec_base, training = analysis(sp))
  tr <- baked_df(prepped, analysis(sp)); te <- baked_df(prepped, assessment(sp))
  fit <- fit_bayes(tr, chains = 2, iter = 1000, seed = SEED + i)
  p <- colMeans(posterior_epred(fit, newdata = te))
  tibble(resample = i, roc_auc = auc_vec(te$y, p), accuracy = mean((p >= .5) == (te$y == 1)),
         brier_class = mean((p - te$y)^2))
})
bayes_cv <- cv_rows |>
  pivot_longer(-resample, names_to = ".metric") |>
  group_by(.metric) |>
  summarise(mean = mean(value), std_err = sd(value) / sqrt(n()), .groups = "drop") |>
  mutate(model = "bayes_logistic")
print(bayes_cv)

# ---- Final fit on the training players, test once -----------------------------
prepped <- prep(rec_base, training = train2)
tr <- baked_df(prepped, train2); te <- baked_df(prepped, test2)
sc <- baked_df(prepped, score) |> mutate(y = 0L)   # 2026-27 rows: outcome unknown, placeholder only
fit <- fit_bayes(tr)
print(summary(fit, probs = c(.05, .5, .95))[, c("mean", "5%", "95%", "Rhat", "n_eff")])

p_test <- colMeans(posterior_epred(fit, newdata = te))
bayes_test <- tibble(model = "bayes_logistic", roc_auc = auc_vec(te$y, p_test),
                     accuracy = mean((p_test >= .5) == (te$y == 1)),
                     brier_class = mean((p_test - te$y)^2))
print(bayes_test)

# posterior summaries
draws <- as.matrix(fit)                                   # 4000 x (1 + p)
coef_summary <- tibble(term = colnames(draws),
                       median = apply(draws, 2, median),
                       lo90 = apply(draws, 2, quantile, .05),
                       hi90 = apply(draws, 2, quantile, .95),
                       p_positive = colMeans(draws > 0)) |>
  filter(term != "(Intercept)")

ep_score <- posterior_epred(fit, newdata = sc)            # 4000 x n_score
score_pred <- tibble(row_id = score$row_id,
                     p_bayes = colMeans(ep_score),
                     p_bayes_lo = apply(ep_score, 2, quantile, .05),
                     p_bayes_hi = apply(ep_score, 2, quantile, .95))

# pieces for the app's price what-if: linear predictor draws for each 2026-27
# player plus how log_aav / fv_gap are standardized by the recipe
norm_step <- tidy(prepped, number = 5)                    # step_normalize
scaling <- norm_step |> filter(terms %in% c("log_aav", "fv_gap")) |>
  select(terms, statistic, value) |> pivot_wider(names_from = statistic, values_from = value)
eta_score <- posterior_linpred(fit, newdata = sc)         # 4000 x n_score
keep <- seq(1, nrow(draws), by = 4)                       # thin to 1000 draws for the app
whatif <- list(eta = eta_score[keep, , drop = FALSE],
               beta = draws[keep, intersect(c("log_aav", "fv_gap"), colnames(draws)), drop = FALSE],
               scaling = scaling, row_id = score$row_id)

save_rds(list(cv = bayes_cv, cv_rows = cv_rows, test = bayes_test,
              test_pred = tibble(row_id = test2$row_id, bargain = test2$bargain, p_bayes = p_test),
              coef_summary = coef_summary, score_pred = score_pred, whatif = whatif,
              prior = "Normal(0, 1) on standardized coefficients; Normal(0, 2.5) intercept",
              diagnostics = summary(fit)[, c("Rhat", "n_eff")]),
         "stage2_bayes")
