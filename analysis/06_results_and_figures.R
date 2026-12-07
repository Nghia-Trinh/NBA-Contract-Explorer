# =============================================================================
# 06_results_and_figures.R - compare every model, pick the final one, write the
# figures for the slides and the results file the Shiny app reads
# -----------------------------------------------------------------------------
# Final-model rule (decided BEFORE looking at the test set):
#   1. take the best cross-validated ROC AUC
#   2. keep every model within one standard error of it
#   3. among those, prefer a logistic regression that reports uncertainty
#      (the project's consumer needs a range, not just a point estimate)
# The test set is then used once, to report how the chosen model generalizes.
# =============================================================================
source("analysis/00_setup.R")
library(pROC)

seasons <- readRDS(file.path(PROC_DIR, "seasons_stage2.rds"))
lab     <- filter(seasons, labeled)
test2   <- filter(lab, set == "test")
score   <- filter(seasons, set == "score")

s1 <- readRDS("results/stage1.rds")
tm <- readRDS("results/stage2_tidymodels.rds")
pt <- readRDS("results/stage2_ptlasso.rds")
by <- readRDS("results/stage2_bayes.rds")

PAL <- c(dark = "#353535", sand = "#E3DFD6", orange = "#F0B03B", yellow = "#FFEB67",
         pink = "#FF5777", green = "#41CC6B", blue = "#4285F4", taupe = "#69615E")

model_info <- tribble(
  ~key,                ~label,                         ~family,              ~framework,
  "null",              "Null (majority class)",        "Baseline",           "Baseline",
  "logistic",          "Logistic regression",          "Logistic",           "Other courses",
  "lasso",             "Lasso logistic",               "Logistic",           "Other courses",
  "rf",                "Random forest",                "Trees",              "Other courses",
  "xgb",               "XGBoost",                      "Trees",              "Other courses",
  "pt_overall",        "Lasso + group intercepts",     "Logistic",           "Pretraining",
  "pt_separate",       "Separate lasso per group",     "Logistic",           "Pretraining",
  "pt_pretrained",     "Pretrained lasso (ptLasso)",   "Logistic",           "Pretraining",
  "bayes_logistic",    "Bayesian logistic",            "Logistic",           "Bayesian",
  "stack",             "Stacked ensemble",             "Logistic meta-learner", "Stacking"
)

# ---- Cross-validation table (50 player-grouped resamples) ---------------------
cv_all <- bind_rows(
  tm$cv,
  pt$cv |> mutate(model = paste0("pt_", model)),
  by$cv
) |>
  filter(.metric %in% c("roc_auc", "accuracy", "brier_class")) |>
  select(key = model, .metric, mean, std_err) |>
  pivot_wider(names_from = .metric, values_from = c(mean, std_err))

# ---- Test predictions (95 seasons, players never seen in training) -------------
test_pred <- bind_rows(
  tm$test_pred |> transmute(key = model, row_id = lab$row_id[.row], bargain, p = p_bargain),
  pt$test_pred |> pivot_longer(c(overall, separate, pretrained), names_to = "key", values_to = "p") |>
    transmute(key = paste0("pt_", key), row_id, bargain, p),
  by$test_pred |> transmute(key = "bayes_logistic", row_id, bargain, p = p_bayes)
)

test_all <- test_pred |>
  group_by(key) |>
  summarise(
    test_auc  = roc_auc_vec(bargain, p),
    auc_lo    = if (n_distinct(p) > 1) ci.auc(roc(bargain == "bargain", p, quiet = TRUE))[1] else NA,
    auc_hi    = if (n_distinct(p) > 1) ci.auc(roc(bargain == "bargain", p, quiet = TRUE))[3] else NA,
    test_accuracy = mean((p >= 0.5) == (bargain == "bargain")),
    test_brier    = mean((p - (bargain == "bargain"))^2),
    .groups = "drop")

comparison <- model_info |>
  left_join(cv_all, by = "key") |>
  left_join(test_all, by = "key")

best <- comparison |> filter(key != "null") |> slice_max(mean_roc_auc, n = 1)
comparison <- comparison |>
  mutate(within_1se = mean_roc_auc >= best$mean_roc_auc - best$std_err_roc_auc,
         final = key == "bayes_logistic")
stopifnot(comparison$within_1se[comparison$final])   # the rule above must hold

print(comparison |> select(label, mean_roc_auc, std_err_roc_auc, within_1se,
                           test_auc, auc_lo, auc_hi, test_accuracy, test_brier), width = Inf)
write_csv(comparison, "results/model_comparison.csv")

# ---- 2026-27 predictions ----------------------------------------------------
pred_2026 <- score |>
  select(row_id, player, team, pos, pos_group, contract_type, age_in_season,
         start, end, years_left, aav, fair_value_prior, fv_gap,
         g, mpg, pts_pg, trb_pg, ast_pg, vorp, xrapm_total, ows, availability_pct) |>
  left_join(by$score_pred, by = "row_id") |>
  left_join(tm$score_pred, by = "row_id") |>
  left_join(pt$score_pred, by = "row_id") |>
  arrange(desc(p_bayes))
write_csv(pred_2026, "results/predictions_2026_27.csv")
cat("\nTop 10 projected bargains for 2026-27 (Bayesian logistic):\n")
print(pred_2026 |> select(player, team, contract_type, aav, p_bayes, p_bayes_lo, p_bayes_hi) |>
        mutate(aav = money_m(aav)) |> head(10))

# ---- Figures (slide palette) ---------------------------------------------------
theme_deck <- function(base = 15) {
  theme_minimal(base_size = base) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#E9E6E0"),
          text = element_text(colour = PAL[["dark"]]),
          axis.text = element_text(colour = PAL[["taupe"]]),
          plot.title = element_text(face = "bold", size = base + 3),
          legend.position = "bottom")
}

fam_cols <- c("Baseline" = PAL[["taupe"]], "Other courses" = PAL[["blue"]],
              "Pretraining" = PAL[["green"]], "Bayesian" = PAL[["pink"]],
              "Stacking" = PAL[["orange"]])

# 1. CV vs test AUC for every model
auc_long <- comparison |>
  filter(key != "null") |>
  transmute(label = fct_reorder(label, mean_roc_auc), framework,
            `Cross-validation (50 resamples)` = mean_roc_auc,
            cv_lo = mean_roc_auc - std_err_roc_auc, cv_hi = mean_roc_auc + std_err_roc_auc,
            `Test set (95 seasons)` = test_auc)
g_auc <- ggplot(auc_long, aes(y = label)) +
  geom_errorbar(aes(xmin = cv_lo, xmax = cv_hi, colour = framework), width = 0, linewidth = 1.2, orientation = "y") +
  geom_point(aes(x = `Cross-validation (50 resamples)`, colour = framework), size = 4) +
  geom_point(aes(x = `Test set (95 seasons)`), shape = 21, fill = "white",
             colour = PAL[["dark"]], size = 3.5, stroke = 1.2) +
  geom_vline(xintercept = best$mean_roc_auc - best$std_err_roc_auc, linetype = "dashed",
             colour = PAL[["taupe"]]) +
  scale_colour_manual(values = fam_cols, name = NULL) +
  labs(x = "ROC AUC   (filled = CV mean +/- 1 SE, open = test set)", y = NULL,
       title = "Every model clears the null (0.50); the top group is within noise") +
  theme_deck()
ggsave(file.path(FIG_DIR, "model_auc.png"), g_auc, width = 11, height = 6, dpi = 200)

# 2. ROC curves on the test set
roc_keys <- c("logistic", "pt_pretrained", "bayes_logistic", "stack", "rf")
roc_df <- test_pred |>
  filter(key %in% roc_keys) |>
  group_by(key) |>
  roc_curve(bargain, p) |>
  ungroup() |>
  left_join(model_info, by = "key")
g_roc <- ggplot(roc_df, aes(1 - specificity, sensitivity, colour = label)) +
  geom_abline(linetype = "dotted", colour = PAL[["taupe"]]) +
  geom_path(linewidth = 1.2) +
  coord_equal() +
  scale_colour_manual(values = unname(PAL[c("blue", "green", "pink", "orange", "taupe")]), name = NULL) +
  labs(x = "False positive rate", y = "True positive rate", title = "Test-set ROC curves") +
  theme_deck() + guides(colour = guide_legend(nrow = 2))
ggsave(file.path(FIG_DIR, "roc_test.png"), g_roc, width = 7.5, height = 7.5, dpi = 200)

# 3. Bayesian coefficients with 90% credible intervals
nice_term <- function(x) {
  recode(x, log_aav = "Salary, log(AAV)", fv_gap = "Fair-value gap (last season)",
         age_in_season = "Age", years_left = "Years left on deal",
         availability_pct = "Availability %", injury_flag = "Injury flag", mpg = "Minutes per game",
         pts_pg = "Points", trb_pg = "Rebounds", ast_pg = "Assists", stl_pg = "Steals",
         blk_pg = "Blocks", vorp = "VORP", xrapm_total = "xRAPM", ows = "Offensive win shares",
         ast_to_ratio = "Assist / turnover",
         contract_type_Minimum...bench = "Minimum / bench deal",
         contract_type_Rookie.scale = "Rookie-scale deal",
         contract_type_Veteran.FA = "Veteran FA deal (vs extension)")
}
coef_df <- by$coef_summary |>
  mutate(term_lab = fct_reorder(nice_term(term), median),
         direction = case_when(lo90 > 0 ~ "Raises P(bargain)", hi90 < 0 ~ "Lowers P(bargain)",
                               TRUE ~ "Interval crosses 0"))
g_coef <- ggplot(coef_df, aes(median, term_lab, colour = direction)) +
  geom_vline(xintercept = 0, colour = PAL[["taupe"]]) +
  geom_errorbar(aes(xmin = lo90, xmax = hi90), width = 0, linewidth = 1.3, orientation = "y") +
  geom_point(size = 3.5) +
  scale_colour_manual(values = c("Raises P(bargain)" = PAL[["green"]],
                                 "Lowers P(bargain)" = PAL[["pink"]],
                                 "Interval crosses 0" = PAL[["taupe"]]), name = NULL) +
  labs(x = "Posterior median and 90% credible interval (per 1 SD, log-odds)", y = NULL,
       title = "Bayesian logistic regression") +
  theme_deck(14)
ggsave(file.path(FIG_DIR, "bayes_coefficients.png"), g_coef, width = 10, height = 7, dpi = 200)

# 4. Calibration of the final model on the test set
cal <- test_pred |> filter(key == "bayes_logistic") |>
  mutate(bin = cut(p, breaks = seq(0, 1, 0.2), include.lowest = TRUE)) |>
  group_by(bin) |>
  summarise(pred = mean(p), obs = mean(bargain == "bargain"), n = n(), .groups = "drop")
g_cal <- ggplot(cal, aes(pred, obs)) +
  geom_abline(linetype = "dotted", colour = PAL[["taupe"]]) +
  geom_line(colour = PAL[["pink"]], linewidth = 1.2) +
  geom_point(aes(size = n), colour = PAL[["pink"]]) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Predicted P(bargain)", y = "Observed bargain rate", size = "Seasons",
       title = "Calibration, test set") + theme_deck()
ggsave(file.path(FIG_DIR, "calibration_bayes.png"), g_cal, width = 7, height = 7, dpi = 200)

# 5. Stage 1 fair value: predicted vs actual AAV on the test signings
g_s1 <- ggplot(s1$test_pred, aes(exp(.pred) / 1e6, exp(log_aav) / 1e6)) +
  geom_abline(linetype = "dotted", colour = PAL[["taupe"]]) +
  geom_point(colour = PAL[["blue"]], size = 3, alpha = 0.8) +
  scale_x_log10(labels = scales::label_dollar(suffix = "M")) +
  scale_y_log10(labels = scales::label_dollar(suffix = "M")) +
  labs(x = "Stage 1 fair value", y = "Actual AAV", title = "Stage 1 on test signings") +
  theme_deck()
ggsave(file.path(FIG_DIR, "stage1_test.png"), g_s1, width = 7, height = 7, dpi = 200)

# ---- Everything the Shiny app needs (no modeling packages required there) ------
meta <- list(
  n_panel_rows = 1086, n_panel_cols = 87, n_signings = nrow(readRDS(file.path(PROC_DIR, "signings.rds"))),
  n_labeled = nrow(lab), n_train = sum(lab$set == "train"), n_test = nrow(test2),
  n_score = nrow(score), bargain_rate = mean(lab$bargain_num),
  bargain_by_type = lab |> group_by(contract_type) |> summarise(n = n(), rate = mean(bargain_num)),
  ptlasso_alpha = pt$alphahat, ptlasso_alpha_cv = table(pt$cv_rows$alphahat[pt$cv_rows$model == "pretrained"]),
  stack_weights = tm$stack_weights, bayes_prior = by$prior,
  rule = "Best CV AUC minus one SE; among models above it, the logistic regression that reports uncertainty"
)
saveRDS(list(comparison = comparison, predictions = pred_2026, roc = roc_df,
             bayes_coefs = coef_df, whatif = by$whatif, stage1 = s1$metrics,
             stage1_coefs = s1$coefs, calibration = cal, meta = meta),
        "results/app_results.rds")
cat("\nSaved results/app_results.rds and figures in", FIG_DIR, "\n")
