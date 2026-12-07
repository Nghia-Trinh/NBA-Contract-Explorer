# =============================================================================
# 00_setup.R - packages, paths, seed and shared helpers for the modeling study
# -----------------------------------------------------------------------------
# Study: "Is this contract a bargain?"  Two stages
#   Stage 1  Fair value  : linear regression of log(AAV) on platform-year stats
#   Stage 2  Bargain     : logistic regression family that predicts whether the
#                          NEXT season under contract will be worth more than
#                          the player is paid (a "bargain" season)
# Methods compared in Stage 2
#   null model | logistic regression (base) | lasso logistic | random forest |
#   XGBoost | pretrained lasso (ptLasso) | Bayesian logistic (rstanarm) |
#   stacked ensemble (stacks, logistic meta-learner)
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(recipes)
  library(rsample)
  library(parsnip)
  library(workflows)
  library(tune)
  library(dials)
  library(yardstick)
  library(broom)
  library(stacks)
  library(glmnet)
  library(ranger)
  library(xgboost)
  library(ptLasso)
  library(rstanarm)
})

# ---- Paths (run every script from the repository root) ----------------------
PANEL_CSV  <- "data/nba_contracts_by_season_2021_2026.csv"
PROC_DIR   <- "data/processed"
RESULT_DIR <- "results"
FIG_DIR    <- "results/figures"
for (d in c(PROC_DIR, RESULT_DIR, FIG_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

SEED        <- 6341      # course number, so every run reproduces the same split
PREDICT_SEASON <- 2026   # 2026-27 season: the contracts we score for the app
MIN_AAV     <- 1e6       # drop pro-rated / 10-day style deals below $1M

# ---- Feature sets -----------------------------------------------------------
# "Original" metrics from the first proposal (used by the Stage 1 fair-value
# model and by every Stage 2 model)
ORIGINAL_STATS <- c("g", "mpg", "availability_pct", "pts_pg", "trb_pg",
                    "ast_pg", "stl_pg", "blk_pg")

# Advanced metrics added after HW8 (VORP, xRAPM, offensive win shares, ratings)
ADVANCED_STATS <- c("vorp", "xrapm_total", "xrapm_off", "xrapm_def", "ows",
                    "dws", "ws_48", "bpm", "per", "o_rtg", "d_rtg")

# Assist / playmaking and per-36 rates (per-36 handles injured or part-time
# players whose per-game numbers are misleading)
ASSIST_RATE_STATS <- c("ast_to_ratio", "ast_percent", "tov_pg",
                       "pts_per_36_min", "trb_per_36_min", "ast_per_36_min",
                       "stl_per_36_min", "blk_per_36_min", "tov_per_36_min",
                       "ts_percent", "usg_percent")

# Availability / data-cleaning flags (injuries, mid-season hiatus, trades)
FLAG_VARS <- c("injury_flag", "hiatus_flag", "g_league_likely", "traded_midseason")

# Contract terms known on day one of the season
CONTRACT_VARS <- c("log_aav", "age_in_season", "yrs", "years_left",
                   "contract_year_num", "contract_type", "pos_group")

# Smaller, interpretable set for the base logistic regression and the Bayesian
# logistic regression (same predictors, so the two are directly comparable)
BASE_VARS <- c("log_aav", "fv_gap", "age_in_season", "years_left", "contract_type",
               "availability_pct", "injury_flag", "mpg", "pts_pg", "trb_pg",
               "ast_pg", "stl_pg", "blk_pg", "vorp", "xrapm_total", "ows",
               "ast_to_ratio")

FULL_VARS <- unique(c(CONTRACT_VARS, "fv_gap", ORIGINAL_STATS, ADVANCED_STATS,
                      ASSIST_RATE_STATS, FLAG_VARS))

# ---- Helpers ----------------------------------------------------------------
# Contract type: pay for rookies and minimum players is set by the CBA, not
# by the market, so we flag it (and use it as the ptLasso grouping)
contract_type_of <- function(first_year_no_stats, extension, aav) {
  case_when(
    first_year_no_stats == 1 ~ "Rookie scale",
    extension == 1           ~ "Extension",
    aav < 3.5e6              ~ "Minimum / bench",
    TRUE                     ~ "Veteran FA"
  )
}

money_m <- function(x, digits = 1) paste0("$", formatC(x / 1e6, format = "f", digits = digits), "M")

save_rds <- function(obj, name) saveRDS(obj, file.path(RESULT_DIR, paste0(name, ".rds")))
