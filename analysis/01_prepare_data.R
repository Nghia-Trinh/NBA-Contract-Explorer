# =============================================================================
# 01_prepare_data.R - build the two modeling tables and the 75/25 player split
# -----------------------------------------------------------------------------
# Input : data/nba_contracts_by_season_2021_2026.csv
#         one row per contract-season (2021-22 .. 2026-27). The stats on a row
#         come from the season BEFORE that row's season, so a contract's
#         year-1 row holds the "platform year" the deal was priced on.
# Output: data/processed/signings.rds  (Stage 1: one row per signing)
#         data/processed/seasons.rds   (Stage 2: one row per contract-season)
#         data/processed/split_players.rds
# =============================================================================
source("analysis/00_setup.R")

panel <- read_csv(PANEL_CSV, show_col_types = FALSE) |>
  mutate(
    pkey       = coalesce(player_id, player),      # 23 rookies have no BBRef id yet
    years_left = end - season_start + 1             # seasons left incl. this one
  )

# ---- Contract type (decided by the contract's first row) ---------------------
first_rows <- panel |>
  filter(contract_year_num == 1) |>
  transmute(contract_id,
            first_year_no_stats = no_prior_nba_stats)

panel <- panel |>
  left_join(first_rows, by = "contract_id") |>
  mutate(
    first_year_no_stats = coalesce(first_year_no_stats, 0),
    contract_type = contract_type_of(first_year_no_stats, signed_early_extension, aav)
  )

# ---- Rows we can model --------------------------------------------------------
#  * two-way deals are G League contracts set by the CBA -> excluded
#  * AAV < $1M are pro-rated / rest-of-season deals          -> excluded
#  * a row needs prior NBA stats to have any predictors
#  * injuries / hiatus are kept and described by availability_pct, per-36
#    rates and the injury / hiatus / G League flags
model_rows <- panel |>
  filter(two_way == 0, aav >= MIN_AAV, no_prior_nba_stats == 0)

# ---- Stage 1 table: signings (contract year 1 = platform-year stats) ---------
signings <- model_rows |>
  filter(contract_year_num == 1, contract_type != "Rookie scale") |>
  mutate(market_season = season_start)

# ---- Stage 2 table: contract-seasons with the realized next-season stats ------
# realized stats for season s live on the player's row in season s + 1
realized <- panel |>
  filter(no_prior_nba_stats == 0) |>
  transmute(pkey, season_start = season_start - 1,
            across(all_of(c("age_in_season", "pos_group", ORIGINAL_STATS)),
                   .names = "real_{.col}"))

seasons <- model_rows |>
  left_join(realized, by = c("pkey", "season_start")) |>
  mutate(labeled = !is.na(real_g))

cat("Stage 1 signings :", nrow(signings), "\n")
cat("Stage 2 seasons  :", sum(seasons$labeled), "labeled,",
    sum(!seasons$labeled & seasons$season_start == PREDICT_SEASON),
    "to score for", PREDICT_SEASON, "-", PREDICT_SEASON + 1 - 2000, "\n")

# ---- 75 / 25 split at the PLAYER level, stratified on log(AAV) ----------------
# Splitting players (not rows) keeps every season of a player on one side, so
# the test set measures performance on players the models have never seen.
player_tbl <- bind_rows(signings, filter(seasons, labeled)) |>
  group_by(pkey) |>
  summarise(max_log_aav = max(log_aav), .groups = "drop")

set.seed(SEED)
player_split  <- initial_split(player_tbl, prop = 0.75, strata = max_log_aav)
train_players <- training(player_split)$pkey
test_players  <- testing(player_split)$pkey

signings <- signings |> mutate(set = if_else(pkey %in% train_players, "train", "test"))
seasons  <- seasons  |> mutate(set = case_when(!labeled & season_start == PREDICT_SEASON ~ "score",
                                               !labeled ~ "unused (no next season)",
                                               pkey %in% train_players ~ "train",
                                               TRUE ~ "test"))

saveRDS(signings, file.path(PROC_DIR, "signings.rds"))
saveRDS(seasons,  file.path(PROC_DIR, "seasons.rds"))
saveRDS(list(train = train_players, test = test_players),
        file.path(PROC_DIR, "split_players.rds"))

print(count(signings, set))
print(count(seasons, set))
print(count(filter(seasons, labeled), contract_type, set) |> pivot_wider(names_from = set, values_from = n))
