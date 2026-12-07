# NBA Roster Planner: Is This Contract a Bargain?

**STAT 6341 final project, SMU MDSAS · Nghia (Nolan) Trinh**

| | |
|---|---|
| **Shiny app** | <https://01a0f071-033a-48a4-b66d-3e319a41fa17.share.connect.posit.cloud/> |
| **Recorded presentation** | _add the video link here before the Dec 10 deadline_ |
| **Slides** | [`slides/Nolan_STAT6341_Final_Presentation.pptx`](slides/Nolan_STAT6341_Final_Presentation.pptx) |

The app helps an NBA front office spend its cap, measured in **Average Annual Value (AAV)**, on a roster that finishes top six in its conference. For every 2026-27 contract it estimates the probability that the coming season will be a **bargain**, meaning the player produces more than he is paid, and gives a 90% credible interval for that probability.

![Bargain Finder](docs/app_bargain_finder.png)

---

## Aims and consumers

- **Aim:** before each season, predict whether a contract will be a bargain, so staff know which deals to chase and how hard to negotiate.
- **Consumers:** NBA front offices (GMs, owners, analytics staff), player agents on the other side of the table, and fans testing roster ideas.

## Data

| Source | What it provides | Link |
|---|---|---|
| Spotrac | Contracts 2021-22 to 2026-27: AAV, years, type, age at signing | [spotrac.com/nba/contracts](https://www.spotrac.com/nba/contracts/) |
| Basketball-Reference | Per-game and advanced stats (VORP, win shares, BPM, ratings) | [NBA_2026_per_game](https://www.basketball-reference.com/leagues/NBA_2026_per_game.html) |
| xRAPM.com | Multi-year regularized plus-minus (offense, defense, total) | [xrapm.com](https://xrapm.com/about_page.html) |
| NBA.com | Box scores, assists and assist/turnover ratio | [nba.com/stats](https://www.nba.com/stats/players/boxscores-traditional) |

`data/nba_contracts_by_season_2021_2026.csv` has **1,086 contract-seasons × 87 columns** (566 contracts, 547 players). The stats on each row come from the season *before* that row's season, so a contract's first row holds the platform year the deal was priced on, and its next row shows how the player actually performed.

**Cleaning:**
- Injuries are handled with availability %, an injury flag and per-36 rates.
- Mid-season hiatuses (suspensions, G League stints) are flagged.
- Traded players use their combined season line.
- Two-way deals, deals under $1M and rows with no prior NBA stats are excluded from modeling.

## Method

**Stage 1: fair value (linear regression).** `log(AAV)` of 317 market signings is regressed on platform-year stats, age, position and signing season (which absorbs salary-cap growth). The fitted model prices any season's production.

**Outcome.** A season is a **bargain** when the Stage 1 fair value of what the player actually produced that season is above his AAV. Of the 409 labeled seasons, 54% are bargains.

**Stage 2: predict the bargain before the season.** The predictors are known on opening night:
- last season's original stats;
- advanced stats (VORP, xRAPM, offensive win shares, ratings);
- assist data;
- availability;
- contract terms (log AAV, years left, contract type);
- a *fair-value gap*: last season's worth minus current pay.

**Resampling:**
- A **75/25 split by player**, stratified on log(AAV), so no player appears in both sets.
- 10-fold CV repeated 5 times on the training players, grouped by player.
- Every model uses the same folds, and the test set is scored once.

| Model | Framework | CV ROC AUC (± SE) | Test ROC AUC [95% CI] | Test accuracy |
|---|---|---|---|---|
| Null (majority class) | Baseline | 0.500 | 0.500 | 46.3% |
| Logistic regression | Other courses | 0.894 ± 0.008 | 0.816 [0.73, 0.90] | 74.7% |
| Lasso logistic | Other courses | 0.903 ± 0.007 | 0.820 [0.73, 0.91] | 71.6% |
| Random forest | Other courses | 0.882 ± 0.009 | 0.834 [0.75, 0.92] | 73.7% |
| XGBoost | Other courses | 0.899 ± 0.008 | 0.825 [0.74, 0.91] | 73.7% |
| Pretrained lasso (ptLasso) | **Pretraining** | 0.888 ± 0.010 | 0.804 [0.71, 0.89] | 76.8% |
| Stacked ensemble (stacks) | **Stacking** | 0.895 ± 0.005 | 0.822 [0.74, 0.91] | 70.5% |
| **Bayesian logistic (rstanarm) ★** | **Bayesian** | 0.896 ± 0.008 | **0.826** [0.74, 0.91] | 75.8% |

**Final-model rule, fixed before scoring the test set:** take every model within one standard error of the best CV AUC, then choose the logistic regression that reports uncertainty. That is the **Bayesian logistic regression**:
- Normal(0, 1) priors on standardized coefficients, the same ridge-style shrinkage behind RAPM.
- 4 chains × 2,000 draws, with all R̂ ≈ 1.00.

**How the new methods did:**
- **Pretraining** (Craig et al., 2024): one lasso is fit to all contracts, then fine-tuned for homegrown deals (rookie scale and extensions) versus open-market deals (free agents and minimums). Cross-validation usually chose α ≈ 0. In other words, the two groups follow one shared story, so pretraining did not help.
- **Stacking** (Couch & Kuhn, 2022) blends 56 candidate fits (logistic, lasso, random forest, XGBoost) with a non-negative lasso logistic meta-learner. It put almost all of its weight on the lasso.

![Model comparison](results/figures/model_auc.png)

## Using the app

| Tab | What it does |
|---|---|
| **Home** | Landing page with aims, key numbers and links to each tool |
| **1-4 Contract Universe / Salary vs Value / Build a Lineup / Cap Commitments** | Exploratory maps from the earlier check-ins |
| **5 Bargain Finder** | Filter by model, contract type, team and AAV range. Each dot is a 2026-27 contract, with P(bargain) and a 90% credible interval. Click a dot or a table row to open the **price what-if**: drag the negotiated AAV to see the probability band and the break-even price. |
| **6 Model Lab** | Compare every model on AUC, accuracy or Brier score. Includes test ROC curves and the Bayesian coefficient intervals. |

Example: Jayson Tatum played 16 games in 2025-26. At his $62.8M AAV his P(bargain) is about 1%, and the break-even price where the median P(bargain) is 50% is about $19.6M.

## Repository layout

```
app.R                          Shiny app (reads results/app_results.rds; no modeling packages needed)
analysis/
  00_setup.R                   packages, feature sets, helpers
  01_prepare_data.R            modeling tables + 75/25 player split
  02_stage1_fair_value.R       Stage 1 lm on log(AAV) -> bargain outcome
  03_stage2_tidymodels_stack.R logistic, lasso, RF, XGBoost, stacked ensemble
  04_pretrained_lasso.R        pretraining with ptLasso
  05_bayesian_logistic.R       Bayesian logistic regression (rstanarm)
  06_results_and_figures.R     comparison, final-model rule, figures, app results
  run_all.R                    runs 01-06 in order
data/
  nba_contracts_by_season_2021_2026.csv   modeling panel
  nba-contracts-contracts.csv             contract export used by maps 1-4
data_cache/                    cached scrapes for maps 1-4 (commit this folder)
results/                       model outputs, predictions_2026_27.csv, figures/
slides/                        final presentation (.pptx)
```

The modeling scripts live in `analysis/`, not `R/`. Shiny automatically runs every file in an `R/` folder next to `app.R`, which would refit all models at app start-up.

## Reproduce

```r
# R >= 4.3, from the repository root
install.packages(c("tidyverse", "tidymodels", "stacks", "glmnet", "ranger", "xgboost",
                   "ptLasso", "rstanarm", "pROC", "butcher"))
source("analysis/run_all.R")   # about 10-15 minutes on a laptop
shiny::runApp()
```

Seeds are fixed (`SEED = 6341`), so a rerun reproduces the numbers above.

## Deploy (Posit Connect Cloud)

The app itself only needs: `shiny tidyverse readxl zoo rvest janitor polite robotstxt reactable gt plotly RColorBrewer slider httr htmlwidgets`.

1. Run the app locally once so `data_cache/` fills with the scraped tables, and commit it.
2. Write a manifest limited to the app's files, so Connect Cloud does not try to install the modeling packages:
   ```r
   rsconnect::writeManifest(appFiles = c("app.R", "data/nba-contracts-contracts.csv",
                                         "results/app_results.rds",
                                         list.files("data_cache", full.names = TRUE)))
   ```
3. Commit `manifest.json`, then publish from Connect Cloud.

## Limitations and future work

**Limitations:**
- "Bargain" is defined by this project's own Stage 1 price, not by wins.
- The test set has only 95 seasons, so AUC differences of about 0.02 are noise.
- Rookie-scale and minimum deals are almost always bargains. The model adds the most for veteran and extension deals.

**Future work:**
- Link bargains to team wins, for example top-six odds for a full roster.
- Start from multi-year APM rankings, with film study as a check.
- Add hustle data (deflections, screen assists) and express salary as a percentage of the cap.
- Refit each season, and benchmark TabPFN.

## References

Couch, S. P., & Kuhn, M. (2022). stacks: Stacked ensemble modeling with tidy data principles. *Journal of Open Source Software, 7*(75), 4471. https://doi.org/10.21105/joss.04471

Craig, E., Pilanci, M., Le Menestrel, T., Narasimhan, B., Rivas, M., Dehghannasiri, R., Salzman, J., Taylor, J., & Tibshirani, R. (2024). *Pretraining and the lasso* (arXiv:2401.12911). arXiv. https://arxiv.org/abs/2401.12911

Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y.-S. (2008). A weakly informative default prior distribution for logistic and other regression models. *The Annals of Applied Statistics, 2*(4), 1360-1383. https://doi.org/10.1214/08-AOAS191

Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2024). *rstanarm: Bayesian applied regression modeling via Stan* (R package version 2.32.1). https://mc-stan.org/rstanarm/

Kahane, L. (2026). The desire to win: Compensating wage differentials in the NBA. *Eastern Economic Journal, 52*(2), 351-366.

Pabis, M. (2026). *Predicting NBA contract value: A VORP-based analysis of player performance and front office decision-making.*

Pelton, K. (2003, March 28). *Explaining VORP.* Sonics Central. https://sonicscentral.com/vorp.html

Sill, J. (2010, March 6). *Improved NBA adjusted +/- using regularization and out-of-sample testing* [Paper presentation]. MIT Sloan Sports Analytics Conference, Boston, MA, United States.

Stiroh, K. J. (2007). Playing for keeps: Pay and performance in the NBA. *Economic Inquiry, 45*(1), 145-161.

Wolpert, D. H. (1992). Stacked generalization. *Neural Networks, 5*(2), 241-259.

The full APA list, including the data sources, is on the last two slides.
