# NBA Roster Planner: which contracts will be bargains next season?

STAT 6341 (Sports Analytics, SMU) final project by Nolan Trinh.

A decision tool for **GMs and team managers**: build a roster that finishes top six in its conference under the salary cap, and hedge the risk that comes with every contract. Before a season starts, it estimates how likely each contract is to be a *bargain* (the player produces more than he is paid), with a credible range. It also helps a GM hedge three risks:

- **Player risk** (will this contract underdeliver?): P(bargain) with a 90% range.
- **Price risk** (are we about to overpay?): a price what-if and the break-even salary.
- **Rival risk** (who can outbid us?): every team's payroll and future commitments, plus a rival watch.

The Lineup Builder adds a risk check for a five-man core: expected bargains, the chance of at least three, salary at risk and the riskiest contract.

**Live app (GitHub Pages):** https://nghia-trinh.github.io/NBA-Contract-Explorer/  
**Backup (Posit Connect Cloud):** https://01a2611a-5fd2-dd11-d76f-845756ae2f6d.share.connect.posit.cloud  
**Recorded presentation (video):** https://youtu.be/QzgKNxwJFcc  
**Semester report (PDF), choose a language:** [English](report/NBA_Roster_Planner_Semester_Report.pdf) | [Español](report/NBA_Roster_Planner_Semester_Report_ES.pdf) | [Deutsch](report/NBA_Roster_Planner_Semester_Report_DE.pdf) | [Français](report/NBA_Roster_Planner_Semester_Report_FR.pdf) | [中文](report/NBA_Roster_Planner_Semester_Report_ZH.pdf) | [Português](report/NBA_Roster_Planner_Semester_Report_PT.pdf)  
**Slides:** [slides/Nolan_STAT6341_Final_Presentation.pptx](slides/Nolan_STAT6341_Final_Presentation.pptx) (script: [slides/Nolan_STAT6341_Presentation_Script.docx](slides/Nolan_STAT6341_Presentation_Script.docx))

**Recorded presentation** (click to watch on YouTube):

[![NBA Roster Planner: recorded presentation](https://img.youtube.com/vi/QzgKNxwJFcc/hqdefault.jpg)](https://youtu.be/QzgKNxwJFcc)

**Landing page:**

![Landing page](images/app_home.png)

## Using it during the regular season

The estimates are made **before** the season, from last season's stats. A GM can still use the app during the season:

- **Trade deadline:** rank trade targets in the Bargain Finder and use the price what-if on the salary you would take back. Then re-run the Lineup Builder's risk check on the roster after the trade.
- **Rivals:** the Market tab shows which teams have cap room and long commitments, so you know who can bid for the same players.
- **Extensions and buyouts:** check an extension offer against the break-even salary. Contracts with a low P(bargain) and a narrow range are the clearest buyout or trade candidates.
- **Injuries:** filter by price and contract type to find replacement targets; minimum deals are almost always bargains.
- **Keep in mind:** the numbers do not update with this season's games. During the season, treat them as a preseason baseline. To refresh them, re-run `analysis.qmd` with current stats (for example, at the All-Star break).

## Repository layout

```
analysis.qmd                  # the whole study, in the course's tidymodels style
app/app.R                     # Shiny app (reads app/app_data.rds)
app/app_data.rds              # small data file written by analysis.qmd
data/                         # contract-season panel 2021-22 to 2026-27, and Spotrac contracts (future commitments)
slides/                       # final presentation deck and script
report/                       # semester report (PDF) in English, Spanish, German, French, Chinese and Portuguese
images/                       # app screenshots
app/manifest.json             # package list for Posit Connect Cloud
site/index.html               # GitHub Pages entry page (opens /app/)
.github/workflows/pages.yml   # builds the app with shinylive and publishes it to GitHub Pages
```

## Method

1. **Data:** 1,086 contract-seasons (Spotrac contracts joined to Basketball-Reference, xRAPM and NBA.com stats).
2. **Stage 1, fair value:** a linear regression of log(AAV) on the stats a player had when he signed learns what the market pays for production.
3. **Outcome:** a season is a bargain when the fair value of what the player actually produced is above his AAV (56% of 409 labelled seasons).
4. **Stage 2, prediction:** logistic regression, elastic net, random forest, XGBoost and a Bayesian logistic regression (rstanarm) run through `workflow_set()` + `workflow_map("tune_grid")`, plus a `stacks` ensemble and a pretrained lasso (`ptLasso`, homegrown vs open-market contracts).
5. **Validation:** 75/25 split by player and 10-fold cross-validation (3 repeats) grouped by player, `set.seed(6341)`.

## Results

| Model | CV AUC | Test AUC | Test Brier |
|---|---|---|---|
| Bayesian logistic (used in app) | 0.865 | **0.882** | **0.140** |
| Logistic regression | 0.857 | 0.875 | 0.143 |
| Elastic net | 0.876 | 0.875 | 0.153 |
| Stacked ensemble | – (test only) | 0.872 | 0.144 |
| XGBoost | **0.888** | 0.868 | 0.149 |
| Pretrained lasso (alpha = 0.5) | 0.855 | 0.863 | 0.158 |
| Random forest | 0.878 | 0.863 | 0.149 |
| Null | 0.500 by definition | 0.500 | 0.243 |

The stacked ensemble has no CV AUC because it is built from the other models' cross-validated predictions, so those folds cannot score it fairly; it is judged on the test set only. The null model predicts the same rate for everyone, so its AUC is 0.50 by definition.

The Bayesian model was checked with the course's full workflow: rstanarm default and Student-t priors and a team random intercept give the same test AUC (0.88); PSIS-LOO prefers the Normal(0, 1) model; all R-hat ≤ 1.003; posterior predictive checks reproduce the bargain rate in every contract type; and the test-set predictions are well calibrated.

XGBoost is best in cross-validation; all models are within noise of each other on the 97-season test set. The app uses the Bayesian logistic regression because it gives every player a credible interval and supports the price what-if. All R-hat values are 1.00. The strongest signal is `fv_gap` (already worth more than his pay last season); age pushes the other way. Stage 1 test RMSE is $9.5M vs $17.5M for the null.

## Reproduce

```r
# install.packages(c("tidyverse","tidymodels","stacks","ptLasso","rstanarm","bayesplot","tictoc",
#                    "glmnet","ranger","xgboost","shiny","plotly","reactable"))
quarto::quarto_render("analysis.qmd")   # or: quarto render analysis.qmd  (writes app/app_data.rds)
shiny::runApp("app")
```

## Deployment

The Shiny app also runs on **Posit Connect Cloud** from the `app/` folder (`app/manifest.json` lists the packages; after changing the app, regenerate it with `rsconnect::writeManifest("app")`). GitHub Pages runs the same app in the browser with [shinylive](https://posit-dev.github.io/r-shinylive/): every push to `main` that touches `app/` or `site/` runs `.github/workflows/pages.yml`, which exports the app to `/app/` and publishes it. To run it on your own computer: `shiny::runApp("app")`.

![Market](images/app_market.png)
![Lineup Builder](images/app_lineup_builder.png)
![Bargain Finder](images/app_bargain_finder.png)
![Model Lab](images/app_model_lab.png)
