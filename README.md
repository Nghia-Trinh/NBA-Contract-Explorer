<h1 align="center">🏀 NBA Roster Planner</h1>

<p align="center"><b>Build a roster, and hedge the risk.</b><br>
A decision tool that shows NBA general managers which contracts are likely to be worth more than they cost next season, and how sure that estimate is.</p>

<p align="center">
  <a href="https://nghia-trinh.github.io/NBA-Contract-Explorer/"><img src="https://img.shields.io/badge/Live_app-GitHub_Pages-EE6730?style=for-the-badge" alt="Live app"></a>
  <a href="https://youtu.be/QzgKNxwJFcc"><img src="https://img.shields.io/badge/Video-YouTube-111111?style=for-the-badge&logo=youtube" alt="Video"></a>
  <a href="report/NBA_Roster_Planner_Semester_Report.pdf"><img src="https://img.shields.io/badge/Report-PDF-EE6730?style=for-the-badge" alt="Report"></a>
  <a href="slides/Nolan_STAT6341_Final_Presentation.pptx"><img src="https://img.shields.io/badge/Slides-PowerPoint-111111?style=for-the-badge" alt="Slides"></a>
</p>

<p align="center">
  <img src="https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white" alt="R">
  <img src="https://img.shields.io/badge/Shiny-shinylive-276DC3" alt="Shiny">
  <img src="https://img.shields.io/badge/tidymodels-workflow__sets-EE6730" alt="tidymodels">
  <img src="https://img.shields.io/badge/Stan-rstanarm-B2001D" alt="Stan">
  <a href="https://github.com/Nghia-Trinh/NBA-Contract-Explorer/actions/workflows/pages.yml"><img src="https://github.com/Nghia-Trinh/NBA-Contract-Explorer/actions/workflows/pages.yml/badge.svg" alt="Deploy status"></a>
  <img src="https://img.shields.io/badge/license-MIT-lightgrey" alt="MIT license">
</p>

<p align="center"><img src="images/hero_home.png" width="900" alt="NBA Roster Planner landing page"></p>

---

## The problem

A GM has to spend the salary cap on a roster that finishes **top six in its conference**. Every dollar spent on a player who underdelivers can't be spent anywhere else. So the useful question isn't *"who is good?"* but *"who will be worth more than his contract next season, and how sure are we?"*

Before the season starts, this project estimates the probability that each 2026-27 NBA contract is a **bargain**, meaning the player produces more than he is paid. Every probability comes with a credible range, and the app uses them to help a GM hedge three risks:

| Risk | The GM's question | What the app gives |
|---|---|---|
| 🎯 **Player** | Will this contract underdeliver? | P(bargain) with a 90% credible range |
| 💰 **Price** | Are we about to overpay? | Price what-if and the break-even salary |
| 🛡️ **Rival** | Who can outbid us? | Every team's payroll, future commitments and a rival watch |
| 📊 **Roster** | How exposed is our core? | Lineup risk check: expected bargains, salary at risk, riskiest contract |

## Highlights

- **0.882 test AUC** for the final Bayesian logistic regression (a coin flip scores 0.50), and its predictions are well calibrated.
- **8 models compared** on player-grouped cross-validation: logistic regression, elastic net, random forest, XGBoost, a stacked ensemble, a pretrained lasso and a Bayesian logistic regression, plus a null baseline.
- **Full Bayesian workflow:** prior sensitivity, a hierarchical team model, PSIS-LOO, posterior predictive checks, HDIs and odds ratios.
- **Strongest signal:** a player already worth more than his pay last season. A one-SD larger fair-value gap multiplies the odds of a bargain by about **5.5**.
- **Hedging in action:** five max contracts (\$305M) expect 0.1 bargains and put **\$296M** at risk. Tatum plus four high-probability deals (\$96M) expect 3.9 bargains and put **\$63M** at risk.

## The app

| Market and rivals | Bargain Finder and price what-if |
|:---:|:---:|
| <img src="images/gallery_market.png" alt="Market tab"> | <img src="images/gallery_bargain_finder.png" alt="Bargain Finder"> |
| **Lineup Builder and risk check** | **Model Lab** |
| <img src="images/gallery_lineup_builder.png" alt="Lineup Builder"> | <img src="images/gallery_model_lab.png" alt="Model Lab"> |

A GM uses the app in three steps:

1. **Scout the market:** check every team's payroll and see who has room to bid against you next summer.
2. **Find targets and price them:** rank contracts by P(bargain), then find a player's break-even price before negotiating.
3. **Build the core and hedge it:** check a five-man core's expected bargains, salary at risk and riskiest contract.

<details>
<summary><b>Using it during the regular season</b></summary>

<br>

The estimates are made before the season from last season's stats, but a GM can use the app all year:

- **Trade deadline:** rank targets, use the price what-if on the salary coming back, and re-run the lineup risk check after the trade.
- **Rivals:** see which teams have cap room and long commitments before you bid.
- **Extensions and buyouts:** check offers against the break-even salary. A low P(bargain) with a narrow range marks the clearest buyout or trade candidate.
- **Injuries:** filter by price and contract type for replacements; minimum deals are almost always bargains.

The numbers do not update with this season's games. In-season, treat them as a preseason baseline and re-run `analysis.qmd` with current stats (for example, at the All-Star break).
</details>

## Recorded presentation

<p align="center"><a href="https://youtu.be/QzgKNxwJFcc"><img src="https://img.youtube.com/vi/QzgKNxwJFcc/hqdefault.jpg" width="560" alt="Watch the recorded presentation on YouTube"></a><br><sub>Click to watch on YouTube</sub></p>

## Method

1. **Data:** 1,086 contract-seasons from 2021-22 to 2026-27 (566 contracts, 547 players). Spotrac contracts are joined to Basketball-Reference, xRAPM.com and NBA.com stats.
2. **Stage 1, fair value:** a linear regression of log(AAV) learns what the market pays for production. Its test error is \$9.5M per contract, against \$17.5M for a naive guess.
3. **Outcome:** a season is a bargain when the fair value of what the player actually produced beats his AAV. That happened in 56% of 409 labelled seasons.
4. **Stage 2, prediction:** classifiers predict that outcome from 17 predictors known before the season, using tidymodels `workflow_set()`, `stacks`, `ptLasso` and `rstanarm`.
5. **Validation:** a 75/25 split by player, plus 10-fold cross-validation repeated three times and grouped by player.

## Results

| Model | CV AUC | Test AUC | Test Brier |
|---|:---:|:---:|:---:|
| **Bayesian logistic (used in app)** | 0.865 | **0.882** | **0.140** |
| Logistic regression | 0.857 | 0.875 | 0.143 |
| Elastic net | 0.876 | 0.875 | 0.153 |
| Stacked ensemble | test only | 0.872 | 0.144 |
| XGBoost | **0.888** | 0.868 | 0.149 |
| Pretrained lasso (α = 0.5) | 0.855 | 0.863 | 0.158 |
| Random forest | 0.878 | 0.863 | 0.149 |
| Null baseline | 0.500 | 0.500 | 0.243 |

The models are statistically tied: with 97 test seasons their 95% intervals overlap. The app uses the Bayesian model because it is the only one that gives every player a credible range and supports the price what-if.

The stack has no CV score because it is built from the other models' cross-validated predictions.

Its predictions don't depend on the prior:

- rstanarm's default prior, a Student-t prior and a team random intercept all give a test AUC of 0.88.
- Every R-hat is at most 1.003.
- Posterior predictive checks reproduce the bargain rate in every contract type.

## Documents

| | |
|---|---|
| 📄 **Semester report** | [English](report/NBA_Roster_Planner_Semester_Report.pdf) · [Español](report/NBA_Roster_Planner_Semester_Report_ES.pdf) · [Deutsch](report/NBA_Roster_Planner_Semester_Report_DE.pdf) · [Français](report/NBA_Roster_Planner_Semester_Report_FR.pdf) · [中文](report/NBA_Roster_Planner_Semester_Report_ZH.pdf) · [Português](report/NBA_Roster_Planner_Semester_Report_PT.pdf) |
| 🎞️ **Slides** | [Final presentation (PowerPoint)](slides/Nolan_STAT6341_Final_Presentation.pptx) · [Timed script (Word)](slides/Nolan_STAT6341_Presentation_Script.docx) |
| 🎥 **Video** | [Recorded presentation on YouTube](https://youtu.be/QzgKNxwJFcc) |
| 🖥️ **App** | [GitHub Pages](https://nghia-trinh.github.io/NBA-Contract-Explorer/) · [Posit Connect Cloud (backup)](https://01a2611a-5fd2-dd11-d76f-845756ae2f6d.share.connect.posit.cloud) |

## Run it yourself

```r
install.packages(c("shiny", "dplyr", "plotly", "reactable"))
shiny::runApp("app")            # the app only reads app/app_data.rds

# To rerun the full study (writes app/app_data.rds):
# install.packages(c("tidyverse", "tidymodels", "stacks", "ptLasso", "rstanarm", "bayesplot",
#                    "loo", "tictoc", "glmnet", "ranger", "xgboost", "withr"))
# quarto render analysis.qmd
```

<details>
<summary><b>Repository layout and deployment</b></summary>

<br>

```
analysis.qmd                  # the whole study (tidymodels, stacks, ptLasso, rstanarm)
app/app.R                     # Shiny app
app/app_data.rds              # everything the app shows, written by analysis.qmd
app/manifest.json             # package list for Posit Connect Cloud
data/                         # contract-season panel and Spotrac contracts
report/                       # semester report in six languages (PDF)
slides/                       # presentation deck and timed script
images/                       # screenshots
site/index.html               # GitHub Pages entry page (opens /app/)
.github/workflows/pages.yml   # builds the app with shinylive and publishes it to GitHub Pages
```

Every push to `main` that touches `app/` or `site/` rebuilds the browser version of the app with [shinylive](https://posit-dev.github.io/r-shinylive/) and publishes it to GitHub Pages. The same `app/` folder deploys to Posit Connect Cloud; after changing the app, regenerate the package list with `rsconnect::writeManifest("app")`.
</details>

## Limitations

"Bargain" means value at market prices, not wins. The findings are predictive, not causal. Rookie-scale and minimum deals are almost always bargains, so the model matters most for veteran deals and extensions. The lineup risk check treats players as independent.

---

<p align="center"><b>Nghia (Nolan) Trinh</b> · STAT 6341 Sports Analytics · Southern Methodist University · Fall 2026<br>
<sub>Data: Spotrac, Basketball-Reference, xRAPM.com, NBA.com · Released under the MIT License</sub></p>
