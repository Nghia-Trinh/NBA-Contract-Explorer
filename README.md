# NBA Roster Planner: which contracts will be bargains next season?

STAT 6341 (Sports Analytics, SMU) final project by Nolan Trinh.

A front office wants to spend its salary cap (AAV) on a roster that finishes top six in its conference. This project asks, **before a season starts**, how likely it is that each contract turns out to be a *bargain*, meaning the player produces more than he is paid.

**Live app (GitHub Pages):** https://nghia-trinh.github.io/NBA-Contract-Explorer/

> [!WARNING]
> **Performance disclaimer.** GitHub Pages cannot run an R server, so the app runs R inside your browser
> (webR via [shinylive](https://posit-dev.github.io/r-shinylive/)). The **first visit takes about 30–90 seconds**
> while R and its packages download; a loading screen with a preview of the landing page shows in the meantime.
> Later visits are faster because the browser caches R. Charts, filters and the price what-if can respond more
> slowly than on a server, and phones or older laptops are slowest; desktop Chrome, Edge or Firefox works best.
> The model results are not affected: they are computed offline in `analysis.qmd`. For a fast live demo, run the
> app locally with `shiny::runApp("app")`.

**Landing page:**

![Landing page](images/app_home.png)

## Repository layout

```
analysis.qmd                  # the whole study, in the course's tidymodels style
app/app.R                     # Shiny app (reads app/app_data.rds)
app/app_data.rds              # small data file written by analysis.qmd
site/loading-notice.html      # loading screen + performance note added to the Pages site
data/                         # contract-season panel 2021-22 to 2026-27, and Spotrac contracts (future commitments)
slides/                       # final presentation
images/                       # app screenshots
.github/workflows/pages.yml   # builds the app with shinylive and publishes to GitHub Pages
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
| Stacked ensemble | – | 0.872 | 0.144 |
| XGBoost | **0.888** | 0.868 | 0.149 |
| Pretrained lasso (alpha = 0.5) | – | 0.863 | 0.158 |
| Random forest | 0.878 | 0.863 | 0.149 |
| Null | – | 0.500 | 0.243 |

XGBoost is best in cross-validation; all models are within noise of each other on the 97-season test set. The app uses the Bayesian logistic regression because it gives every player a credible interval and supports the price what-if. All R-hat values are 1.00. The strongest signal is `fv_gap` (already worth more than his pay last season); age pushes the other way. Stage 1 test RMSE is $9.5M vs $17.5M for the null.

## Reproduce

```r
# install.packages(c("tidyverse","tidymodels","stacks","ptLasso","rstanarm","bayesplot","tictoc",
#                    "glmnet","ranger","xgboost","shiny","plotly","reactable"))
quarto::quarto_render("analysis.qmd")   # or: quarto render analysis.qmd  (writes app/app_data.rds)
shiny::runApp("app")
```

## Deployment

The app runs in the browser with [shinylive](https://posit-dev.github.io/r-shinylive/) (webR), so GitHub Pages can host it without a server. Every push to `main` that touches `app/` runs `.github/workflows/pages.yml`, which exports the app and publishes it. One-time setup: **Settings → Pages → Source: GitHub Actions**. The workflow also adds `site/loading-notice.html` (loading screen, performance note and landing-page preview) to the exported page.

![Market](images/app_market.png)
![Bargain Finder](images/app_bargain_finder.png)
![Model Lab](images/app_model_lab.png)
