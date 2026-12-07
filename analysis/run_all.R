# =============================================================================
# run_all.R - reproduce the whole modeling study from the raw CSV
#   Rscript analysis/run_all.R        (run from the repository root)
# Runtime on a 2-core laptop: about 10-15 minutes
# =============================================================================
steps <- c("01_prepare_data.R",            # tables + 75/25 player split
           "02_stage1_fair_value.R",       # Stage 1: lm on log(AAV) -> bargain label
           "03_stage2_tidymodels_stack.R", # logistic, lasso, RF, XGBoost, stack
           "04_pretrained_lasso.R",        # pretraining (ptLasso)
           "05_bayesian_logistic.R",       # Bayesian logistic (rstanarm)
           "06_results_and_figures.R")     # comparison, final model, app results

for (s in steps) {
  t0 <- Sys.time()
  message("\n==== ", s, " ====")
  callr_ok <- system2("Rscript", file.path("analysis", s))
  if (callr_ok != 0) stop("Step failed: ", s)
  message("done in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
}
