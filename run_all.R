# Rebuild every figure. Run from this folder (setwd() to it, or open the folder as an RStudio project).
# Each script runs in its own R session, because R/render.R reads ng, mu_rng and sg_rng set by the script before it.
scripts <- c("fig01_posterior.R", "fig02_interval.R", "fig03_bands.R", "fig04_bayes.R",
             "fig05_expostats_prior.R", "fig06_ihda_edd.R", "fig07_ihstat_priors.R",
             "fig08_jeffreys_prior.R", "fig09_webexpo_edd.R",
             "fig10a_panels.R", "fig10b_panel_expostats.R", "fig10c_slide.R")   # 10a and 10b before 10c
dir.create("output", showWarnings = FALSE); dir.create("tmp", showWarnings = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")
for (s in scripts) {
  cat("Running", s, "... ")
  t0 <- Sys.time(); status <- system2(rscript, s, stdout = FALSE, stderr = FALSE)
  cat(if (status == 0) "ok" else "FAILED", sprintf("(%.0f s)\n", as.numeric(Sys.time() - t0, units = "secs")))
}
