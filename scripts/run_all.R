# Full entry point: run the whole pipeline (phases 1-9), then the test suite.
#   01 download + SHA-256 verification of the raw files (config/sources.csv)
#   02 inventory of the raw workbooks
#   03 import, harmonisation, quality checks, long series
#   04 data dictionaries and rule catalogue
#   run_public_analysis          phase 4: indicators, DREES reproduction, figures
#   run_simulation               phase 5: synthetic population, sampling, estimators
#   run_nonresponse_calibration  phases 6-7: non-response, imputation, weighting,
#                                calibration (Monte Carlo, ~35 min on 11 workers)
#   verify_monte_carlo           integrity checks of that Monte Carlo (must pass
#                                before the database and the reports are built)
#   build_database               phase 8: SQLite, SQL indicators and checks
#   render_reports               phase 9: Quarto reports (HTML)
#   run_tests                    testthat suite
# Usage (from the project root): Rscript scripts/run_all.R
#   SPSO_FAST=1  quick Monte Carlo written to results/fast/ only, then checked
#                there; the definitive results (results/metrics, results/tables)
#                are left untouched, and the database and reports keep using
#                them (they require them to exist).
# Quick tests only: Rscript scripts/run_tests.R
#
# Each step runs in its own Rscript process: a clean global environment (as
# when the step is run by hand, which parallel workers rely on) and an exit
# status that stops the pipeline at the first failing step.

source(file.path("R", "paths.R"))
setwd(find_project_root())
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
steps <- c("01_download_raw.R", "02_inventory_workbook.R",
           "03_harmonise_and_check.R", "04_build_documentation.R",
           "run_public_analysis.R", "run_simulation.R", "run_nonresponse_calibration.R",
           "verify_monte_carlo.R", "build_database.R", "render_reports.R", "run_tests.R")
for (s in steps) {
  message("\n==== ", s, " ====")
  t0 <- Sys.time()
  st <- system2(rscript, shQuote(file.path("scripts", s)))  # .Rprofile activates renv
  message(sprintf("==== %s: exit %d (%.1f min)", s, st, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  if (st != 0) stop("Step failed: ", s, call. = FALSE)
}
message("\nPipeline completed.")
