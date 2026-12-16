# Quick entry point: run the testthat suite only (no download, no Monte Carlo)
# and print the exact counts. Exit status 1 on any failure or error.
# Usage (from the project root): Rscript scripts/run_tests.R
#   SPSO_REQUIRE_DATA=1   a test whose data are missing fails instead of
#                         skipping (used in CI, where the data are rebuilt).
#   SPSO_TEST_FILTER=re   run only the test files matching the regex
#   SPSO_TEST_INVERT=1    ... or only those NOT matching it.

source(file.path("R", "paths.R"))
setwd(find_project_root())
flt <- Sys.getenv("SPSO_TEST_FILTER")
args <- list("tests/testthat", reporter = "summary", stop_on_failure = FALSE)
if (nzchar(flt)) args <- c(args, list(filter = flt, invert = Sys.getenv("SPSO_TEST_INVERT") == "1"))
res <- as.data.frame(do.call(testthat::test_dir, args))
counts <- c(tests = nrow(res), expectations = sum(res$nb), failed = sum(res$failed),
            errors = sum(res$error), skipped = sum(res$skipped), warnings = sum(res$warning),
            passed = sum(res$nb) - sum(res$failed))
print(counts)
if (!nzchar(flt)) {
  dir.create(file.path("results", "quality"), showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(data.frame(metric = names(counts), value = unname(counts)),
                   file.path("results", "quality", "test_summary.csv"), row.names = FALSE)
}
if (counts[["failed"]] > 0 || counts[["errors"]] > 0) quit(status = 1)
if (Sys.getenv("SPSO_REQUIRE_DATA") == "1" && counts[["skipped"]] > 0) {
  message("Skipped tests are not allowed when SPSO_REQUIRE_DATA=1")
  quit(status = 1)
}
