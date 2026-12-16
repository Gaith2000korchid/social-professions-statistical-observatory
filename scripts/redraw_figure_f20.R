# Redraw figure F20 (regional relative RMSE) from its committed data file,
# without rerunning the Monte Carlo and without rewriting the CSV.
# The drawing function is the one used by run_nonresponse_calibration.R.
source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

csv <- proj_path("results", "figures", "F20_regional_comparison.csv")
d <- read_csv_utf8(csv)
stopifnot(all(c("region_group", "method", "relative_rmse_pct") %in% names(d)),
          !anyNA(suppressWarnings(as.numeric(d$relative_rmse_pct))))
before <- unname(tools::md5sum(csv))
save_figure("F20_regional_comparison", d, draw_regional_rmse, height = 1400, write_data = FALSE)
stopifnot(identical(unname(tools::md5sum(csv)), before))
cat("F20 redrawn from", basename(csv), "(data file unchanged)\n")
