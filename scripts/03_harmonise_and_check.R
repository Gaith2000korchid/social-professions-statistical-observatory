# Step 03 - Import, harmonisation, quality checks and conditional reconstructions.
# Produces the analysis-ready long tables in data/processed/ and the quality
# reports in results/quality/. Read-only on the raw file.
# Usage (from the project root): Rscript scripts/03_harmonise_and_check.R

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

wb <- read_raw_workbook()

# --- Import / harmonise ------------------------------------------------------
nat <- parse_national(wb$cells)
reg <- parse_regional(wb$cells)
diplomas <- parse_diploma_descriptions(wb$cells)
geo <- geo_reference()

# --- Quality checks (on published values) -----------------------------------
qc <- run_quality_checks(wb, nat, reg, diplomas)
qc_sum <- summarise_qc(qc)

# --- Conditional reconstructions (separate column) + flags ------------------
nat <- apply_reconstructions(nat)
reconstructions <- attr(nat, "reconstructions")
nat <- attach_qc_flags(nat, qc)
reg <- attach_qc_flags(reg, qc)

# Label harmonisation log: geography labels that differ from the reference
# name only by spelling (not by case/accents/hyphens).
geo_fixes <- unique(rbind(
  nat[!is.na(nat$geo_label_raw), c("source_sheet", "geo_label_raw", "geo_code")],
  reg[, c("source_sheet", "geo_label_raw", "geo_code")]))
geo_fixes <- geo_fixes[norm_label(geo_fixes$geo_label_raw) %in% geo_label_corrections, ]

# --- Write -------------------------------------------------------------------
nat_cols <- c("source_sheet", "source_cell", "diploma_code", "block", "item", "sex",
              "population", "training_year", "geo_code", "geo_label_raw",
              "measure_type", "value_raw", "value", "value_status", "value_reconstructed",
              "reconstruction_id", "qc_flags", "row_label", "col_label", "table_source")
reg_cols <- c("source_sheet", "source_cell", "diploma_code", "item", "sex",
              "training_year", "geo_code", "geo_label_raw", "measure_type",
              "value_raw", "value", "value_status", "qc_flags", "col_label",
              "table_title", "table_source")

pdir <- proj_path("data", "processed")
write_csv_utf8(nat[nat_cols], file.path(pdir, "ecoles2024_national_long.csv"))
write_csv_utf8(reg[reg_cols], file.path(pdir, "ecoles2024_regional_long.csv"))
write_csv_utf8(diplomas, file.path(pdir, "ref_diplomas.csv"))
write_csv_utf8(geo, file.path(pdir, "ref_geography.csv"))
notes <- rbind(attr(nat, "notes")[, c("sheet", "address", "text")],
               attr(reg, "notes")[, c("sheet", "address", "text")])
write_csv_utf8(notes, file.path(pdir, "ecoles2024_table_notes.csv"))

qdir <- proj_path("results", "quality")
write_csv_utf8(qc, file.path(qdir, "qc_results.csv"))
write_csv_utf8(qc_sum, file.path(qdir, "qc_summary.csv"))
write_csv_utf8(qc[qc$status %in% c("fail", "flag"), ], file.path(qdir, "qc_issues.csv"))
write_csv_utf8(reconstructions, file.path(qdir, "reconstructions_log.csv"))
write_csv_utf8(geo_fixes, file.path(qdir, "label_harmonisation_log.csv"))

cat("\nNational records:", nrow(nat), "| regional records:", nrow(reg),
    "| diplomas:", nrow(diplomas), "\n")
print(table(c(nat$value_status, reg$value_status)))
cat("\nQuality summary:\n")
print(qc_sum[, c("rule_id", "pass", "fail", "not_evaluable", "flag", "n_anomaly", "n_minor")],
      row.names = FALSE)
cat("\nConditional reconstructions (not used by default):", nrow(reconstructions), "\n")

# --- Long series 1967-2025 (second source) -----------------------------------
# Parsed into one record per (row, year) cell; series breaks flagged, nothing
# merged across scopes here. Internal additivity and agreement with the 2024
# workbook are checked.
sl_wb <- read_raw_workbook("series_longues_1967_2025")
series <- parse_series(sl_wb$cells)
series_add <- check_series_additivity(series)
series_bnd <- check_series_bounds(series)
series_x2024 <- check_series_vs_2024(series, nat)
write_csv_utf8(series, file.path(pdir, "series_longues_long.csv"))
write_csv_utf8(series_breaks(), file.path(pdir, "series_longues_breaks.csv"))
write_csv_utf8(series_add, file.path(qdir, "series_additivity.csv"))
write_csv_utf8(series_bnd, file.path(qdir, "series_bounds.csv"))
write_csv_utf8(series_x2024, file.path(qdir, "series_vs_2024_workbook.csv"))
cat("\nLong series records:", nrow(series), "\n")
print(table(series$measure, series$value_status))
cat("\nLong-series additivity:\n"); print(table(series_add$check, series_add$status))
print(table(series_bnd$status)); print(series_bnd[series_bnd$status == "fail", ], row.names = FALSE)
cat("\nLong series (2024 column) vs 2024 workbook:\n")
print(table(series_x2024$measure, series_x2024$status))
