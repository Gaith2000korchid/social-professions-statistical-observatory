# Step 04 - Data dictionary and catalogue of quality rules, generated from the
# processed tables (run after step 03).
# Usage (from the project root): Rscript scripts/04_build_documentation.R

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

pdir <- proj_path("data", "processed")
tables <- list(
  national = read_csv_utf8(file.path(pdir, "ecoles2024_national_long.csv")),
  regional = read_csv_utf8(file.path(pdir, "ecoles2024_regional_long.csv")),
  diplomas = read_csv_utf8(file.path(pdir, "ref_diplomas.csv")),
  geography = read_csv_utf8(file.path(pdir, "ref_geography.csv")),
  series = read_csv_utf8(file.path(pdir, "series_longues_long.csv"))
)
for (t in c("national", "regional")) {
  tables[[t]]$value <- as.numeric(tables[[t]]$value)
}

ddir <- proj_path("docs")
write_csv_utf8(build_columns_dictionary(tables), file.path(ddir, "data_dictionary_columns.csv"))
write_csv_utf8(build_items_dictionary(tables$national, tables$regional),
               file.path(ddir, "data_dictionary_items.csv"))

qs <- read_csv_utf8(proj_path("results", "quality", "qc_summary.csv"))
cat_ <- merge(rule_catalogue(), qs[, c("rule_id", "pass", "fail", "not_evaluable", "flag")],
              by = "rule_id", sort = FALSE)
cat_ <- cat_[order(match(cat_$rule_id, rule_catalogue()$rule_id)), ]
write_csv_utf8(cat_, file.path(ddir, "quality_rules.csv"))
