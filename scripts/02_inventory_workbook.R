# Step 02 - Inventory of the raw workbook (sheets, cells, merged ranges,
# comments). Read-only on the raw file.
# Usage (from the project root): Rscript scripts/02_inventory_workbook.R

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

wb <- read_raw_workbook()
out <- proj_path("results", "inventory")

inv <- workbook_inventory(wb)
write_csv_utf8(inv, file.path(out, "sheet_inventory.csv"))
write_csv_utf8(wb$merged, file.path(out, "merged_ranges.csv"))
write_csv_utf8(wb$comments, file.path(out, "cell_comments.csv"))
# Full cell-level extraction (audit trail of what the parsers see).
write_csv_utf8(wb$cells, proj_path("data", "interim", "ecoles2024_cells_long.csv"))

cat("\nSheets:", nrow(inv), "| non-empty cells:", sum(inv$n_nonempty_cells),
    "| numeric:", sum(inv$n_numeric_cells), "| 's.':", sum(inv$n_code_s),
    "| '-':", sum(inv$n_code_dash), "| 'n.d':", sum(inv$n_code_nd),
    "| merged ranges:", nrow(wb$merged), "| comments:", nrow(wb$comments),
    "| formulas:", sum(inv$n_formulas), "\n")
print(table(inv$role))

# Long-series workbook (second source): same inventory, separate files.
sl <- read_raw_workbook("series_longues_1967_2025")
inv_sl <- workbook_inventory(sl)
write_csv_utf8(inv_sl, file.path(out, "series_longues_sheet_inventory.csv"))
write_csv_utf8(sl$cells, proj_path("data", "interim", "series_longues_cells_long.csv"))
cat("\nLong series - sheets:", nrow(inv_sl), "| non-empty cells:", sum(inv_sl$n_nonempty_cells),
    "| formulas:", sum(inv_sl$n_formulas), "| 's.':", sum(inv_sl$n_code_s), "\n")
