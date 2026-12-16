# Workbook inventory: one row per sheet describing its real structure.

sheet_role <- function(sheet) {
  ifelse(sheet %in% c("Sommaire", "Descriptif des formations"), "documentation",
  ifelse(sheet %in% diploma_sheet_names(), "national_by_diploma",
  ifelse(sheet %in% regional_sheet_spec()$sheet, "regional",
  ifelse(startsWith(sheet, "Chrono"), "long_series", "unknown"))))
}

workbook_inventory <- function(wb) {
  s <- wb$sheets
  cells <- wb$cells
  per <- lapply(s$sheet, function(sh) {
    x <- cells[cells$sheet == sh, ]
    num <- !is.na(suppressWarnings(as.numeric(x$value)))
    data.frame(
      sheet = sh,
      n_nonempty_cells = nrow(x),
      used_range = if (nrow(x)) paste0("A1:", col_int_to_letters(max(x$col)), max(x$row)) else NA,
      n_rows_used = if (nrow(x)) max(x$row) else 0L,
      n_cols_used = if (nrow(x)) max(x$col) else 0L,
      n_numeric_cells = sum(num),
      n_code_s = sum(trimws(x$value) == "s."),
      n_code_dash = sum(trimws(x$value) == "-"),
      n_code_nd = sum(trimws(x$value) == "n.d"),
      n_text_cells = sum(!num & !trimws(x$value) %in% c("s.", "-", "n.d")),
      n_formulas = sum(!is.na(x$formula)),
      n_merged_ranges = sum(wb$merged$sheet == sh),
      n_comments = sum(wb$comments$sheet == sh),
      title_a1 = if (any(x$address == "A1")) x$value[x$address == "A1"] else NA,
      stringsAsFactors = FALSE
    )
  })
  out <- merge(s[, c("position", "sheet", "state")], do.call(rbind, per), by = "sheet")
  out$role <- sheet_role(out$sheet)
  out[order(out$position), c("position", "sheet", "state", "role", setdiff(names(out),
        c("position", "sheet", "state", "role")))]
}
