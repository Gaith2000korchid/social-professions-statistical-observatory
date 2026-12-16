# Parsing of the 20 regional sheets ("VAE totale" + "Reg ..." sheets).
#
# Layout (observed): title in A1, source/scope/notes in A2:A4, a level row
# ("Niveau 3", ...), a header row whose column B is "Accompagnant educatif et
# social" (row 6, 7 or 8 depending on the sheet), one row per geography, then
# footnotes. Columns are diplomas plus a "Total" column.

# Sheet -> indicator metadata. `item` uses the same vocabulary as the national
# table so that regional "France entiere" values can be reconciled with it.
regional_sheet_spec <- function() {
  data.frame(
    sheet = c(
      "VAE totale",
      "Reg présentés VAE partielle", "Reg présentées F VAE (%)",
      "Reg diplomés VAE partielle", "Reg diplomées F VAE partielle",
      "Reg présentés allegement", "Reg présentées F allegement",
      "Reg diplomés allegement", "Reg diplomées F allegement",
      "Reg formation", "Reg inscrits 1A", "Reg inscrits totaux",
      "Reg interruptions 1A", "Reg interruptions 1A (%)",
      "Reg interruptions", "Reg interruptions (%)",
      "Reg présentés", "Reg présentées F (%)",
      "Reg diplomés", "Reg diplomées F (%)"),
    item = c(
      "vae_full_validation",
      "candidates_exam_partial_vae", "candidates_exam_partial_vae",
      "graduates_partial_vae", "graduates_partial_vae",
      "candidates_exam_reduced_schooling", "candidates_exam_reduced_schooling",
      "graduates_reduced_schooling", "graduates_reduced_schooling",
      "programmes_total", "enrolled", "enrolled",
      "interruptions_definitive", "interruption_rate_definitive",
      # Title says "definitives"; scope line is ambiguous. Resolved
      # empirically by rule X06 in the quality checks.
      "interruptions_definitive", "interruption_rate_definitive",
      "candidates_exam_standard", "candidates_exam_standard",
      "graduates_standard", "graduates_standard"),
    measure_type = c(
      "count",
      "count", "share_female_pct", "count", "share_female_pct",
      "count", "share_female_pct", "count", "share_female_pct",
      "count", "count", "count",
      "count", "rate_pct", "count", "rate_pct",
      "count", "share_female_pct", "count", "share_female_pct"),
    training_year = c("ALL", rep("ALL", 8), "ALL", "1", "ALL", "1", "1",
                      "ALL", "ALL", rep("ALL", 4)),
    stringsAsFactors = FALSE
  )
}

parse_regional_sheet <- function(cells, sheet, spec) {
  cs <- cells[cells$sheet == sheet, ]
  if (!nrow(cs)) stop("Regional sheet not found: ", sheet, call. = FALSE)
  hdr_row <- cs$row[cs$col == 2 &
                    norm_label(cs$value) == "accompagnant educatif et social"]
  if (length(hdr_row) != 1) stop("Header row not found in ", sheet, call. = FALSE)

  hdr <- cs[cs$row == hdr_row & cs$col >= 2, ]
  # A "Total" header may sit one row above, in a vertically merged cell.
  above <- cs[cs$row == hdr_row - 1 & cs$col >= 2 & !(cs$col %in% hdr$col) &
              grepl("^total", norm_label(cs$value)), ]
  hdr <- rbind(hdr, above)
  hdr$diploma_code <- map_diploma_label(hdr$value)
  if (anyNA(hdr$diploma_code)) {
    stop("Unknown diploma column(s) in ", sheet, ": ",
         paste(hdr$value[is.na(hdr$diploma_code)], collapse = " | "), call. = FALSE)
  }
  geo_cells <- cs[cs$col == 1 & cs$row > hdr_row, ]
  is_note <- grepl(note_pattern, norm_label(geo_cells$value))
  notes <- geo_cells[is_note, ]
  geo_cells <- geo_cells[!is_note, ]
  geo_cells$geo_code <- map_geo_label(geo_cells$value)
  if (anyNA(geo_cells$geo_code)) {
    stop("Unknown geography in ", sheet, ": ",
         paste(geo_cells$value[is.na(geo_cells$geo_code)], collapse = " | "),
         call. = FALSE)
  }
  body <- cs[cs$row %in% geo_cells$row & cs$col >= 2, ]
  orphan <- setdiff(body$col, hdr$col)
  if (length(orphan)) stop("Values without header in ", sheet, call. = FALSE)

  sp <- spec[spec$sheet == sheet, ]
  pv <- parse_value(body$value)
  out <- data.frame(
    source_sheet = sheet,
    source_cell = body$address,
    diploma_code = hdr$diploma_code[match(body$col, hdr$col)],
    item = sp$item,
    measure_type = sp$measure_type,
    sex = ifelse(sp$measure_type == "share_female_pct", "F", "T"),
    training_year = sp$training_year,
    geo_label_raw = geo_cells$value[match(body$row, geo_cells$row)],
    geo_code = geo_cells$geo_code[match(body$row, geo_cells$row)],
    value_raw = body$value,
    value = pv$value,
    value_status = pv$value_status,
    col_label = hdr$value[match(body$col, hdr$col)],
    table_title = cs$value[cs$address == "A1"],
    table_source = sub("^Source\\s*:\\s*", "", cs$value[cs$address == "A2"]),
    stringsAsFactors = FALSE
  )
  attr(out, "notes") <- data.frame(sheet = rep(sheet, nrow(notes)),
                                   address = notes$address, text = notes$value,
                                   stringsAsFactors = FALSE)
  out
}

parse_regional <- function(cells) {
  spec <- regional_sheet_spec()
  res <- lapply(spec$sheet, parse_regional_sheet, cells = cells, spec = spec)
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  attr(out, "notes") <- do.call(rbind, lapply(res, attr, "notes"))
  out
}
