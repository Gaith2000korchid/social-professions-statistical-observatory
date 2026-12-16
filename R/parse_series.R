# Parser for the DREES long-series workbook
# ("La formation aux professions sociales - series longues 1967-2025").
#
# The 7 "Chrono ..." sheets share one layout: a title block, a header row of
# years (columns B..), one row per level / diploma / DEAES specialty, a final
# "Ensemble" row, then numbered footnotes. Labels carry footnote calls such as
# "(5 et 8)". The parser returns one record per (row, year) cell of the grid,
# empty cells included, so that series gaps stay visible.
#
# Nomenclature facts encoded here come from the sheet footnotes and the
# "Sommaire" sheet of the workbook (see docs/source_series_longues.md).

series_sheet_spec <- function() {
  data.frame(
    pattern = c("^chrono formations$", "^chrono inscrits 1a$", "^chrono inscrits totaux$",
                "^chrono taux interruption 1a$", "^chrono taux interruption$",
                "^chrono diplomes$", "^chrono proportion femmes$"),
    measure = c("n_trainings", "enrolled_year1", "enrolled_total",
                "interruption_rate_year1", "interruption_rate",
                "graduates", "share_women_graduates"),
    unit = c("count", "count", "count", "percent", "percent", "count", "percent"),
    stringsAsFactors = FALSE)
}

# Row label (normalised, footnote calls removed) -> diploma code.
# Historical codes: DEAMP (aide medico-psychologique) and DEAVS (CAFAD until
# 2004, then DEAVS), both replaced by DEAES in 2016; DEIS row = DSTS until
# 2006. These are not in the 2024 workbook reference (R/reference.R).
series_label_map <- function() {
  c("aide medico psychologique" = "DEAMP",
    "cafad, auxiliaire de vie sociale" = "DEAVS",
    "auxiliaire de vie sociale" = "DEAVS",
    "accompagnant educatif et social" = "DEAES",
    "spe. vie en structure collective" = "DEAES_SPE_COLLECTIVE",
    "spe. vie a domicile" = "DEAES_SPE_HOME",
    "spe. education inclusive" = "DEAES_SPE_INCLUSIVE",
    "assistant familial" = "DEAF",
    "technicien de l'intervention sociale et familiale" = "DETISF",
    "moniteur educateur" = "DEME",
    "educateur technique specialise" = "DEETS",
    "educateur specialise" = "DEES",
    "educateur de jeunes enfants" = "DEEJE",
    "conseiller en economie sociale familiale" = "DECESF",
    "conseiller en economie sociale et familiale" = "DECESF",
    "assistant de service social" = "DEASS",
    "delegue aux prestations familiales" = "DPF",
    "mandataire judiciaire a la protection des majeurs" = "MJPM",
    "mediateur familial" = "DEMF",
    "caferuis" = "CAFERUIS",
    "cafdes" = "CAFDES",
    "dsts, deis" = "DEIS",
    "deis" = "DEIS",
    "ensemble" = "ALL")
}

note_call_re <- "\\s*\\(\\s*([0-9]+(\\s*et\\s*[0-9]+)*)\\s*\\)\\s*$"

split_note_call <- function(x) {
  x <- trimws(x)
  has <- grepl(note_call_re, x)
  calls <- ifelse(has, gsub("\\s+", "", gsub("et", ";", sub(paste0("^.*", note_call_re), "\\1", x))), NA)
  list(label = trimws(sub(note_call_re, "", x)), calls = calls)
}

parse_series_sheet <- function(d, measure, unit) {
  lab <- d[d$col == 1, c("row", "value")]
  # Header row: first row with >= 3 year-like cells from column B on.
  yr_like <- d[d$col >= 2 & grepl("^(19|20)[0-9]{2}", trimws(d$value)), ]
  cnt <- table(yr_like$row)
  hdr_row <- min(as.integer(names(cnt)[cnt >= 3]))
  hdr <- yr_like[yr_like$row == hdr_row, ]
  years <- data.frame(col = hdr$col, year = as.integer(substr(trimws(hdr$value), 1, 4)),
                      year_note = split_note_call(hdr$value)$calls, stringsAsFactors = FALSE)
  stopifnot(!anyDuplicated(years$year))

  end_row <- min(lab$row[lab$row > hdr_row & grepl("^ensemble", norm_label(lab$value))])
  rows <- lab[lab$row > hdr_row & lab$row <= end_row, ]
  rows <- rows[order(rows$row), ]

  # Column B of the graduates sheet holds the diploma creation date(s).
  creation <- d[d$col == 2 & d$row %in% rows$row & !(2 %in% years$col), c("row", "value")]

  map <- series_label_map()
  out <- list(); level <- NA_integer_; after_dont <- FALSE
  for (i in seq_len(nrow(rows))) {
    sp <- split_note_call(rows$value[i]); nl <- norm_label(sp$label)
    if (grepl("^dont ?:?$", nl)) { after_dont <- TRUE; next }
    if (grepl("^niveau [0-9]$", nl)) {
      level <- as.integer(sub("^niveau ", "", nl)); after_dont <- FALSE
      rtype <- "level"; code <- paste0("LEVEL_", level)
    } else if (startsWith(nl, "ensemble")) {
      rtype <- "total"; code <- "ALL"; level <- NA_integer_
    } else {
      code <- unname(map[nl])
      if (is.na(code)) stop("Unmapped long-series label in '", d$sheet[1], "': ", rows$value[i], call. = FALSE)
      rtype <- if (startsWith(nl, "spe.")) "specialty" else "diploma"
      if (rtype == "diploma") after_dont <- FALSE
    }
    r <- rows$row[i]
    cells <- d[d$row == r, c("col", "address", "value")]
    g <- merge(years, cells, by = "col", all.x = TRUE)
    g$address <- ifelse(is.na(g$address), paste0(col_int_to_letters(g$col), r), g$address)
    pv <- parse_value(ifelse(is.na(g$value), "", g$value))
    status <- ifelse(is.na(g$value) | trimws(g$value) == "",
                     ifelse(g$year == 2001, "not_surveyed", "empty"), pv$value_status)
    out[[length(out) + 1]] <- data.frame(
      source_sheet = d$sheet[1], source_cell = g$address, measure = measure, unit = unit,
      row_type = rtype, level = if (rtype == "total") NA_integer_ else level,
      diploma_code = code, label_raw = rows$value[i], label = sp$label,
      note_calls = sp$calls, year = g$year, year_note = g$year_note,
      value_raw = ifelse(is.na(g$value), "", g$value), value = pv$value,
      value_status = status,
      creation_date = if (any(creation$row == r)) creation$value[creation$row == r] else NA_character_,
      stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

#' Parse the 7 "Chrono" sheets of the long-series workbook.
parse_series <- function(cells) {
  spec <- series_sheet_spec()
  sheets <- unique(cells$sheet[startsWith(cells$sheet, "Chrono")])
  out <- lapply(sheets, function(sh) {
    k <- which(vapply(spec$pattern, grepl, logical(1), x = norm_label(sh)))
    if (length(k) != 1) stop("Unknown Chrono sheet: ", sh, call. = FALSE)
    parse_series_sheet(cells[cells$sheet == sh, ], spec$measure[k], spec$unit[k])
  })
  df <- do.call(rbind, out)
  df$break_flags <- series_break_flags(df)
  rownames(df) <- NULL
  df
}

# --- Series breaks ------------------------------------------------------------
# Documented changes of scope or definition (sheet footnotes and Sommaire).
series_breaks <- function() {
  data.frame(
    break_id = c("B_NO_SURVEY_2001", "B_DETISF_1999", "B_DEAVS_2004", "B_DEIS_2006",
                 "B_CESF_SCHOOL", "B_DEAES_2016", "B_DEAES_SPECIALTIES",
                 "B_DPF_MJPM_2020", "B_LEVEL_2021", "B_RATE_DEFINITIVE_2022"),
    description = c(
      "No survey in 2001: the year is absent from every count series.",
      "Travailleuse familiale (surveyed from 1991) reorganised in 1999 as DETISF.",
      "CAFAD replaced by the DEAVS from 2004 (same row).",
      "DSTS (level 6) replaced by the DEIS (level 7) from 2006 (same row).",
      "Responses of one DECESF school (Auvergne-Rhone-Alpes) removed from 2006 to 2019/2020 (sheet notes differ on the end year).",
      "DEAMP and DEAVS replaced by DEAES in 2016; remaining DEAMP/DEAVS candidates have 7 years to sit the exams.",
      "DEAES specialty detail collected 2018-2020 only; a school may teach 1-3 specialties, so specialty counts may exceed the DEAES total.",
      "DPF and MJPM (CNC) entered the survey scope in 2020: level-6 and 'Ensemble' totals include them from 2020 only.",
      "DEETS, DEASS, DEES, DEEJE, DECESF recognised at level 6 from 2021: their rows move from the level-5 to the level-6 block.",
      "Interruption rates: definitive interruptions from 2022; before, interruptions without announced deferral."),
    stringsAsFactors = FALSE)
}

series_break_flags <- function(df) {
  f <- vector("list", nrow(df))
  add <- function(cond, id) {
    idx <- which(cond)
    f[idx] <<- lapply(f[idx], c, id)
  }
  dip <- df$diploma_code; y <- df$year
  add(y == 2001, "B_NO_SURVEY_2001")
  add(dip == "DETISF" & y <= 1999, "B_DETISF_1999")
  add(dip == "DEAVS" & y >= 2003 & y <= 2005, "B_DEAVS_2004")
  add(dip == "DEIS" & y >= 2005 & y <= 2007, "B_DEIS_2006")
  add(dip %in% c("DECESF", "LEVEL_5", "LEVEL_6", "ALL") & y >= 2005 & y <= 2021, "B_CESF_SCHOOL")
  add(dip %in% c("DEAMP", "DEAVS", "DEAES") & y >= 2015, "B_DEAES_2016")
  add(df$row_type == "specialty", "B_DEAES_SPECIALTIES")
  add((dip %in% c("DPF", "MJPM", "LEVEL_6", "ALL")) & y >= 2019 & y <= 2020, "B_DPF_MJPM_2020")
  add(dip %in% c("DEETS", "DEASS", "DEES", "DEEJE", "DECESF", "LEVEL_5", "LEVEL_6", "ALL") &
        y >= 2020 & y <= 2021, "B_LEVEL_2021")
  add(grepl("interruption", df$measure) & y >= 2021 & y <= 2022, "B_RATE_DEFINITIVE_2022")
  vapply(f, function(x) if (length(x)) paste(x, collapse = ";") else NA_character_, character(1))
}

# --- Harmonised series by diploma ------------------------------------------
#' One value per (measure, diploma, year): rows of a diploma in the level-5 and
#' level-6 blocks are complementary (the diploma moves block in 2021). Stops
#' if both blocks carry a value for the same year.
series_by_diploma <- function(sl) {
  d <- sl[sl$row_type %in% c("diploma", "total") & sl$value_status %in%
            c("observed", "suppressed", "not_applicable"), ]
  key <- paste(d$measure, d$diploma_code, d$year)
  dup <- key[duplicated(key)]
  if (length(dup)) stop("Several values for: ", paste(head(unique(dup)), collapse = ", "), call. = FALSE)
  d[order(d$measure, d$diploma_code, d$year),
    c("measure", "unit", "diploma_code", "level", "year", "value", "value_status",
      "source_sheet", "source_cell", "break_flags")]
}

#' Total of a count measure excluding DPF and MJPM (constant scope over time).
total_excluding_dpf_mjpm <- function(sbd, measure) {
  d <- sbd[sbd$measure == measure, ]
  tot <- d[d$diploma_code == "ALL", c("year", "value")]
  ex <- d[d$diploma_code %in% c("DPF", "MJPM") & d$value_status == "observed", ]
  ex <- if (nrow(ex)) aggregate(value ~ year, ex, sum) else data.frame(year = integer(), value = numeric())
  names(ex)[2] <- "dpf_mjpm"
  m <- merge(tot, ex, by = "year", all.x = TRUE)
  m$dpf_mjpm[is.na(m$dpf_mjpm)] <- 0
  m$value_excl <- m$value - m$dpf_mjpm
  m[order(m$year), ]
}

# --- Internal consistency of the long series --------------------------------
#' Level totals = sum of their diplomas; Ensemble = sum of levels (count sheets).
#' Specialty rows are excluded (they are "dont" breakdowns).
check_series_additivity <- function(sl) {
  d <- sl[sl$unit == "count" & sl$value_status %in% c("observed", "not_applicable"), ]
  d$v <- ifelse(d$value_status == "observed", d$value, 0)
  res <- list()
  lv <- d[d$row_type == "level", ]
  dp <- d[d$row_type == "diploma", ]
  s <- aggregate(v ~ measure + level + year, dp, sum)
  m <- merge(lv[, c("measure", "level", "year", "v", "source_sheet", "source_cell")], s,
             by = c("measure", "level", "year"), suffixes = c("_total", "_parts"))
  m$check <- "level = sum of diplomas"
  res[[1]] <- m
  tot <- d[d$row_type == "total", c("measure", "year", "v", "source_sheet", "source_cell")]
  s2 <- aggregate(v ~ measure + year, lv, sum)
  m2 <- merge(tot, s2, by = c("measure", "year"), suffixes = c("_total", "_parts"))
  m2$level <- NA_integer_; m2$check <- "Ensemble = sum of levels"
  res[[2]] <- m2[, names(m)]
  out <- do.call(rbind, res)
  out$diff <- out$v_total - out$v_parts
  out$status <- ifelse(out$diff == 0, "pass", "fail")
  out[order(out$status, out$measure, out$year), ]
}

#' Bound check: total enrolment >= year-1 enrolment, per row and year
#' (diploma, level and total rows; values as published).
check_series_bounds <- function(sl) {
  k <- c("source_sheet", "source_cell", "row_type", "level", "diploma_code", "year", "value", "value_status")
  a <- sl[sl$measure == "enrolled_total", k]
  b <- sl[sl$measure == "enrolled_year1", k]
  # Same grid layout in both sheets: match on cell address.
  m <- merge(a, b, by = c("source_cell", "row_type", "diploma_code", "year"), suffixes = c("_total", "_year1"))
  m <- m[m$value_status_total == "observed" & m$value_status_year1 == "observed", ]
  data.frame(check = "enrolled_total >= enrolled_year1", diploma_code = m$diploma_code,
             row_type = m$row_type, year = m$year,
             cell = paste0(m$source_cell, " (Chrono Inscrits totaux / Chrono Inscrits 1A)"),
             enrolled_total = m$value_total, enrolled_year1 = m$value_year1,
             status = ifelse(m$value_total >= m$value_year1, "pass", "fail"),
             stringsAsFactors = FALSE)[order(m$value_total >= m$value_year1, m$year), ]
}
