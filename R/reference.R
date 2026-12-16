# Reference tables and label normalisation.
#
# Matching of labels found in the workbook is done on a normalised form
# (lower case, accents removed, apostrophes/hyphens unified, whitespace
# squished) so that the code itself stays ASCII-only. Every label variant
# accepted here was observed in the DREES "Ecoles 2024" file; unknown labels
# raise an error instead of being silently guessed.

norm_label <- function(x) {
  x <- tolower(x)
  from <- "àâäéèêëîïôöùûüçœ"
  to <- "aaaeeeeiioouuuco"
  x <- chartr(from, to, x)
  x <- gsub("’|‘|`", "'", x)
  x <- gsub("[-–—]", " ", x)
  x <- gsub(" ", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# --- Diplomas ---------------------------------------------------------------
# code = worksheet name in the workbook. Column labels are the variants used
# as column headers in the regional sheets (row "Accompagnant ...").
diploma_reference <- function() {
  data.frame(
    diploma_code = c("DEAES", "DEAF", "DETISF", "DEME", "DEETS", "DEES",
                     "DEEJE", "DECESF", "DEASS", "DPF", "MJPM", "DEMF",
                     "CAFERUIS", "CAFDES", "DEIS"),
    regional_label = c(
      "accompagnant educatif et social", "assistant familial",
      "technicien de l'intervention sociale et familiale",
      "moniteur educateur", "educateur technique specialise",
      "educateur specialise", "educateur de jeunes enfants",
      "conseiller en economie sociale et familiale",
      "assistant de service social", "delegue aux prestations familiales",
      "mandataire judiciaire a la protection des majeurs",
      "mediateur familial", "caferuis", "cafdes", "ingenierie sociale"),
    stringsAsFactors = FALSE
  )
}

# Observed label variants -> canonical normalised regional label.
diploma_label_aliases <- c(
  # "VAE totale" sheet writes CESF without "et".
  "conseiller en economie sociale familiale" =
    "conseiller en economie sociale et familiale"
)

map_diploma_label <- function(label) {
  ref <- diploma_reference()
  n <- norm_label(label)
  n <- ifelse(n %in% names(diploma_label_aliases), diploma_label_aliases[n], n)
  code <- ref$diploma_code[match(n, ref$regional_label)]
  code[n %in% c("total", "total**")] <- "ALL"
  code
}

# --- Geography --------------------------------------------------------------
# Region codes: INSEE Code officiel geographique (regions since 2016).
# Aggregates have no INSEE code; project-specific codes are prefixed "AGG_".
geo_reference <- function() {
  data.frame(
    geo_code = c("84", "27", "53", "24", "94", "44", "32", "11", "28", "75",
                 "76", "52", "93", "01", "02", "03", "04", "06",
                 "AGG_FRMETRO", "AGG_ANTILLES_GUYANE", "AGG_REUNION_MAYOTTE",
                 "AGG_FRANCE"),
    geo_name = c("Auvergne-Rhone-Alpes", "Bourgogne-Franche-Comte", "Bretagne",
                 "Centre-Val de Loire", "Corse", "Grand Est", "Hauts-de-France",
                 "Ile-de-France", "Normandie", "Nouvelle-Aquitaine", "Occitanie",
                 "Pays de la Loire", "Provence-Alpes-Cote d'Azur", "Guadeloupe",
                 "Martinique", "Guyane", "La Reunion", "Mayotte",
                 "France metropolitaine", "Antilles-Guyane", "Reunion-Mayotte",
                 "France metropolitaine et DROM"),
    geo_level = c(rep("region_metro", 13), rep("region_drom", 5),
                  "aggregate_metro", "aggregate_drom", "aggregate_drom",
                  "aggregate_france"),
    stringsAsFactors = FALSE
  )
}

# Normalised observed variants -> geo_code. Variants flagged in
# geo_label_corrections are spelling deviations found in the source.
geo_label_map <- c(
  "auvergne rhone alpes" = "84",
  "bourgogne franche comte" = "27",
  "bourgogne france comte" = "27",
  "bretagne" = "53",
  "centre val de loire" = "24",
  "corse" = "94",
  "grand est" = "44",
  "hauts de france" = "32",
  "ile de france" = "11",
  "normandie" = "28",
  "nouvelle aquitaine" = "75",
  "occitanie" = "76",
  "pays de la loire" = "52",
  "provence alpes cote d'azur" = "93",
  "guadeloupe" = "01",
  "martinique" = "02",
  "guyane" = "03",
  "la reunion" = "04",
  "reunion" = "04",
  "mayotte" = "06",
  "france metropolitaine" = "AGG_FRMETRO",
  "antilles guyane" = "AGG_ANTILLES_GUYANE",
  "reunion mayotte" = "AGG_REUNION_MAYOTTE",
  "france entiere" = "AGG_FRANCE",
  "france metropolitaine et drom" = "AGG_FRANCE"
)

# Spelling deviations (not just case/hyphen/accent variants) found in the file.
geo_label_corrections <- c("bourgogne france comte")

map_geo_label <- function(label) {
  unname(geo_label_map[norm_label(label)])
}

# --- Cell value status ------------------------------------------------------
# Codes observed in data cells:
#   "s."  : suppressed (statistical confidentiality, see sheet notes)
#   "-"   : not applicable (e.g. 3rd year of a 2-year programme)
#   "n.d" : not available (see note of sheet "VAE totale")
parse_value <- function(raw) {
  raw_t <- trimws(raw)
  num <- suppressWarnings(as.numeric(raw_t))
  status <- ifelse(!is.na(num), "observed",
            ifelse(raw_t == "s.", "suppressed",
            ifelse(raw_t == "-", "not_applicable",
            ifelse(raw_t == "n.d", "not_available", "unknown_code"))))
  data.frame(value = num, value_status = status, stringsAsFactors = FALSE)
}

# --- Diploma descriptions (sheet "Descriptif des formations") ---------------
# Rows are diplomas (code in column A, possibly followed by a footnote call
# such as " [4]"); admission conditions may continue on following rows.
parse_diploma_descriptions <- function(cells) {
  d <- cells[cells$sheet == "Descriptif des formations", ]
  code_cells <- d[d$col == 1 & d$row >= 3 & !grepl("^\\[", d$value), ]
  codes <- trimws(sub("\\s*\\[\\d+\\]\\s*$", "", code_cells$value))
  next_row <- c(code_cells$row[-1], max(d$row[!grepl("^\\[", d$value)]) + 1L)
  get <- function(r, k) {
    v <- d$value[d$row == r & d$col == k]
    if (length(v)) trimws(gsub("\\s+", " ", v)) else NA_character_
  }
  out <- data.frame(
    diploma_code = codes,
    diploma_label_fr = vapply(code_cells$row, get, character(1), k = 2),
    footnote_call = ifelse(grepl("\\[\\d+\\]", code_cells$value),
                           sub("^.*(\\[\\d+\\]).*$", "\\1", code_cells$value), NA),
    duration_text = vapply(code_cells$row, get, character(1), k = 3),
    admission_text = vapply(seq_along(codes), function(i) {
      rows <- code_cells$row[i]:(next_row[i] - 1L)
      v <- d$value[d$col == 4 & d$row %in% rows]
      trimws(gsub("\\s+", " ", paste(v, collapse = " ; ")))
    }, character(1)),
    rncp_level = as.integer(vapply(code_cells$row, get, character(1), k = 5)),
    level_equivalent_fr = vapply(code_cells$row, get, character(1), k = 6),
    source_cell = paste0("A", code_cells$row),
    stringsAsFactors = FALSE
  )
  out$max_training_years <- duration_to_max_years(out$duration_text)
  if (!setequal(out$diploma_code, diploma_reference()$diploma_code)) {
    stop("Diploma codes in 'Descriptif des formations' differ from the sheet names",
         call. = FALSE)
  }
  out
}

# Normal maximum duration in (started) training years, from the duration text:
# months are converted with ceiling(months / 12); hour-based durations -> NA.
duration_to_max_years <- function(txt) {
  n <- norm_label(txt)
  vapply(n, function(s) {
    if (is.na(s) || grepl("heure", s)) return(NA_integer_)
    nums <- as.numeric(regmatches(s, gregexpr("[0-9]+", s))[[1]])
    if (!length(nums)) return(NA_integer_)
    if (grepl("mois", s)) as.integer(ceiling(max(nums) / 12)) else as.integer(max(nums))
  }, integer(1), USE.NAMES = FALSE)
}
