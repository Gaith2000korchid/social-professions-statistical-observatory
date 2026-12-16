# Parsing of the 16 "diploma" sheets (TOTAL + one sheet per diploma).
#
# Each sheet is a stack of presentation tables ("blocks") whose row offsets
# differ between sheets (e.g. an extra Parcoursup row). Blocks are therefore
# located by their title in column A, never by fixed row numbers. Every row
# and column label is mapped through an explicit lookup; an unknown label
# stops the pipeline rather than being guessed.

diploma_sheet_names <- function() {
  c("TOTAL", diploma_reference()$diploma_code)
}

# Block titles (normalised, column A) -> block id.
block_patterns <- c(
  enrolment = "^repartition des inscrits",
  interruptions_all = "^nombre d'etudiants ayant interrompu leur formation",
  interruptions_definitive = "^nombre d'etudiants ayant interrompu definitivement",
  interruption_reasons = "^motif principal d'interruption",
  diplomas = "^diplomes$",
  selection = "^selection$",
  legal_status = "^repartition des formations par statut",
  funding = "^nombre d'inscrits beneficiant d'un financement",
  vae_region = "^vae (?!partielle$)"
)

required_blocks <- setdiff(names(block_patterns), "vae_region")

note_pattern <- "^(note|notes|lecture|[0-9]?source|\\*\\*)"

training_year_from_label <- function(x) {
  n <- norm_label(x)
  out <- rep(NA_character_, length(n))
  out[grepl("^1ere annee", n)] <- "1"
  out[grepl("^2eme annee", n)] <- "2"
  out[grepl("^3eme annee", n)] <- "3"
  out[n == "total"] <- "ALL"
  out
}

# Row label lookups per block: normalised label prefix -> item.
row_items <- list(
  enrolment = c(
    "effectifs des etudiants selon le type de formation" = "enrolled",
    "dont effectifs des etudiants ayant un allegement de scolarite" = "enrolled_reduced_schooling",
    "dont effectifs des etudiants redoublants" = "enrolled_repeating",
    "dont effectifs des etudiants nouveaux inscrits" = "enrolled_new"
  ),
  interruption_reasons = c(
    "exclusion definitive" = "reason_exclusion",
    "changement d'etablissement ou reorientation" = "reason_transfer_reorientation",
    "changement de situation professionnelle" = "reason_job_situation_change",
    "raisons personnelles" = "reason_personal",
    "difficultes rencontrees pour le stage" = "reason_internship_workstudy",
    "difficultes scolaires" = "reason_academic",
    "motifs financiers" = "reason_financial",
    "autre" = "reason_other",
    "motif d'abandon inconnu" = "reason_unknown",
    "total" = "reason_total"
  ),
  diplomas = c(
    "hors vae et allegement de scolarite" = "standard",
    "vae partielle" = "partial_vae",
    "allegement de scolarite hors vae" = "reduced_schooling"
  ),
  selection = c(
    "nombre de candidats ayant passe les epreuves de selection" = "selection_candidates",
    "nombre de candidats admis suite a ces epreuves" = "selection_admitted",
    "nombre de candidats ayant postule via parcoursup" = "parcoursup_applicants"
  ),
  legal_status = c(
    "public" = "programmes_public",
    "prive non lucratif" = "programmes_private_nonprofit",
    "autre prive" = "programmes_private_other",
    "indefini" = "programmes_undefined",
    "total" = "programmes_total"
  ),
  funding = c(
    "conseil regional" = "funding_regional_council",
    "conseil departemental" = "funding_departmental_council",
    "opco" = "funding_opco",
    "pole emploi" = "funding_pole_emploi",
    "employeurs" = "funding_employers",
    "autres organismes" = "funding_other_bodies",
    "nombre total de financements" = "funding_total",
    "nombre total d'inscrits n'ayant beneficie d'aucun financement" = "enrolled_no_funding"
  )
)

vae_col_items <- c(
  "livrets 1 deposes" = "vae_booklet1_submitted",
  "recevabilite" = "vae_admissible",
  "livrets 2 deposes" = "vae_booklet2_submitted",
  "validation totale" = "vae_full_validation",
  "validations totales" = "vae_full_validation",
  "validation partielle" = "vae_partial_validation",
  "validations partielles" = "vae_partial_validation",
  "aucune validation" = "vae_no_validation",
  "total examines" = "vae_examined"
)

lookup_prefix <- function(label, table, context) {
  n <- norm_label(label)
  hit <- vapply(n, function(v) {
    m <- names(table)[startsWith(v, names(table))]
    if (!length(m)) return(NA_character_)
    table[[m[which.max(nchar(m))]]]
  }, character(1), USE.NAMES = FALSE)
  if (anyNA(hit)) {
    stop("Unknown label(s) in ", context, ": ",
         paste(unique(label[is.na(hit)]), collapse = " | "), call. = FALSE)
  }
  hit
}

locate_blocks <- function(cells_sheet) {
  a <- cells_sheet[cells_sheet$col == 1, ]
  n <- norm_label(a$value)
  found <- lapply(names(block_patterns), function(b) {
    rows <- a$row[grepl(block_patterns[[b]], n, perl = TRUE)]
    if (length(rows) > 1) {
      stop("Block '", b, "' found ", length(rows), " times in sheet ",
           cells_sheet$sheet[1], call. = FALSE)
    }
    if (length(rows)) data.frame(block = b, start = rows) else NULL
  })
  blocks <- do.call(rbind, found)
  missing <- setdiff(required_blocks, blocks$block)
  if (length(missing)) {
    stop("Missing block(s) in sheet ", cells_sheet$sheet[1], ": ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  blocks <- blocks[order(blocks$start), ]
  blocks$end <- c(blocks$start[-1] - 1L, max(cells_sheet$row))
  blocks
}

# Extract cells of one block in long format with carried-forward row labels.
extract_block <- function(cells_sheet, block, start, end) {
  header_row <- if (block == "vae_region") start + 1L else start
  hdr <- cells_sheet[cells_sheet$row == header_row & cells_sheet$col >= 4, ]
  body <- cells_sheet[cells_sheet$row > header_row & cells_sheet$row <= end, ]

  rows <- sort(unique(body$row))
  lab <- function(r, k) {
    v <- body$value[body$row == r & body$col == k]
    if (length(v)) v else NA_character_
  }
  la <- vapply(rows, lab, character(1), k = 1)
  lb <- vapply(rows, lab, character(1), k = 2)
  lc <- vapply(rows, lab, character(1), k = 3)

  is_note <- !is.na(la) & grepl(note_pattern, norm_label(la))
  notes <- data.frame(sheet = rep(cells_sheet$sheet[1], sum(is_note)),
                      block = rep(block, sum(is_note)),
                      address = paste0("A", rows[is_note], recycle0 = TRUE),
                      text = la[is_note], stringsAsFactors = FALSE)

  # Carry forward: A over the block, B within an A group.
  ca <- cb <- NA_character_
  carried_a <- carried_b <- character(length(rows))
  for (i in seq_along(rows)) {
    if (is_note[i]) { carried_a[i] <- carried_b[i] <- NA; next }
    if (!is.na(la[i])) { ca <- la[i]; cb <- NA_character_ }
    if (!is.na(lb[i])) cb <- lb[i]
    carried_a[i] <- ca
    carried_b[i] <- cb
  }
  row_df <- data.frame(row = rows, label_a = carried_a, label_b = carried_b,
                       label_c = lc, is_note = is_note, stringsAsFactors = FALSE)

  vals <- body[body$col >= 4 & body$row %in% rows[!is_note], ]
  if (!nrow(vals)) return(list(values = NULL, notes = notes))
  vals <- merge(vals, row_df[!row_df$is_note, ], by = "row")
  vals$col_label <- hdr$value[match(vals$col, hdr$col)]
  if (nrow(hdr) && anyNA(vals$col_label)) {
    stop("Value without column header in sheet ", cells_sheet$sheet[1],
         ", block ", block, ": ", paste(vals$address[is.na(vals$col_label)],
                                        collapse = ", "), call. = FALSE)
  }
  vals$block <- block
  list(values = vals, notes = notes)
}

# Derive standard dimensions (item, sex, population, training_year, measure).
derive_dimensions <- function(v, sheet) {
  b <- v$block[1]
  n_col <- norm_label(v$col_label)
  v$sex <- NA_character_
  v$population <- "all"
  v$training_year <- NA_character_
  v$measure_type <- "count"
  v$geo_label_raw <- NA_character_

  sex_from_header <- function(h) {
    out <- rep(NA_character_, length(h))
    out[h == "femmes"] <- "F"
    out[h == "hommes"] <- "M"
    out[h %in% c("total", "dont etrangers", "taux d'interruption de formation")] <- "T"
    out
  }

  if (b == "enrolment") {
    base <- lookup_prefix(v$label_a, row_items$enrolment, paste(sheet, b))
    sub <- ifelse(is.na(v$label_c), "",
           ifelse(norm_label(v$label_c) == "vae partielle", "_partial_vae",
           ifelse(norm_label(v$label_c) == "hors vae", "_excl_vae",
           ifelse(norm_label(v$label_c) == "dont neo bacheliers", "_recent_bac",
                  NA_character_))))
    if (anyNA(sub)) stop("Unknown sub-label in ", sheet, " enrolment", call. = FALSE)
    v$item <- paste0(base, sub)
    v$training_year <- training_year_from_label(v$label_b)
    v$sex <- sex_from_header(n_col)
    v$population[n_col == "dont etrangers"] <- "foreign"
  } else if (b %in% c("interruptions_all", "interruptions_definitive")) {
    suffix <- sub("^interruptions_", "", b)
    is_rate <- n_col == "taux d'interruption de formation"
    v$item <- ifelse(is_rate, paste0("interruption_rate_", suffix), b)
    v$measure_type[is_rate] <- "rate_pct"
    v$training_year <- training_year_from_label(v$label_a)
    v$sex <- sex_from_header(n_col)
  } else if (b == "interruption_reasons") {
    v$item <- lookup_prefix(v$label_a, row_items$interruption_reasons, paste(sheet, b))
    v$training_year <- "ALL"
    v$sex <- sex_from_header(n_col)
  } else if (b == "diplomas") {
    route <- lookup_prefix(v$label_a, row_items$diplomas, paste(sheet, b))
    stage <- ifelse(norm_label(v$label_c) == "presentes", "candidates_exam",
             ifelse(norm_label(v$label_c) == "recus", "graduates", NA_character_))
    if (anyNA(stage)) stop("Unknown diploma stage in ", sheet, call. = FALSE)
    v$item <- paste0(stage, "_", route)
    v$training_year <- "ALL"
    v$sex <- sex_from_header(n_col)
  } else if (b == "selection") {
    v$item <- lookup_prefix(v$label_a, row_items$selection, paste(sheet, b))
    v$training_year <- "1"
    v$sex <- sex_from_header(n_col)
  } else if (b == "legal_status") {
    v$item <- lookup_prefix(v$label_a, row_items$legal_status, paste(sheet, b))
    v$sex <- "T"
    v$training_year <- "ALL"
  } else if (b == "funding") {
    v$item <- lookup_prefix(v$label_a, row_items$funding, paste(sheet, b))
    v$training_year <- training_year_from_label(v$col_label)
    v$sex <- "T"
  } else if (b == "vae_region") {
    v$item <- lookup_prefix(v$col_label, vae_col_items, paste(sheet, b))
    v$geo_label_raw <- v$label_a
    v$sex <- "T"
    v$training_year <- "ALL"
  }
  if (anyNA(v$sex)) stop("Unmapped column header in ", sheet, " ", b, call. = FALSE)
  if (anyNA(v$training_year)) stop("Unmapped training year in ", sheet, " ", b, call. = FALSE)
  v
}

parse_diploma_sheet <- function(cells, sheet) {
  cs <- cells[cells$sheet == sheet, ]
  blocks <- locate_blocks(cs)
  title <- cs$value[cs$address == "A1"]
  parts <- lapply(seq_len(nrow(blocks)), function(i) {
    extract_block(cs, blocks$block[i], blocks$start[i], blocks$end[i])
  })
  values <- do.call(rbind, lapply(parts, function(p) {
    if (is.null(p$values)) NULL else derive_dimensions(p$values, sheet)
  }))
  notes <- do.call(rbind, lapply(parts, `[[`, "notes"))

  vae_title <- NA_character_
  if ("vae_region" %in% blocks$block) {
    vae_title <- cs$value[cs$row == blocks$start[blocks$block == "vae_region"] & cs$col == 1]
  }
  pv <- parse_value(values$value)
  data.frame(
    source_sheet = sheet,
    source_cell = values$address,
    diploma_code = if (sheet == "TOTAL") "ALL" else sheet,
    block = values$block,
    item = values$item,
    sex = values$sex,
    population = values$population,
    training_year = values$training_year,
    geo_label_raw = values$geo_label_raw,
    geo_code = ifelse(is.na(values$geo_label_raw), "AGG_FRANCE",
                      map_geo_label(values$geo_label_raw)),
    measure_type = values$measure_type,
    value_raw = values$value,
    value = pv$value,
    value_status = pv$value_status,
    row_label = trimws(paste(ifelse(is.na(values$label_a), "", values$label_a),
                             ifelse(is.na(values$label_b), "", values$label_b),
                             ifelse(is.na(values$label_c), "", values$label_c),
                             sep = " | ")),
    col_label = values$col_label,
    table_source = ifelse(values$block == "vae_region",
                          sub("^.*Source\\s*:\\s*", "", vae_title),
                          ifelse(values$item == "parcoursup_applicants",
                                 "Parcoursup 2024 - traitements SIES",
                                 "DREES, enquete Ecoles 2024")),
    stringsAsFactors = FALSE
  ) -> out
  out <- out[order(match(out$block, names(block_patterns)), out$item,
                   out$training_year, out$sex), ]
  rownames(out) <- NULL
  attr(out, "notes") <- notes
  attr(out, "title") <- title
  out
}

parse_national <- function(cells) {
  sheets <- diploma_sheet_names()
  missing <- setdiff(sheets, unique(cells$sheet))
  if (length(missing)) stop("Missing diploma sheet(s): ", paste(missing, collapse = ", "))
  res <- lapply(sheets, parse_diploma_sheet, cells = cells)
  out <- do.call(rbind, res)
  attr(out, "notes") <- do.call(rbind, lapply(res, attr, "notes"))
  attr(out, "titles") <- data.frame(sheet = sheets,
                                    title = vapply(res, attr, character(1), "title"))
  out
}
