# Data dictionary: column-level and item-level documentation of the
# harmonised tables. Descriptions are written here; statistics (counts,
# observed values, source labels) are computed from the data themselves.

column_docs <- function() {
  d <- function(table, column, type, description) {
    data.frame(table = table, column = column, type = type,
               description = description, stringsAsFactors = FALSE)
  }
  common <- function(t) rbind(
    d(t, "source_sheet", "character", "Worksheet of the raw workbook the value comes from."),
    d(t, "source_cell", "character", "Cell address (A1 notation) of the value in the raw workbook."),
    d(t, "diploma_code", "character", "Diploma code (worksheet name in the raw file); 'ALL' = all social-work programmes."),
    d(t, "item", "character", "Harmonised indicator identifier (see items dictionary)."),
    d(t, "sex", "character", "F = women, M = men, T = both sexes."),
    d(t, "training_year", "character", "Training year: '1', '2', '3' or 'ALL' (all years)."),
    d(t, "geo_code", "character", "INSEE region code (COG) or project aggregate code prefixed 'AGG_'."),
    d(t, "geo_label_raw", "character", "Geography label exactly as written in the raw file."),
    d(t, "measure_type", "character", "count, rate_pct (interruption rate, %) or share_female_pct (share of women, %)."),
    d(t, "value_raw", "character", "Cell content exactly as stored in the raw file."),
    d(t, "value", "numeric", "Numeric published value; empty when value_status is not 'observed'."),
    d(t, "value_status", "character", "observed; suppressed ('s.', statistical confidentiality); not_applicable ('-'); not_available ('n.d')."),
    d(t, "col_label", "character", "Column header of the value in the raw file."),
    d(t, "table_source", "character", "Data source stated in the raw file for this table."),
    d(t, "qc_flags", "character", "Ids of quality rules that failed or flagged this cell (see quality_rules)."))
  out <- rbind(
    common("national"),
    d("national", "block", "character", "Table (block) of the diploma sheet the value belongs to."),
    d("national", "population", "character", "all = all students; foreign = foreign students ('Dont etrangers')."),
    d("national", "row_label", "character", "Row labels (columns A | B | C) of the raw table, carried forward over merged cells."),
    d("national", "value_reconstructed", "numeric", "Conditional reconstruction under a documented assumption (see results/quality/reconstructions_log.csv); empty for all other cells. Never filled for suppressed or unavailable cells. Not used by default: analyses use 'value'."),
    d("national", "reconstruction_id", "character", "Id of the conditional reconstruction (R01, ...), if any."),
    common("regional"),
    d("regional", "table_title", "character", "Title of the regional sheet (cell A1)."),
    d("diplomas", "diploma_code", "character", "Diploma code."),
    d("diplomas", "diploma_label_fr", "character", "Full diploma name (French) as in 'Descriptif des formations'."),
    d("diplomas", "footnote_call", "character", "Footnote call attached to the code in the raw file ('[4]' = accessible via Parcoursup)."),
    d("diplomas", "duration_text", "character", "Normal training duration as written in the raw file."),
    d("diplomas", "admission_text", "character", "Admission requirements as written in the raw file (continuation rows joined with ' ; ')."),
    d("diplomas", "rncp_level", "integer", "Level of the diploma (national qualifications framework, 3 to 7)."),
    d("diplomas", "level_equivalent_fr", "character", "Equivalent academic diploma (French) as written in the raw file."),
    d("diplomas", "max_training_years", "integer", "Derived: normal maximum number of training years (ceiling of months / 12); empty for hour-based durations."),
    d("diplomas", "source_cell", "character", "Cell of the diploma code in 'Descriptif des formations'."),
    d("geography", "geo_code", "character", "INSEE region code (COG) or 'AGG_' aggregate code."),
    d("geography", "geo_name", "character", "Region / aggregate name (ASCII)."),
    d("geography", "geo_level", "character", "region_metro, region_drom, aggregate_metro, aggregate_drom, aggregate_france."),
    # Long series 1967-2025 (statistical unit: national aggregate of a diploma / level / all diplomas, per year).
    d("series", "source_sheet", "character", "'Chrono ...' worksheet of the long-series workbook."),
    d("series", "source_cell", "character", "Cell address (A1 notation) in the long-series workbook."),
    d("series", "measure", "character", "n_trainings, enrolled_year1, enrolled_total, interruption_rate_year1, interruption_rate, graduates (excl. VAE), share_women_graduates."),
    d("series", "unit", "character", "count or percent."),
    d("series", "row_type", "character", "level (subtotal 'Niveau N'), diploma, specialty (DEAES specialty, a 'dont' breakdown), total ('Ensemble')."),
    d("series", "level", "integer", "Qualification level block the row belongs to (3-7); empty for the total. DEETS, DEASS, DEES, DEEJE, DECESF: level 5 until 2020, level 6 from 2021."),
    d("series", "diploma_code", "character", "Diploma code; historical DEAMP and DEAVS; DEIS row = DSTS until 2006; LEVEL_n for subtotals; ALL for 'Ensemble'; DEAES_SPE_* for specialties."),
    d("series", "label_raw", "character", "Row label exactly as in the raw file (with footnote calls)."),
    d("series", "label", "character", "Row label without footnote calls."),
    d("series", "note_calls", "character", "Footnote numbers called by the row label, ';'-separated (sheet-specific numbering)."),
    d("series", "year", "integer", "Survey year (column header)."),
    d("series", "year_note", "character", "Footnote called by the year header (e.g. 2022 (5) = definition break of interruption rates)."),
    d("series", "value_raw", "character", "Cell content as stored; empty when the cell is empty."),
    d("series", "value", "numeric", "Numeric published value; empty when value_status is not 'observed'."),
    d("series", "value_status", "character", "observed; suppressed ('s.'); not_applicable ('-'); not_surveyed (empty 2001 cell, no survey that year); empty (empty cell: diploma not yet created, not yet in scope, or extinct)."),
    d("series", "creation_date", "character", "Diploma creation date(s) from column B of 'Chrono diplomes' (e.g. '1990/2004' = CAFAD then DEAVS)."),
    d("series", "break_flags", "character", "Ids of series breaks affecting the value or its comparison with the previous year (see series_longues_breaks.csv)."),
    # Synthetic population (statistical unit: synthetic establishment x programme; NOT real schools).
    d("synthetic_population", "unit_id", "character", "Synthetic unit identifier SYN-Unnnn (establishment x programme)."),
    d("synthetic_population", "establishment_id", "character", "Synthetic establishment identifier SYN-Ennnn; an invented grouping of units within a region."),
    d("synthetic_population", "region", "character", "INSEE region code (real region; unit counts per region x diploma equal published programme counts)."),
    d("synthetic_population", "diploma_code", "character", "Diploma of the programme; stratification variable of the designs."),
    d("synthetic_population", "legal_status", "character", "public, private_nonprofit, private_other, undefined; counts per diploma equal published counts; assigned at random within diploma."),
    d("synthetic_population", "size_class", "character", "Class of enrolled_prev: S1_le20, S2_21_60, S3_61_150, S4_gt150 (available for alternative stratifications)."),
    d("synthetic_population", "capacity_year1", "integer", "Synthetic year-1 capacity: enrolled_year1 x U(1.0, 1.3), rounded up."),
    d("synthetic_population", "enrolled_prev", "integer", "Auxiliary variable known for all units: last year's enrolment = enrolled / (1 + published diploma growth 2023-2024) x lognormal noise."),
    d("synthetic_population", "enrolled", "integer", "Enrolled students; totals per region x diploma equal the published 2024 totals (split across units by lognormal weights, sum-preserving rounding)."),
    d("synthetic_population", "enrolled_year1", "integer", "Binomial(enrolled, unit rate around the published year-1 share of the diploma)."),
    d("synthetic_population", "women", "integer", "Binomial(enrolled, unit rate around the published share of women of the diploma)."),
    d("synthetic_population", "interruptions_definitive", "integer", "Binomial(enrolled, unit rate around published definitive interruptions / enrolled). Not the official interruption rate (different denominator)."),
    d("synthetic_population", "candidates", "integer", "Binomial(enrolled, unit rate around published exam candidates / enrolled)."),
    d("synthetic_population", "graduates", "integer", "Binomial(candidates, unit rate around the published success rate)."),
    d("synthetic_population", "is_private", "integer", "1 if legal_status is private (non-profit or other), else 0."),
    d("synthetic_population", "high_interruption", "integer", "1 if interruptions_definitive / enrolled > 10 %, else 0."),
    d("synthetic_population", "synthetic", "logical", "Always TRUE: marks every row as synthetic.")
  )
  # Population v2 (lot C): same columns, single status per establishment, two weaker auxiliaries.
  v1 <- out[out$table == "synthetic_population", ]
  v2 <- transform(v1, table = "synthetic_population_v2")
  v2$description[v2$column == "establishment_id"] <-
    "Synthetic establishment identifier SYN-Ennnn; invented grouping of units within a region x legal status group (one status per establishment)."
  v2$description[v2$column == "legal_status"] <-
    "public, private_nonprofit, private_other, undefined; counts per diploma equal published counts; drawn per programme within diploma, then establishments are formed within region x status, so every establishment has a single status."
  rbind(out, v2,
    d("synthetic_population_v2", "enrolled_prev_mid", "integer", "Weaker auxiliary (sensitivity): enrolled / (1 + growth) x mean-one lognormal noise, sdlog 0.38 (correlation with enrolled ~0.89)."),
    d("synthetic_population_v2", "enrolled_prev_low", "integer", "Weak auxiliary (sensitivity): enrolled / (1 + growth) x mean-one lognormal noise, sdlog 1.00 (correlation with enrolled ~0.60)."))
}

item_docs <- function() {
  i <- c(
    enrolled = "Enrolled students (started a training session during 2024)",
    enrolled_reduced_schooling_partial_vae = "of which: reduced schooling after partial VAE",
    enrolled_reduced_schooling_excl_vae = "of which: reduced schooling outside VAE",
    enrolled_repeating = "of which: repeating students",
    enrolled_new = "of which: newly enrolled students",
    enrolled_new_recent_bac = "of which newly enrolled: recent baccalaureate holders (year 1)",
    interruptions_all = "Students who interrupted their training (partially or definitively)",
    interruption_rate_all = "Interruption rate, partial or definitive (%, denominator = enrolment proxy)",
    interruptions_definitive = "Students who definitively interrupted their training",
    interruption_rate_definitive = "Definitive interruption rate (%, denominator = enrolment proxy)",
    reason_exclusion = "Main reason of definitive interruption: definitive exclusion",
    reason_transfer_reorientation = "Main reason: change of school or reorientation",
    reason_job_situation_change = "Main reason: change of professional situation",
    reason_personal = "Main reason: personal reasons (health, family, maternity leave...)",
    reason_internship_workstudy = "Main reason: difficulties with internship or work-study",
    reason_academic = "Main reason: academic difficulties",
    reason_financial = "Main reason: financial reasons",
    reason_other = "Main reason: other",
    reason_unknown = "Main reason: unknown",
    reason_total = "Total of definitive interruptions by main reason",
    candidates_exam_standard = "Candidates sitting the diploma exams (excluding VAE and reduced schooling)",
    graduates_standard = "Graduates (excluding VAE and reduced schooling)",
    candidates_exam_partial_vae = "Candidates sitting the exams after partial VAE",
    graduates_partial_vae = "Graduates after partial VAE",
    candidates_exam_reduced_schooling = "Candidates sitting the exams with reduced schooling (excl. VAE)",
    graduates_reduced_schooling = "Graduates with reduced schooling (excl. VAE)",
    selection_candidates = "Candidates who sat selection tests or applied (excl. Parcoursup)",
    selection_admitted = "Candidates admitted after selection (excl. Parcoursup)",
    parcoursup_applicants = "Applicants via Parcoursup (non work-study programmes); source Parcoursup 2024 - SIES",
    programmes_public = "Number of programmes in public establishments",
    programmes_private_nonprofit = "Number of programmes in private non-profit establishments",
    programmes_private_other = "Number of programmes in other private establishments",
    programmes_undefined = "Number of programmes with undefined legal status",
    programmes_total = "Number of programmes (an establishment counts once per programme)",
    funding_regional_council = "Enrolled students funded by the regional council",
    funding_departmental_council = "Enrolled students funded by the departmental council",
    funding_opco = "Enrolled students funded by an OPCO (former OPCA)",
    funding_pole_emploi = "Enrolled students funded by Pole emploi",
    funding_employers = "Enrolled students funded by employers",
    funding_other_bodies = "Enrolled students funded by other bodies",
    funding_total = "Total number of fundings (a student may have several)",
    enrolled_no_funding = "Enrolled students without any funding",
    vae_booklet1_submitted = "VAE: booklets 1 submitted (DGCS/ASP)",
    vae_admissible = "VAE: admissibility decisions (DGCS/ASP)",
    vae_booklet2_submitted = "VAE: booklets 2 submitted (DGCS/ASP)",
    vae_full_validation = "VAE: full validations",
    vae_partial_validation = "VAE: partial validations",
    vae_no_validation = "VAE: no validation",
    vae_examined = "VAE: total applications examined (DEPP survey n. 62)"
  )
  data.frame(item = names(i), description = unname(i), stringsAsFactors = FALSE)
}

build_items_dictionary <- function(nat, reg) {
  docs <- item_docs()
  summ <- function(df, table) {
    sp <- split(df, df$item)
    do.call(rbind, lapply(names(sp), function(k) {
      x <- sp[[k]]
      data.frame(
        item = k, table = table,
        measure_type = paste(sort(unique(x$measure_type)), collapse = ";"),
        n_records = nrow(x),
        n_observed = sum(x$value_status == "observed"),
        n_suppressed = sum(x$value_status == "suppressed"),
        n_not_applicable = sum(x$value_status == "not_applicable"),
        n_not_available = sum(x$value_status == "not_available"),
        min_value = suppressWarnings(min(x$value, na.rm = TRUE)),
        max_value = suppressWarnings(max(x$value, na.rm = TRUE)),
        source_sheets = paste(head(unique(x$source_sheet), 4), collapse = "; "),
        example_source_label = if ("row_label" %in% names(x)) x$row_label[1] else x$table_title[1],
        stringsAsFactors = FALSE)
    }))
  }
  out <- rbind(summ(nat, "national"), summ(reg, "regional"))
  out$min_value[!is.finite(out$min_value)] <- NA
  out$max_value[!is.finite(out$max_value)] <- NA
  out <- merge(docs, out, by = "item", all.y = TRUE)
  if (anyNA(out$description)) {
    stop("Undocumented item(s): ", paste(out$item[is.na(out$description)], collapse = ", "))
  }
  out[order(out$table, out$item), ]
}

build_columns_dictionary <- function(tables) {
  docs <- column_docs()
  rows <- lapply(names(tables), function(t) {
    df <- tables[[t]]
    data.frame(
      table = t, column = names(df),
      n_missing = vapply(df, function(v) sum(is.na(v) | v == ""), numeric(1)),
      n_distinct = vapply(df, function(v) length(unique(v)), numeric(1)),
      examples = vapply(df, function(v) {
        u <- unique(v[!is.na(v) & v != ""])
        paste(head(substr(as.character(u), 1, 40), 3), collapse = " | ")
      }, character(1)),
      stringsAsFactors = FALSE)
  })
  out <- merge(do.call(rbind, rows), docs, by = c("table", "column"), all.x = TRUE, sort = FALSE)
  if (anyNA(out$description)) {
    miss <- is.na(out$description)
    stop("Undocumented column(s): ",
         paste(out$table[miss], out$column[miss], sep = ".", collapse = ", "), call. = FALSE)
  }
  out[order(match(out$table, names(tables))), c("table", "column", "type", "description",
                                                  "n_missing", "n_distinct", "examples")]
}
