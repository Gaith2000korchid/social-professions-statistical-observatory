# Quality checks for the harmonised "Ecoles 2024" tables.
#
# Principles
# - No published value is ever modified: checks only report.
# - Each check returns one row per evaluated unit with status
#   pass / fail / not_evaluable / flag (flag = statistical particularity,
#   not an error).
# - "-" (not applicable) is treated as a structural zero in sums;
#   "s." (suppressed) and "n.d" (not available) make an identity
#   not evaluable rather than failing it.
# - A failing count identity is classified "minor_discrepancy" when
#   |difference| <= minor_tol (default 2 units, i.e. compatible with
#   rounding/secret-related adjustments) and "anomaly" otherwise.

rule_catalogue <- function() {
  r <- function(id, cat, desc, rationale) {
    data.frame(rule_id = id, category = cat, description = desc,
               rationale = rationale, stringsAsFactors = FALSE)
  }
  rbind(
    r("S01", "structure", "Workbook contains the 38 expected sheets",
      "Detects upstream re-structuring of the publication."),
    r("S02", "structure", "Every numeric or coded data cell is captured exactly once by the parsers",
      "Guarantees completeness of the import (no silently dropped cell)."),
    r("S03", "structure", "Data cells only contain numbers or the documented codes 's.', '-', 'n.d'",
      "Unknown codes would be mis-read as missing values."),
    r("S04", "structure", "Harmonised keys are unique",
      "Duplicated keys would double-count in aggregations."),
    r("N01", "national_identity", "Women + Men = Total (counts)",
      "Accounting identity of sex breakdowns."),
    r("N02", "national_identity", "Sum over training years 1-3 = Total",
      "Accounting identity of training-year breakdowns ('-' = 0)."),
    r("N03", "national_identity", "Sum of interruption reasons = total of reasons",
      "Accounting identity within the reasons table."),
    r("N04", "national_identity", "Total of reasons = definitive interruptions (all years)",
      "Both tables describe the same population of definitive interruptions."),
    r("N05", "national_identity", "Sum of legal statuses = total number of programmes",
      "Accounting identity."),
    r("N06", "national_identity", "Sum of funding bodies = total number of fundings",
      "Accounting identity."),
    r("N07", "national_bound", "Sub-populations do not exceed their parent population",
      "e.g. graduates <= candidates, repeating <= enrolled, foreign <= all."),
    r("N08", "national_bound", "New entrants + repeating students <= enrolled",
      "Both are disjoint subsets of enrolled students."),
    r("N09", "national_identity", "Sum of the 15 diploma sheets = TOTAL sheet",
      "TOTAL is the aggregation of all diplomas."),
    r("N10", "national_bound", "Fundings + students without funding >= enrolled",
      "Stated in the sheet note (a student can have several fundings)."),
    r("N11", "range", "Rates and shares lie within [0, 100]",
      "Percentages by definition."),
    r("R01", "regional_identity", "Sum of the 13 metropolitan regions = France metropolitaine",
      "Geographic aggregation (counts only)."),
    r("R02", "regional_identity", "France metropolitaine + DROM = France entiere",
      "Geographic aggregation (counts only)."),
    r("R03", "regional_identity", "Sum of diploma columns = Total column",
      "Aggregation across diplomas (counts only)."),
    r("R04", "regional_bound", "No students/graduates where the number of programmes is 0",
      "A region without a programme cannot enrol or graduate students for it."),
    r("X01", "cross_table", "Regional 'France entiere' count = national diploma-sheet value",
      "Same quantity published twice."),
    r("X02", "cross_table", "Regional female share (France entiere) = 100 * F / T from national counts (tolerance 0.06 pt)",
      "Same quantity published twice; tolerance covers rounding to 0.1."),
    r("X03", "cross_table", "Regional rate (France entiere) = national rate (tolerance 0.06 pt)",
      "Same quantity published twice."),
    r("X04", "cross_table", "Sheet 'VAE totale' = full validations in the VAE block of each diploma sheet",
      "Same administrative source (DGCS/ASP, DEPP) published twice."),
    r("X05", "cross_table", "Sheet 'Reg interruptions' matches national definitive (vs all) interruptions",
      "Resolves the ambiguous scope wording of the sheet."),
    r("P01", "particularity", "VAE: admissible booklets 1 exceed booklets 1 submitted",
      "Possible when admissibility relates to booklets submitted the previous year: flagged, not corrected."),
    r("P02", "particularity", "Interruption rate above 20 %",
      "Unusually high value worth contextualising (small programmes, level 3)."),
    r("P03", "particularity", "Rates published with heterogeneous precision (1 decimal vs full precision)",
      "Presentation heterogeneity; affects comparisons and rounding tolerances."),
    r("P04", "particularity", "Students enrolled in a training year beyond the normal duration of the programme",
      "Possible with extended/part-time paths; normal duration from sheet 'Descriptif des formations'."),
    r("P05", "particularity", "Definitive interruptions in 2024 exceed students enrolled in 2024 (region x diploma)",
      "Possible: enrolment only counts students who started a session in 2024, while students of earlier cohorts can interrupt in 2024.")
  )
}

qc_row <- function(rule_id, sheet, scope, cells, observed, expected, status,
                   classification = NA_character_, comment = NA_character_) {
  n <- max(length(scope), length(observed), length(status), 1)
  data.frame(rule_id = rep(rule_id, n), source_sheet = rep_len(sheet, n),
             scope = rep_len(scope, n), cells = rep_len(cells, n),
             observed = rep_len(as.numeric(observed), n),
             expected = rep_len(as.numeric(expected), n),
             difference = rep_len(as.numeric(observed) - as.numeric(expected), n),
             status = rep_len(status, n),
             classification = rep_len(classification, n),
             comment = rep_len(comment, n), stringsAsFactors = FALSE)
}

empty_qc <- function() qc_row("", "", "", "", numeric(), numeric(), character())[0, ]

# Value usable in a sum: "-" counts as 0; s./n.d are unusable.
sum_value <- function(value, status) ifelse(status == "not_applicable", 0, value)
usable <- function(status) status %in% c("observed", "not_applicable")

classify_identity <- function(diff, minor_tol = 2) {
  ifelse(is.na(diff), NA_character_,
  ifelse(diff == 0, NA_character_,
  ifelse(abs(diff) <= minor_tol, "minor_discrepancy", "anomaly")))
}

# Generic identity: for each group, sum(parts) == total.
# `parts` and `total` are data frames with columns key, value, value_status, source_cell.
identity_check <- function(rule_id, parts, total, key, sheet_col = "source_sheet",
                           tol = 0, minor_tol = 2) {
  if (!nrow(parts) || !nrow(total)) return(empty_qc())
  parts$k <- do.call(paste, c(parts[key], sep = " / "))
  total$k <- do.call(paste, c(total[key], sep = " / "))
  out <- lapply(split(parts, parts$k), function(p) {
    t <- total[total$k == p$k[1], ]
    if (nrow(t) != 1) return(NULL)
    ok <- all(usable(p$value_status)) && usable(t$value_status)
    obs <- if (ok) sum(sum_value(p$value, p$value_status)) else NA
    exp <- if (usable(t$value_status)) sum_value(t$value, t$value_status) else NA
    status <- if (!ok) "not_evaluable" else if (abs(obs - exp) <= tol) "pass" else "fail"
    qc_row(rule_id, t[[sheet_col]], p$k[1],
           paste(c(paste0(p[[sheet_col]], "!", p$source_cell),
                   paste0("total=", t[[sheet_col]], "!", t$source_cell)), collapse = ";"),
           obs, exp, status,
           if (status == "fail") classify_identity(obs - exp, minor_tol) else NA)
  })
  do.call(rbind, out)
}

# Generic bound: sub <= parent, matched on key.
bound_check <- function(rule_id, sub, parent, key, label) {
  if (!nrow(sub) || !nrow(parent)) return(empty_qc())
  m <- merge(sub, parent, by = key, suffixes = c("_sub", "_par"))
  if (!nrow(m)) return(empty_qc())
  ok <- m$value_status_sub == "observed" & m$value_status_par == "observed"
  status <- ifelse(!ok, "not_evaluable", ifelse(m$value_sub <= m$value_par, "pass", "fail"))
  qc_row(rule_id, m$source_sheet_sub,
         paste(label, do.call(paste, c(m[key], sep = " / ")), sep = " : "),
         paste0(m$source_sheet_sub, "!", m$source_cell_sub, ";",
                m$source_sheet_par, "!", m$source_cell_par),
         m$value_sub, m$value_par, status,
         ifelse(status == "fail", "anomaly", NA))
}

# ---------------------------------------------------------------------------

check_structure <- function(wb, nat, reg) {
  expected <- c("Sommaire", "Descriptif des formations", diploma_sheet_names(),
                regional_sheet_spec()$sheet)
  present <- wb$sheets$sheet
  s01 <- qc_row("S01", "(workbook)", "sheet inventory",
                paste(setdiff(expected, present), collapse = ";"),
                sum(expected %in% present), length(expected),
                if (setequal(expected, present)) "pass" else "fail",
                if (setequal(expected, present)) NA else "anomaly")

  data_sheets <- c(diploma_sheet_names(), regional_sheet_spec()$sheet)
  dc <- wb$cells[wb$cells$sheet %in% data_sheets, ]
  is_data <- !is.na(suppressWarnings(as.numeric(dc$value))) |
             trimws(dc$value) %in% c("s.", "-", "n.d")
  dc <- dc[is_data, ]
  parsed <- c(paste(nat$source_sheet, nat$source_cell),
              paste(reg$source_sheet, reg$source_cell))
  key <- paste(dc$sheet, dc$address)
  missing <- dc[!key %in% parsed, ]
  dup <- parsed[duplicated(parsed)]
  s02 <- qc_row("S02", "(data sheets)", "parsed coverage of data cells",
                paste(head(paste0(missing$sheet, "!", missing$address, recycle0 = TRUE), 50),
                      collapse = ";"),
                nrow(dc) - nrow(missing), nrow(dc),
                if (!nrow(missing) && !length(dup)) "pass" else "fail",
                if (!nrow(missing) && !length(dup)) NA else "anomaly",
                if (length(dup)) paste("duplicated:", length(dup)) else NA)

  unk <- c(nat$value_status, reg$value_status) == "unknown_code"
  s03 <- qc_row("S03", "(data sheets)", "documented value codes", "",
                sum(unk), 0, if (any(unk)) "fail" else "pass",
                if (any(unk)) "anomaly" else NA)

  nk <- c("diploma_code", "item", "sex", "population", "training_year", "geo_code")
  rk <- c("source_sheet", "diploma_code", "geo_code")
  d1 <- sum(duplicated(nat[nk])); d2 <- sum(duplicated(reg[rk]))
  s04 <- qc_row("S04", c("(national)", "(regional)"), c("national key", "regional key"),
                "", c(d1, d2), 0, ifelse(c(d1, d2) == 0, "pass", "fail"),
                ifelse(c(d1, d2) == 0, NA, "anomaly"))
  rbind(s01, s02, s03, s04)
}

check_national <- function(nat) {
  cnt <- nat[nat$measure_type == "count" & nat$geo_code == "AGG_FRANCE", ]
  k <- c("diploma_code", "item", "population", "training_year")
  res <- list()

  # N01 F + M = T
  fm <- cnt[cnt$sex %in% c("F", "M") & cnt$population == "all", ]
  tt <- cnt[cnt$sex == "T" & cnt$population == "all", ]
  res$N01 <- identity_check("N01", fm, tt, k)

  # N02 years sum = ALL
  ky <- c("diploma_code", "item", "sex", "population")
  yy <- cnt[cnt$training_year %in% c("1", "2", "3") &
            !cnt$item %in% c("enrolled_new_recent_bac", "selection_candidates",
                             "selection_admitted", "parcoursup_applicants"), ]
  ya <- cnt[cnt$training_year == "ALL", ]
  res$N02 <- identity_check("N02", yy, ya, ky)

  # N03 reasons
  kr <- c("diploma_code", "sex")
  rs <- cnt[startsWith(cnt$item, "reason_") & cnt$item != "reason_total", ]
  rt <- cnt[cnt$item == "reason_total", ]
  res$N03 <- identity_check("N03", rs, rt, kr)

  # N04 reasons total = definitive interruptions ALL
  di <- cnt[cnt$item == "interruptions_definitive" & cnt$training_year == "ALL", ]
  res$N04 <- identity_check("N04", rt, di, kr)

  # N05 legal status
  ls <- cnt[cnt$item %in% c("programmes_public", "programmes_private_nonprofit",
                            "programmes_private_other", "programmes_undefined"), ]
  lt <- cnt[cnt$item == "programmes_total", ]
  res$N05 <- identity_check("N05", ls, lt, "diploma_code")

  # N06 funding bodies
  kf <- c("diploma_code", "training_year")
  fb <- cnt[startsWith(cnt$item, "funding_") & cnt$item != "funding_total", ]
  ft <- cnt[cnt$item == "funding_total", ]
  res$N06 <- identity_check("N06", fb, ft, kf)

  # N07 bounds
  sel <- function(it, ...) {
    x <- cnt[cnt$item == it, ]
    f <- list(...)
    for (n in names(f)) x <- x[x[[n]] == f[[n]], ]
    x
  }
  kb <- c("diploma_code", "sex", "training_year")
  bounds <- list(
    list("enrolled_repeating", "enrolled"),
    list("enrolled_new", "enrolled"),
    list("enrolled_reduced_schooling_excl_vae", "enrolled"),
    list("enrolled_reduced_schooling_partial_vae", "enrolled"),
    list("graduates_standard", "candidates_exam_standard"),
    list("graduates_partial_vae", "candidates_exam_partial_vae"),
    list("graduates_reduced_schooling", "candidates_exam_reduced_schooling"),
    list("selection_admitted", "selection_candidates"),
    list("interruptions_definitive", "interruptions_all")
  )
  b <- lapply(bounds, function(p) {
    s <- sel(p[[1]], population = "all"); q <- sel(p[[2]], population = "all")
    bound_check("N07", s[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                q[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                kb, paste(p[[1]], "<=", p[[2]]))
  })
  # new entrants with recent bac <= new entrants (year 1)
  s <- sel("enrolled_new_recent_bac"); q <- sel("enrolled_new", training_year = "1")
  b[[length(b) + 1]] <- bound_check("N07", s[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                                    q[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                                    kb, "enrolled_new_recent_bac <= enrolled_new")
  # foreign <= all
  for (it in unique(cnt$item[cnt$population == "foreign"])) {
    s <- cnt[cnt$item == it & cnt$population == "foreign", ]
    q <- cnt[cnt$item == it & cnt$population == "all" & cnt$sex == "T", ]
    b[[length(b) + 1]] <- bound_check("N07", s[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                                      q[c(kb, "value", "value_status", "source_sheet", "source_cell")],
                                      kb, paste(it, "foreign <= all"))
  }
  res$N07 <- do.call(rbind, b)

  # N08 new + repeating <= enrolled
  ne <- sel("enrolled_new", population = "all"); rp <- sel("enrolled_repeating", population = "all")
  en <- sel("enrolled", population = "all")
  m <- merge(merge(ne, rp, by = kb, suffixes = c("_n", "_r")), en, by = kb)
  ok <- m$value_status_n == "observed" & m$value_status_r == "observed" & m$value_status == "observed"
  st <- ifelse(!ok, "not_evaluable", ifelse(m$value_n + m$value_r <= m$value, "pass", "fail"))
  res$N08 <- qc_row("N08", m$source_sheet, do.call(paste, c(m[kb], sep = " / ")),
                    paste0(m$source_sheet, "!", m$source_cell_n, ";", m$source_sheet, "!", m$source_cell_r, ";", m$source_sheet, "!", m$source_cell),
                    m$value_n + m$value_r, m$value, st, ifelse(st == "fail", "anomaly", NA))

  # N09 sum of diploma sheets = TOTAL
  kd <- c("item", "sex", "population", "training_year")
  parts <- cnt[cnt$diploma_code != "ALL" & cnt$block != "vae_region", ]
  tot <- cnt[cnt$diploma_code == "ALL", ]
  res$N09 <- identity_check("N09", parts, tot, kd)

  # N10 fundings + no funding >= enrolled
  ft2 <- sel("funding_total"); nf <- sel("enrolled_no_funding")
  en_t <- sel("enrolled", population = "all", sex = "T")
  m <- merge(merge(ft2, nf, by = c("diploma_code", "training_year"), suffixes = c("_f", "_n")),
             en_t, by = c("diploma_code", "training_year"))
  ok <- m$value_status_f == "observed" & m$value_status_n == "observed" & m$value_status == "observed"
  st <- ifelse(!ok, "not_evaluable", ifelse(m$value_f + m$value_n >= m$value, "pass", "fail"))
  res$N10 <- qc_row("N10", m$source_sheet, paste(m$diploma_code, m$training_year, sep = " / "),
                    paste0(m$source_sheet, "!", m$source_cell_f, ";", m$source_sheet, "!", m$source_cell_n, ";", m$source_sheet, "!", m$source_cell),
                    m$value_f + m$value_n, m$value, st, ifelse(st == "fail", "anomaly", NA))

  # N11 rate range
  rt <- nat[nat$measure_type != "count" & nat$value_status == "observed", ]
  st <- ifelse(rt$value >= 0 & rt$value <= 100, "pass", "fail")
  res$N11 <- qc_row("N11", rt$source_sheet, paste(rt$diploma_code, rt$item, rt$training_year),
                    paste0(rt$source_sheet, "!", rt$source_cell), rt$value, NA, st, ifelse(st == "fail", "anomaly", NA))
  do.call(rbind, res)
}

check_regional <- function(reg) {
  res <- list()
  cnt <- reg[reg$measure_type == "count", ]
  geo <- geo_reference()
  metro <- geo$geo_code[geo$geo_level == "region_metro"]

  # R01
  p <- cnt[cnt$geo_code %in% metro, ]; p$grp <- "metro"
  t <- cnt[cnt$geo_code == "AGG_FRMETRO", ]; t$grp <- "metro"
  res$R01 <- identity_check("R01", p, t, c("source_sheet", "diploma_code", "grp"))

  # R02 (individual DROM or DROM groups, whichever the sheet uses)
  p <- cnt[cnt$geo_code %in% c("AGG_FRMETRO", geo$geo_code[geo$geo_level %in% c("region_drom", "aggregate_drom")]), ]
  p$grp <- "france"
  t <- cnt[cnt$geo_code == "AGG_FRANCE", ]; t$grp <- "france"
  res$R02 <- identity_check("R02", p, t, c("source_sheet", "diploma_code", "grp"))

  # R03 diploma columns = Total
  p <- cnt[cnt$diploma_code != "ALL", ]
  t <- cnt[cnt$diploma_code == "ALL", ]
  res$R03 <- identity_check("R03", p, t, c("source_sheet", "geo_code"))

  # R04 no activity without programme
  prog <- reg[reg$source_sheet == "Reg formation", c("diploma_code", "geo_code", "value", "source_cell")]
  act <- cnt[cnt$source_sheet %in% c("Reg inscrits totaux", "Reg diplomés", "Reg présentés"), ]
  m <- merge(act, prog, by = c("diploma_code", "geo_code"), suffixes = c("", "_prog"))
  m <- m[!is.na(m$value_prog) & m$value_prog == 0, ]
  st <- ifelse(m$value_status != "observed", "not_evaluable", ifelse(m$value == 0, "pass", "fail"))
  res$R04 <- qc_row("R04", m$source_sheet, paste(m$diploma_code, m$geo_code, sep = " / "),
                    paste0(m$source_sheet, "!", m$source_cell, ";Reg formation!", m$source_cell_prog),
                    m$value, 0, st, ifelse(st == "fail", "anomaly", NA))

  # N11-like range check on regional percentages
  pc <- reg[reg$measure_type != "count" & reg$value_status == "observed", ]
  st <- ifelse(pc$value >= 0 & pc$value <= 100, "pass", "fail")
  res$N11 <- qc_row("N11", pc$source_sheet, paste(pc$diploma_code, pc$geo_code),
                    paste0(pc$source_sheet, "!", pc$source_cell), pc$value, NA, st, ifelse(st == "fail", "anomaly", NA))
  do.call(rbind, res)
}

check_cross <- function(nat, reg) {
  res <- list()
  natf <- nat[nat$geo_code == "AGG_FRANCE" & nat$population == "all", ]
  fe <- reg[reg$geo_code == "AGG_FRANCE", ]

  # X01 counts (excluding VAE totale, checked in X04, and 'Reg interruptions' in X05)
  c1 <- fe[fe$measure_type == "count" & !fe$source_sheet %in% c("VAE totale", "Reg interruptions"), ]
  m <- merge(c1, natf[natf$sex == "T", ], by = c("diploma_code", "item", "training_year"),
             suffixes = c("", "_nat"))
  ok <- m$value_status == "observed" & m$value_status_nat == "observed"
  st <- ifelse(!ok, "not_evaluable", ifelse(m$value == m$value_nat, "pass", "fail"))
  res$X01 <- qc_row("X01", m$source_sheet, paste(m$diploma_code, m$item, m$training_year, sep = " / "),
                    paste0(m$source_sheet, "!", m$source_cell, ";", m$source_sheet_nat, "!", m$source_cell_nat),
                    m$value, m$value_nat, st,
                    ifelse(st == "fail", classify_identity(m$value - m$value_nat), NA))
  unmatched <- nrow(c1) - nrow(m)

  # X02 female shares
  sh <- fe[fe$measure_type == "share_female_pct", ]
  f <- natf[natf$sex == "F" & natf$measure_type == "count", ]
  t <- natf[natf$sex == "T" & natf$measure_type == "count", ]
  ft <- merge(f, t, by = c("diploma_code", "item", "training_year"), suffixes = c("_f", "_t"))
  m <- merge(sh, ft, by = c("diploma_code", "item", "training_year"))
  ok <- m$value_status == "observed" & m$value_status_f == "observed" & m$value_status_t == "observed"
  expv <- 100 * m$value_f / m$value_t
  st <- ifelse(!ok, "not_evaluable", ifelse(abs(m$value - expv) <= 0.06, "pass", "fail"))
  res$X02 <- qc_row("X02", m$source_sheet, paste(m$diploma_code, m$item, sep = " / "),
                    paste0(m$source_sheet, "!", m$source_cell, ";", m$source_sheet_f, "!",
                           m$source_cell_f, "/", m$source_cell_t),
                    m$value, expv, st, ifelse(st == "fail", "anomaly", NA))

  # X03 rates
  rr <- fe[fe$measure_type == "rate_pct" & fe$source_sheet != "Reg interruptions (%)", ]
  m <- merge(rr, natf[natf$measure_type == "rate_pct", ],
             by = c("diploma_code", "item", "training_year"), suffixes = c("", "_nat"))
  ok <- m$value_status == "observed" & m$value_status_nat == "observed"
  st <- ifelse(!ok, "not_evaluable", ifelse(abs(m$value - m$value_nat) <= 0.06, "pass", "fail"))
  res$X03 <- qc_row("X03", m$source_sheet, paste(m$diploma_code, m$item, m$training_year, sep = " / "),
                    paste0(m$source_sheet, "!", m$source_cell, ";", m$source_sheet_nat, "!", m$source_cell_nat),
                    m$value, m$value_nat, st, ifelse(st == "fail", "anomaly", NA))

  # X04 VAE totale vs diploma VAE blocks
  vt <- reg[reg$source_sheet == "VAE totale" & reg$diploma_code != "ALL", ]
  vb <- nat[nat$block == "vae_region" & nat$item == "vae_full_validation", ]
  m <- merge(vt, vb, by = c("diploma_code", "geo_code"), suffixes = c("", "_blk"))
  ok <- m$value_status == "observed" & m$value_status_blk == "observed"
  st <- ifelse(!ok, "not_evaluable", ifelse(m$value == m$value_blk, "pass", "fail"))
  res$X04 <- qc_row("X04", m$source_sheet, paste(m$diploma_code, m$geo_code, sep = " / "),
                    paste0("VAE totale!", m$source_cell, ";", m$source_sheet_blk, "!", m$source_cell_blk),
                    m$value, m$value_blk, st,
                    ifelse(st == "fail", classify_identity(m$value - m$value_blk), NA))

  # X05 'Reg interruptions' (France entiere, counts): the sheet is expected to
  # hold definitive interruptions; the comment records whether the values
  # would also match all (partial + definitive) interruptions.
  ri <- fe[fe$source_sheet == "Reg interruptions", c("diploma_code", "value", "value_status", "source_cell")]
  pick <- function(it) {
    n <- natf[natf$item == it & natf$sex == "T" & natf$training_year == "ALL",
              c("diploma_code", "value", "value_status", "source_sheet", "source_cell")]
    names(n)[-1] <- paste0(names(n)[-1], "_", it)
    n
  }
  m <- merge(merge(ri, pick("interruptions_definitive"), by = "diploma_code"),
             pick("interruptions_all"), by = "diploma_code")
  ok <- m$value_status == "observed" & m$value_status_interruptions_definitive == "observed"
  st <- ifelse(!ok, "not_evaluable",
               ifelse(m$value == m$value_interruptions_definitive, "pass", "fail"))
  also_all <- m$value_status_interruptions_all == "observed" & m$value == m$value_interruptions_all
  res$X05 <- qc_row(
    "X05", "Reg interruptions", paste(m$diploma_code, "vs national interruptions_definitive"),
    paste0("Reg interruptions!", m$source_cell, ";", m$source_sheet_interruptions_definitive, "!",
           m$source_cell_interruptions_definitive),
    m$value, m$value_interruptions_definitive, st,
    ifelse(st == "fail", "anomaly", NA),
    ifelse(also_all, "also equals all interruptions", "differs from all interruptions"))
  out <- do.call(rbind, res)
  attr(out, "x01_unmatched") <- unmatched
  out
}

check_particularities <- function(nat, reg, desc = NULL) {
  res <- list()
  # P01 admissible > booklet1 submitted
  vb <- nat[nat$block == "vae_region", ]
  a <- vb[vb$item == "vae_admissible", ]; s <- vb[vb$item == "vae_booklet1_submitted", ]
  m <- merge(a, s, by = c("diploma_code", "geo_code"), suffixes = c("_a", "_s"))
  m <- m[m$value_status_a == "observed" & m$value_status_s == "observed" & m$value_a > m$value_s, ]
  res$P01 <- qc_row("P01", m$source_sheet_a, paste(m$diploma_code, m$geo_code, sep = " / "),
                    paste0(m$source_sheet_a, "!", m$source_cell_a, ";", m$source_sheet_s, "!", m$source_cell_s), m$value_a, m$value_s,
                    "flag", "statistical_particularity",
                    "admissibility may relate to booklets submitted earlier")

  # P02 high interruption rates
  rr <- rbind(nat[nat$measure_type == "rate_pct", c("source_sheet", "source_cell", "diploma_code", "geo_code", "item", "training_year", "value", "value_status")],
              reg[reg$measure_type == "rate_pct", c("source_sheet", "source_cell", "diploma_code", "geo_code", "item", "training_year", "value", "value_status")])
  h <- rr[rr$value_status == "observed" & rr$value > 20, ]
  res$P02 <- qc_row("P02", h$source_sheet, paste(h$diploma_code, h$geo_code, h$item, h$training_year, sep = " / "),
                    paste0(h$source_sheet, "!", h$source_cell), h$value, 20, "flag", "statistical_particularity",
                    "high but plausible; check programme size before interpretation")

  # P03 precision heterogeneity
  pr <- rbind(nat[nat$measure_type != "count", c("source_sheet", "value_raw", "value_status")],
              reg[reg$measure_type != "count", c("source_sheet", "value_raw", "value_status")])
  pr <- pr[pr$value_status == "observed", ]
  dec <- nchar(sub("^[^.]*\\.?", "", pr$value_raw))
  full <- dec > 3 & !grepl("(0000000|9999999)\\d$", pr$value_raw)
  tab <- aggregate(full ~ source_sheet, data.frame(source_sheet = pr$source_sheet, full = full), sum)
  tab$n <- aggregate(full ~ source_sheet, data.frame(source_sheet = pr$source_sheet, full = full), length)$full
  tab <- tab[tab$full > 0 & tab$full < tab$n, ]
  res$P03 <- qc_row("P03", tab$source_sheet, "mixed precision of published rates", "",
                    tab$full, tab$n, "flag", "presentation_heterogeneity",
                    "observed = cells at full precision; expected = all rate cells")

  # P04 enrolment beyond normal duration
  if (!is.null(desc)) {
    en <- nat[nat$item == "enrolled" & nat$sex == "T" & nat$population == "all" &
              nat$training_year %in% c("1", "2", "3") & nat$value_status == "observed" &
              nat$value > 0, ]
    en <- merge(en, desc[, c("diploma_code", "max_training_years", "duration_text")],
                by = "diploma_code")
    h <- en[!is.na(en$max_training_years) &
            as.integer(en$training_year) > en$max_training_years, ]
    res$P04 <- qc_row("P04", h$source_sheet,
                      paste(h$diploma_code, "year", h$training_year),
                      paste0(h$source_sheet, "!", h$source_cell), h$value, 0, "flag", "statistical_particularity",
                      paste0("normal duration: ", h$duration_text))
  }

  # P05 definitive interruptions exceed 2024 enrolment (same diploma x geography)
  ri <- reg[reg$source_sheet == "Reg interruptions" & reg$value_status == "observed", ]
  ei <- reg[reg$source_sheet == "Reg inscrits totaux" & reg$value_status == "observed", ]
  m <- merge(ri, ei, by = c("diploma_code", "geo_code"), suffixes = c("_i", "_e"))
  m <- m[m$value_i > m$value_e, ]
  res$P05 <- qc_row("P05", m$source_sheet_i, paste(m$diploma_code, m$geo_code, sep = " / "),
                    paste0(m$source_sheet_i, "!", m$source_cell_i, ";", m$source_sheet_e, "!",
                           m$source_cell_e),
                    m$value_i, m$value_e, "flag", "statistical_particularity",
                    "enrolment counts only students who started a session in 2024")
  do.call(rbind, res)
}

run_quality_checks <- function(wb, nat, reg, desc = NULL) {
  res <- rbind(check_structure(wb, nat, reg), check_national(nat),
               check_regional(reg), check_cross(nat, reg),
               check_particularities(nat, reg, desc))
  rownames(res) <- NULL
  res
}

summarise_qc <- function(qc) {
  cat_ <- rule_catalogue()
  st <- c("pass", "fail", "not_evaluable", "flag")
  tab <- as.data.frame.matrix(table(factor(qc$rule_id, levels = cat_$rule_id),
                                    factor(qc$status, levels = st)))
  tab$rule_id <- rownames(tab)
  tab$n_anomaly <- tapply(qc$classification == "anomaly", factor(qc$rule_id, levels = cat_$rule_id),
                          function(x) sum(x, na.rm = TRUE))
  tab$n_minor <- tapply(qc$classification == "minor_discrepancy", factor(qc$rule_id, levels = cat_$rule_id),
                        function(x) sum(x, na.rm = TRUE))
  out <- merge(cat_[, c("rule_id", "category", "description")], tab, by = "rule_id", sort = FALSE)
  out[order(match(out$rule_id, cat_$rule_id)), ]
}
