# Phase 4 - Indicators computed from the harmonised public data.
#
# Inputs are the processed long tables (data/processed/), never the raw files.
# Every indicator keeps its numerator, denominator and source cells. Ratios are
# computed only when all their components are observed: a suppressed ("s.")
# component makes the indicator not computable; nothing is imputed.
# Published values (`value`) are used; the conditional reconstruction R01 is
# not used by any indicator.

load_processed <- function() {
  num <- function(df) {
    for (v in intersect(c("value", "value_reconstructed", "year", "level"), names(df))) {
      df[[v]] <- as.numeric(df[[v]])
    }
    df
  }
  p <- function(f) num(read_csv_utf8(proj_path("data", "processed", f)))
  list(nat = p("ecoles2024_national_long.csv"),
       reg = p("ecoles2024_regional_long.csv"),
       series = p("series_longues_long.csv"))
}

diploma_order <- function() {
  c("DEAES", "DEAF", "DETISF", "DEME", "DEETS", "DEES", "DEEJE", "DECESF", "DEASS",
    "DPF", "MJPM", "DEMF", "CAFERUIS", "CAFDES", "DEIS")
}

#' Select national records (France entiere) with explicit filters.
nat_sel <- function(nat, item, diploma = "ALL", sex = "T", training_year = "ALL",
                    population = "all", geo = "AGG_FRANCE") {
  nat[nat$item %in% item & nat$diploma_code %in% diploma & nat$sex %in% sex &
        nat$training_year %in% training_year & nat$population %in% population &
        nat$geo_code %in% geo, ]
}

#' One value per diploma (same order as `diploma`), with its cell and status.
nat_vec <- function(nat, item, diploma = "ALL", ...) {
  d <- nat_sel(nat, item, diploma, ...)
  if (anyDuplicated(d$diploma_code)) stop("Ambiguous selection for ", item, call. = FALSE)
  d <- d[match(diploma, d$diploma_code), ]
  if (anyNA(d$item)) stop("Missing record for ", item, " / ", paste(diploma[is.na(d$item)], collapse = ","), call. = FALSE)
  data.frame(diploma_code = diploma, value = d$value, status = d$value_status,
             cell = paste0(d$source_sheet, "!", d$source_cell), stringsAsFactors = FALSE)
}

#' Ratio indicator rows. Computed only if numerator and denominator are observed.
ratio_rows <- function(indicator, num, den, scale = 100, unit = "percent",
                       category = NA_character_, dimension = "diploma") {
  ok <- num$status == "observed" & den$status == "observed" & den$value > 0
  data.frame(
    indicator = indicator, dimension = dimension, diploma_code = num$diploma_code,
    category = category,
    value = ifelse(ok, scale * num$value / den$value, NA_real_), unit = unit,
    numerator = num$value, denominator = den$value,
    source_cells = paste(num$cell, den$cell, sep = " / "),
    computation = "recomputed",
    note = ifelse(ok, NA_character_, "not computable: component suppressed or not applicable"),
    stringsAsFactors = FALSE)
}

count_rows <- function(indicator, x, category = NA_character_, dimension = "diploma") {
  data.frame(
    indicator = indicator, dimension = dimension, diploma_code = x$diploma_code,
    category = category, value = x$value, unit = "count",
    numerator = NA_real_, denominator = NA_real_, source_cells = x$cell,
    computation = "extracted",
    note = ifelse(x$status == "observed", NA_character_, paste("published code:", x$status)),
    stringsAsFactors = FALSE)
}

#' Indicators of the 2024 survey (national + regional).
compute_indicators_2024 <- function(nat, reg) {
  dips <- c("ALL", diploma_order())
  out <- list()
  add <- function(x) out[[length(out) + 1]] <<- x

  # Enrolment, sex, year 1.
  enr <- nat_vec(nat, "enrolled", dips)
  enr_f <- nat_vec(nat, "enrolled", dips, sex = "F")
  enr1 <- nat_vec(nat, "enrolled", dips, training_year = "1")
  add(count_rows("enrolled_total", enr))
  add(count_rows("enrolled_year1", enr1))
  add(ratio_rows("share_women_enrolled", enr_f, enr))
  add(ratio_rows("share_year1_in_enrolled", enr1, enr))
  add(ratio_rows("share_of_total_enrolment", enr, enr[rep(1, nrow(enr)), ]))

  # Programmes (formations, not establishments) and legal status.
  prog <- nat_vec(nat, "programmes_total", dips)
  add(count_rows("programmes_total", prog))
  for (st in c("public", "private_nonprofit", "private_other", "undefined")) {
    add(ratio_rows("share_programmes_by_legal_status",
                   nat_vec(nat, paste0("programmes_", st), dips), prog, category = st))
  }

  # Graduates (excluding VAE and reduced schooling) and success rate.
  grad <- nat_vec(nat, "graduates_standard", dips)
  cand <- nat_vec(nat, "candidates_exam_standard", dips)
  add(count_rows("graduates_standard", grad))
  add(count_rows("candidates_exam_standard", cand))
  add(ratio_rows("success_rate", grad, cand))
  add(ratio_rows("share_women_graduates",
                 nat_vec(nat, "graduates_standard", dips, sex = "F"), grad))

  # Interruptions: counts and the PUBLISHED rates (the enrolment proxy used as
  # denominator by DREES - semester enrolments - is not published: rates are
  # extracted, never recomputed with another denominator).
  for (it in c("interruptions_all", "interruptions_definitive")) {
    add(count_rows(it, nat_vec(nat, it, dips)))
  }
  for (it in c("interruption_rate_all", "interruption_rate_definitive")) {
    x <- nat_vec(nat, it, dips)
    r <- count_rows(it, x); r$unit <- "percent"
    r$note <- ifelse(is.na(r$note), "published rate (denominator: DREES enrolment proxy)", r$note)
    add(r)
  }

  # Reasons for definitive interruption: shares of the reason total.
  rt <- nat_vec(nat, "reason_total", dips)
  for (rs in c("personal", "transfer_reorientation", "academic", "exclusion",
               "internship_workstudy", "job_situation_change", "financial", "other", "unknown")) {
    add(ratio_rows("share_interruption_reason", nat_vec(nat, paste0("reason_", rs), dips),
                   rt, category = rs))
  }

  # Funding: shares of fundings (a student may have several fundings).
  ft <- nat_vec(nat, "funding_total", dips)
  for (fs in c("regional_council", "departmental_council", "pole_emploi", "opco",
               "employers", "other_bodies")) {
    add(ratio_rows("share_of_fundings", nat_vec(nat, paste0("funding_", fs), dips), ft,
                   category = fs))
  }
  nf <- ratio_rows("share_enrolled_without_funding", nat_vec(nat, "enrolled_no_funding", dips), enr)
  nf$note <- ifelse(is.na(nf$note), "caution: item non-response on funding (anomaly A4)", nf$note)
  add(nf)

  # VAE and other routes to the diploma.
  vae_dips <- diploma_order()[!diploma_order() %in% c("DPF", "MJPM")]
  vae <- nat_vec(nat, "vae_full_validation", vae_dips)
  add(count_rows("vae_full_validation", vae))
  add(count_rows("graduates_partial_vae", nat_vec(nat, "graduates_partial_vae", dips)))
  add(count_rows("graduates_reduced_schooling", nat_vec(nat, "graduates_reduced_schooling", dips)))

  # Regional distribution (regions and DROM, aggregates excluded).
  geo <- geo_reference()
  regs <- geo$geo_code[!startsWith(geo$geo_code, "AGG_")]
  for (it in c("enrolled", "programmes_total")) {
    r <- reg[reg$item == it & reg$diploma_code == "ALL" & reg$sex == "T" &
               reg$training_year == "ALL", ]
    fr <- r[r$geo_code == "AGG_FRANCE", ]
    r <- r[r$geo_code %in% regs, ]
    x <- data.frame(diploma_code = r$geo_code, value = r$value, status = r$value_status,
                    cell = paste0(r$source_sheet, "!", r$source_cell), stringsAsFactors = FALSE)
    cr <- count_rows(paste0(it, "_by_region"), x, dimension = "region")
    den <- data.frame(diploma_code = x$diploma_code, value = fr$value, status = fr$value_status,
                      cell = paste0(fr$source_sheet, "!", fr$source_cell))
    sr <- ratio_rows(paste0("share_", it, "_by_region"), x, den, dimension = "region")
    add(cr); add(sr)
  }

  res <- do.call(rbind, out)
  names(res)[names(res) == "diploma_code"] <- "group"
  rownames(res) <- NULL
  res
}

#' VAE total over diplomas (no 'TOTAL' row exists for VAE in the workbook).
#' Mixes two administrative sources (DGCS/ASP and DEPP), as the sheets do.
#' Components that are not observed (e.g. CAFDES "n.d") are EXCLUDED from the
#' sum, never imputed, and listed in `excluded`: the result is then the sum of
#' the available diplomas, i.e. a lower bound of the true total.
vae_full_total <- function(nat) {
  d <- diploma_order()[!diploma_order() %in% c("DPF", "MJPM")]
  v <- nat_vec(nat, "vae_full_validation", d)
  ok <- v$status == "observed"
  list(value = sum(v$value[ok]), cells = paste(v$cell[ok], collapse = "+"),
       excluded = paste0(v$diploma_code[!ok], " (", v$status[!ok], ")", collapse = ", "),
       n_excluded = sum(!ok))
}

# --- Long series ----------------------------------------------------------------
pct_change <- function(from, to) 100 * (to / from - 1)

#' Annual totals with constant-scope variant and year-on-year changes.
#' Changes are computed between consecutive AVAILABLE years; `years_between`
#' shows gaps (2001 not surveyed). The change 2019->2020 of the all-diploma
#' total mixes scopes (DPF/MJPM enter in 2020): use the 'excl' variant.
series_annual_totals <- function(series, max_year = 2025) {
  sbd <- series_by_diploma(series)
  out <- lapply(c("enrolled_total", "enrolled_year1", "graduates", "n_trainings"), function(m) {
    t <- total_excluding_dpf_mjpm(sbd, m)
    t <- t[t$year <= max_year & !is.na(t$value), ]
    n <- nrow(t)
    data.frame(measure = m, year = t$year, total = t$value, dpf_mjpm = t$dpf_mjpm,
               total_excl_dpf_mjpm = t$value_excl,
               years_between = c(NA, diff(t$year)),
               change_pct_total = c(NA, pct_change(t$value[-n], t$value[-1])),
               change_pct_excl_dpf_mjpm = c(NA, pct_change(t$value_excl[-n], t$value_excl[-1])),
               scope_change = c(NA, t$year[-1] == 2020),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Change between two years for one diploma (harmonised across level blocks).
series_change <- function(sbd, measure, diploma, from, to) {
  d <- sbd[sbd$measure == measure & sbd$diploma_code == diploma, ]
  a <- d[d$year == from, ]; b <- d[d$year == to, ]
  if (nrow(a) != 1 || nrow(b) != 1 || a$value_status != "observed" || b$value_status != "observed") {
    return(list(value = NA_real_, cells = NA_character_, from = NA_real_, to = NA_real_))
  }
  list(value = pct_change(a$value, b$value), from = a$value, to = b$value,
       cells = paste0(a$source_sheet, "!", a$source_cell, " -> ", b$source_cell))
}

#' Cross-source check: 2024 column of the long series vs the 2024 workbook.
check_series_vs_2024 <- function(series, nat) {
  sbd <- series_by_diploma(series)
  dips <- c("ALL", diploma_order())
  pairs <- list(
    list(m = "enrolled_total", it = "enrolled", ty = "ALL"),
    list(m = "enrolled_year1", it = "enrolled", ty = "1"),
    list(m = "n_trainings", it = "programmes_total", ty = "ALL"),
    list(m = "graduates", it = "graduates_standard", ty = "ALL"),
    list(m = "interruption_rate", it = "interruption_rate_definitive", ty = "ALL"),
    list(m = "interruption_rate_year1", it = "interruption_rate_definitive", ty = "1"))
  out <- lapply(pairs, function(p) {
    s <- sbd[sbd$measure == p$m & sbd$year == 2024 & sbd$diploma_code %in% dips, ]
    n <- nat_sel(nat, p$it, dips, training_year = p$ty)
    m <- merge(s[, c("diploma_code", "value", "value_status", "source_cell")],
               n[, c("diploma_code", "value", "value_status", "source_sheet", "source_cell")],
               by = "diploma_code", suffixes = c("_series", "_2024"))
    if (!nrow(m)) return(NULL)
    data.frame(measure = p$m, item_2024 = p$it, training_year = p$ty, diploma_code = m$diploma_code,
               series_value = m$value_series, value_2024 = m$value_2024,
               series_cell = m$source_cell_series,
               cell_2024 = paste0(m$source_sheet, "!", m$source_cell_2024),
               diff = m$value_series - m$value_2024,
               # Exact agreement expected; a small difference on a rate is a
               # revision between vintages (series of Oct. 2026 vs 2024 workbook).
               status = ifelse(m$value_status_series != "observed" | m$value_status_2024 != "observed",
                               "not_evaluable",
                               ifelse(abs(m$value_series - m$value_2024) < 1e-9, "pass",
                               ifelse(p$m %in% c("interruption_rate", "interruption_rate_year1") &
                                        abs(m$value_series - m$value_2024) < 0.5,
                                      "revised_between_vintages", "fail"))),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
