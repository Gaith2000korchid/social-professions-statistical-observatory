# Formal reproduction of figures published by DREES (config/official_figures.csv)
# from the public files. Each figure is either:
#   - "extracted": a published cell read as is (checks parsing and scope), or
#   - "recomputed": rebuilt from its components (numerator/denominator, or two
#     years of a series).
# A figure is "reproduced" when |computed - official| <= half the published
# precision (e.g. 0.05 for a percentage published with one decimal, 50 for a
# count rounded to the hundred). Interruption rates are only extracted: their
# denominator (semester enrolment proxy) is not published, and no other
# denominator is substituted. Official lower bounds ("plus de ...") are checked
# as lower bounds only (status "consistent with lower bound").

read_official_figures <- function() {
  utils::read.csv(proj_path("config", "official_figures.csv"), stringsAsFactors = FALSE,
                  fileEncoding = "UTF-8")
}

reproduction_specs <- function(nat, series) {
  sbd <- series_by_diploma(series)
  v1 <- function(item, diploma = "ALL", ...) {
    x <- nat_vec(nat, item, diploma, ...); list(value = x$value, cells = x$cell, status = x$status)
  }
  ratio <- function(a, b) list(value = 100 * a$value / b$value, cells = paste(a$cells, "/", b$cells))
  chg <- function(m, d, from = 2023, to = 2024) series_change(sbd, m, d, from, to)
  sc <- "France entiere (metropole + DROM), enquete Ecoles 2024"
  ss <- "France entiere, series longues 1967-2025 (millesime octobre 2026)"
  L <- list()
  s <- function(id, name, definition, scope, type, res, limits = "") {
    L[[length(L) + 1]] <<- data.frame(figure_id = id, name = name, definition = definition,
      scope = scope, computation = type, source_cells = res$cells, computed_value = res$value,
      limits = limits, stringsAsFactors = FALSE)
  }
  enr <- v1("enrolled"); enr_f <- v1("enrolled", sex = "F"); enr1 <- v1("enrolled", training_year = "1")
  s("OF01", "Enrolled students 2024", "Enrolled students, all years of training", sc, "extracted", enr)
  s("OF02", "Share of women among enrolled", "Women enrolled / all enrolled x 100", sc, "recomputed", ratio(enr_f, enr))
  s("OF03", "Number of programmes (formations)", "Programmes; an establishment counts once per programme it delivers (not establishments)", sc, "extracted", v1("programmes_total"))
  s("OF04", "Enrolled DEES", "Enrolled students, educateur specialise", sc, "extracted", v1("enrolled", "DEES"))
  s("OF05", "Enrolled DEAES", "Enrolled students, accompagnant educatif et social", sc, "extracted", v1("enrolled", "DEAES"))
  s("OF06", "Enrolled DEASS", "Enrolled students, assistant de service social", sc, "extracted", v1("enrolled", "DEASS"),
    "Official wording 'pres de 6 600' (approximately)")
  s("OF07", "Change in enrolment 2023-2024", "(E2024 / E2023 - 1) x 100, all diplomas", ss, "recomputed", chg("enrolled_total", "ALL"))
  s("OF08", "Change in enrolment 2010-2019", "(E2019 / E2010 - 1) x 100; DPF/MJPM outside scope before 2020", ss, "recomputed",
    chg("enrolled_total", "ALL", 2010, 2019), "Constant scope by construction (DPF/MJPM enter in 2020)")
  s("OF09", "Change in enrolment 2020-2023", "(E2023 / E2020 - 1) x 100, DPF/MJPM included", ss, "recomputed",
    chg("enrolled_total", "ALL", 2020, 2023),
    "Current series vintage; the published figure may rest on an earlier vintage or another definition (not documented)")
  for (x in list(c("OF10", "DECESF"), c("OF11", "DEAES"), c("OF12", "DEAF"), c("OF13", "CAFDES"))) {
    s(x[1], paste("Change in enrolment 2023-2024,", x[2]), "(E2024 / E2023 - 1) x 100", ss, "recomputed",
      chg("enrolled_total", x[2]), if (x[2] == "DECESF") "Rows merged across level-5/6 blocks (reclassification 2021)" else "")
  }
  s("OF14", "Share of year-1 students", "Year-1 enrolled / all enrolled x 100", sc, "recomputed", ratio(enr1, enr))
  s("OF15", "Change in year-1 enrolment 2023-2024", "(E1_2024 / E1_2023 - 1) x 100", ss, "recomputed", chg("enrolled_year1", "ALL"))
  for (x in list(c("OF16", "CAFDES"), c("OF17", "DEAF"), c("OF18", "DEEJE"))) {
    s(x[1], paste("Change in year-1 enrolment 2023-2024,", x[2]), "(E1_2024 / E1_2023 - 1) x 100", ss, "recomputed",
      chg("enrolled_year1", x[2]))
  }
  s("OF19", "Graduates 2024 (excl. VAE and reduced schooling)", "Graduates through the standard route", sc, "extracted", v1("graduates_standard"))
  s("OF20", "Change in graduates 2023-2024", "(G2024 / G2023 - 1) x 100", ss, "recomputed", chg("graduates", "ALL"))
  for (x in list(c("OF21", "DEAES"), c("OF22", "DEAF"), c("OF23", "DEES"))) {
    s(x[1], paste("Change in graduates 2023-2024,", x[2]), "(G2024 / G2023 - 1) x 100", ss, "recomputed", chg("graduates", x[2]))
  }
  s("OF24", "Success rate", "Graduates / candidates sitting the exams (standard route) x 100", sc, "recomputed",
    ratio(v1("graduates_standard"), v1("candidates_exam_standard")))
  vae <- vae_full_total(nat)
  s("OF25", "Full VAE validations", "Sum over the diplomas with a VAE table of 'validation totale' (available values only)", sc, "recomputed", vae,
    paste0("Excluded, not imputed: ", vae$excluded, ". Sum of available diplomas = lower bound. ",
           "Mixes DGCS/ASP and DEPP administrative sources, as the workbook does; no TOTAL row exists"))
  s("OF26", "Graduates after partial VAE", "Graduates after partial VAE", sc, "extracted", v1("graduates_partial_vae"))
  s("OF27", "Graduates with reduced schooling", "Graduates with reduced schooling outside VAE", sc, "extracted", v1("graduates_reduced_schooling"))
  tot <- list(value = v1("graduates_standard")$value + vae$value +
                v1("graduates_partial_vae")$value + v1("graduates_reduced_schooling")$value,
              cells = "TOTAL!F64 + VAE total + TOTAL!F66 + TOTAL!F68")
  s("OF28", "All diplomas awarded", "Standard + full VAE + partial VAE + reduced schooling", sc, "recomputed", tot,
    paste0("Published as a lower bound ('plus de 29 000'); full VAE excludes ", vae$excluded))
  s("OF29", "Interruptions (all)", "Students who interrupted (provisionally or definitively)", sc, "extracted", v1("interruptions_all"))
  s("OF30", "Definitive interruptions", "Students who definitively interrupted", sc, "extracted", v1("interruptions_definitive"))
  s("OF31", "Interruption rate (all)", "Published rate; denominator = DREES semester enrolment proxy", sc, "extracted",
    v1("interruption_rate_all"), "Not recomputed: the denominator (semester enrolments) is not published")
  s("OF32", "Definitive interruption rate", "Published rate; denominator = DREES semester enrolment proxy", sc, "extracted",
    v1("interruption_rate_definitive"), "Not recomputed: the denominator (semester enrolments) is not published")
  # 2024 rate taken from the 2024 workbook (vintage of the press release); the
  # long series (Oct. 2026 vintage) carries a slightly revised 2024 rate.
  ir23 <- sbd[sbd$measure == "interruption_rate" & sbd$diploma_code == "ALL" & sbd$year == 2023, ]
  ir24 <- v1("interruption_rate_definitive")
  s("OF33", "Change in definitive interruption rate 2023-2024",
    "Rate 2024 (Ecoles 2024 workbook) - rate 2023 (long series), in points", paste(sc, "/", ss), "recomputed",
    list(value = ir24$value - ir23$value,
         cells = paste0(ir24$cells, " - ", ir23$source_sheet, "!", ir23$source_cell)),
    "Two vintages: with the revised 2024 rate of the long series the change is 0.35 point")
  rt <- v1("reason_total")
  rs <- c(OF34 = "personal", OF35 = "transfer_reorientation", OF36 = "academic", OF37 = "exclusion",
          OF38 = "internship_workstudy", OF39 = "job_situation_change", OF40 = "financial",
          OF41 = "other", OF42 = "unknown")
  for (id in names(rs)) {
    s(id, paste("Share of reason:", rs[[id]]), "Definitive interruptions with this main reason / all definitive interruptions x 100",
      sc, "recomputed", ratio(v1(paste0("reason_", rs[[id]])), rt))
  }
  na <- list(value = NA_real_, cells = NA_character_)
  no23 <- "2023 VAE and reduced-schooling counts are not in the downloaded files (2024 workbook and long series of graduates excl. VAE)"
  s("OF43", "Change in all diplomas awarded 2023-2024", "(D2024 / D2023 - 1) x 100, all routes", sc, "recomputed", na, no23)
  s("OF44", "Change in partial VAE + reduced schooling 2023-2024", "(P2024 / P2023 - 1) x 100", sc, "recomputed", na, no23)
  s("OF45", "Change in full VAE 2023-2024", "(V2024 / V2023 - 1) x 100", sc, "recomputed", na, no23)
  do.call(rbind, L)
}

#' Reproduction table: official vs computed, difference, tolerance, status.
reproduce_drees <- function(nat, series, official = read_official_figures()) {
  sp <- reproduction_specs(nat, series)
  m <- merge(sp, official[, c("figure_id", "official_value", "unit", "published_precision",
                              "quote", "url")], by = "figure_id", all.y = TRUE)
  m$difference <- m$computed_value - m$official_value
  m$rounding_tolerance <- m$published_precision / 2
  # A statement such as "plus de 29 000" is a LOWER BOUND, not a rounded value:
  # it is consistent with any computed value strictly above the bound, and no
  # upper bound is imposed. Rounded values use a rounding interval instead.
  lower <- m$unit == "count_lower_bound"
  m$comparison <- ifelse(lower, "lower bound (computed > official)",
                         "rounding interval (|computed - official| <= precision / 2)")
  m$status <- ifelse(is.na(m$computed_value), "not computable",
              ifelse(lower, ifelse(m$computed_value > m$official_value,
                                   "consistent with lower bound", "not reproduced"),
              ifelse(abs(m$difference) <= m$rounding_tolerance + 1e-9, "reproduced", "not reproduced")))
  m$rounding_tolerance[lower] <- NA
  cols <- c("figure_id", "name", "definition", "scope", "computation", "source_cells",
            "computed_value", "official_value", "unit", "comparison", "difference",
            "rounding_tolerance", "status", "limits", "quote", "url")
  m[order(m$figure_id), cols]
}
