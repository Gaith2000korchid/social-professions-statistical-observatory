test_that("ratio indicators are not computed from suppressed components", {
  num <- data.frame(diploma_code = c("A", "B", "C"), value = c(5, NA, 3),
                    status = c("observed", "suppressed", "observed"), cell = "S!A1")
  den <- data.frame(diploma_code = c("A", "B", "C"), value = c(10, 10, NA),
                    status = c("observed", "observed", "not_applicable"), cell = "S!B1")
  r <- ratio_rows("x", num, den)
  expect_equal(r$value, c(50, NA, NA))
  expect_true(all(!is.na(r$note[2:3])))
})

test_that("pct_change and period changes", {
  expect_equal(pct_change(100, 90), -10)
  expect_equal(round(pct_change(67087, 57627), 1), -14.1)
})

test_that("indicators and reproduction of DREES figures on processed data", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed()
  ind <- compute_indicators_2024(p$nat, p$reg)
  # Shares of a breakdown sum to 100 where computable.
  r <- ind[ind$indicator == "share_interruption_reason" & ind$group == "ALL", ]
  expect_equal(sum(r$value), 100, tolerance = 1e-9)
  # Interruption rates are extracted, never recomputed.
  expect_true(all(ind$computation[grepl("^interruption_rate", ind$indicator)] == "extracted"))
  # Regional shares of enrolment sum to 100.
  expect_equal(sum(ind$value[ind$indicator == "share_enrolled_by_region"]), 100, tolerance = 1e-9)

  rep <- reproduce_drees(p$nat, p$series)
  expect_equal(nrow(rep), nrow(read_official_figures()))
  expect_gte(sum(rep$computation == "recomputed" & rep$status == "reproduced"), 3)
  expect_true(all(c("name", "definition", "scope", "source_cells", "computed_value", "official_value",
                    "difference", "rounding_tolerance", "status", "limits") %in% names(rep)))
  # Known outcomes.
  expect_equal(rep$status[rep$figure_id == "OF24"], "reproduced")   # 20338 / 22921
  expect_equal(rep$status[rep$figure_id == "OF09"], "not reproduced")
  expect_true(all(rep$status[rep$figure_id %in% c("OF43", "OF44", "OF45")] == "not computable"))
  # The VAE total excludes CAFDES 'n.d' rather than imputing it.
  expect_match(rep$limits[rep$figure_id == "OF25"], "CAFDES \\(not_available\\)")
})

test_that("lower-bound statements are checked as lower bounds only", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed()
  rep <- reproduce_drees(p$nat, p$series)
  x <- rep[rep$figure_id == "OF28", ]
  expect_equal(x$status, "consistent with lower bound")
  expect_true(is.na(x$rounding_tolerance))
  # A value far above the bound stays consistent (no artificial upper bound).
  off <- read_official_figures(); off$official_value[off$figure_id == "OF28"] <- 1000
  expect_equal(reproduce_drees(p$nat, p$series, off)$status[rep$figure_id == "OF28"],
               "consistent with lower bound")
})

test_that("constant-scope totals exclude exactly DPF and MJPM, for every measure", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed()
  sbd <- series_by_diploma(p$series)
  for (m in c("enrolled_total", "enrolled_year1", "graduates", "n_trainings")) {
    t <- total_excluding_dpf_mjpm(sbd, m)
    d <- sbd[sbd$measure == m & sbd$diploma_code %in% c("DPF", "MJPM") & sbd$value_status == "observed", ]
    expect_true(all(d$year >= 2020))
    expect_true(all(t$dpf_mjpm[t$year < 2020] == 0))
    s <- tapply(d$value, d$year, sum)
    expect_equal(unname(t$dpf_mjpm[match(as.integer(names(s)), t$year)]), unname(as.numeric(s)))
  }
  # Programmes 2024 excluding DPF/MJPM = 1 112 - 5 - 32 (2024 workbook).
  t <- total_excluding_dpf_mjpm(sbd, "n_trainings")
  expect_equal(t$value_excl[t$year == 2024], 1112 - 5 - 32)
})
