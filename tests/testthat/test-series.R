test_that("footnote calls are split from labels", {
  x <- split_note_call(c("Niveau 6 (5 et 8 )", "Ensemble (8)", "CAFDES", "DSTS, DEIS (6)"))
  expect_equal(x$label, c("Niveau 6", "Ensemble", "CAFDES", "DSTS, DEIS"))
  expect_equal(x$calls, c("5;8", "8", NA, "6"))
})

test_that("a Chrono sheet is parsed into a complete long grid", {
  sl <- parse_series(fake_series_cells())
  expect_equal(nrow(sl), 4 * 3)                         # 4 rows x 3 years, empty cells kept
  expect_equal(sort(unique(sl$year)), 2000:2002)
  expect_equal(unique(sl$row_type), c("level", "diploma", "total"))
  expect_equal(sl$diploma_code[sl$row_type == "diploma"][1], "DEAES")
  expect_equal(sl$value_status[sl$year == 2001], rep("not_surveyed", 4))
  expect_equal(sl$value_status[sl$diploma_code == "LEVEL_6"], c("not_applicable", "not_surveyed", "suppressed"))
  expect_true(all(is.na(sl$value[sl$value_status != "observed"])))   # nothing imputed
  expect_true(grepl("B_NO_SURVEY_2001", sl$break_flags[sl$year == 2001][1]))
})

test_that("an unknown row label stops the parser instead of guessing", {
  cells <- fake_series_cells()
  cells$value[cells$address == "A8"] <- "Diplome inconnu"
  expect_error(parse_series(cells), "Unmapped")
})

test_that("real long series: structure, additivity and agreement with the 2024 workbook", {
  skip_if_no_data(series_available(), "long series not downloaded")
  sl <- get_series()
  expect_setequal(unique(sl$measure), series_sheet_spec()$measure)
  expect_false(any(sl$value_status == "unknown_code"))
  # 2001 is never surveyed in count series; one published level total holds a
  # 0 for 2001 (documented source anomaly, kept as published and flagged).
  y01 <- sl[sl$year == 2001 & sl$unit == "count" & sl$value_status != "not_surveyed", ]
  expect_equal(paste(y01$source_sheet, y01$source_cell, y01$value), "Chrono formations U7 0")
  expect_true(all(grepl("B_NO_SURVEY_2001", sl$break_flags[sl$year == 2001])))
  # One value per (measure, diploma, year) after merging level-5/6 blocks.
  sbd <- series_by_diploma(sl)
  expect_equal(anyDuplicated(paste(sbd$measure, sbd$diploma_code, sbd$year)), 0L)
  # Known totals.
  tot <- sbd[sbd$measure == "enrolled_total" & sbd$diploma_code == "ALL", ]
  expect_equal(tot$value[tot$year == 2024], 57190)
  expect_equal(tot$value[tot$year == 2010], 67087)
  # Additivity: Ensemble = sum of levels everywhere; one documented exception
  # at level 3 (graduates 2023: DEAMP/DEAVS detail missing).
  add <- check_series_additivity(sl)
  expect_true(all(add$status[add$check == "Ensemble = sum of levels"] == "pass"))
  fails <- add[add$status == "fail", ]
  expect_equal(nrow(fails), 1L)
  expect_equal(c(fails$measure, fails$level, fails$year), c("graduates", "3", "2023"))
  # Bounds: documented anomalies only.
  b <- check_series_bounds(sl)
  expect_setequal(paste(b$diploma_code[b$status == "fail"], b$year[b$status == "fail"]),
                  c("DECESF 1986", "DEEJE 1991", "DECESF 2012"))
  # DPF/MJPM only from 2020.
  dm <- sbd[sbd$diploma_code %in% c("DPF", "MJPM") & sbd$measure == "enrolled_total" & sbd$value_status == "observed", ]
  expect_true(min(dm$year) >= 2020)
})

test_that("2024 column of the long series matches the 2024 workbook", {
  skip_if_no_data(series_available() && raw_available(), "raw files not downloaded")
  x <- check_series_vs_2024(get_series(), get_parsed()$nat)
  expect_true(all(x$status[x$measure %in% c("enrolled_total", "enrolled_year1", "graduates", "n_trainings")] == "pass"))
  expect_false(any(x$status == "fail"))
})
