db_inputs_available <- function() {
  processed_available() &&
    all(file.exists(proj_path("results", "tables", c("indicators_2024.csv", "series_annual_totals.csv",
                                                      "drees_reproduction.csv"))))
}

test_that("SQL scripts are split into statements and named queries", {
  st <- sql_statements(proj_path("sql", "schema.sql"))
  expect_true(any(grepl("^CREATE TABLE pub_national", st)))
  expect_false(any(grepl("--", st, fixed = TRUE)))
  q <- sql_named_queries(proj_path("sql", "quality_checks.sql"))
  expect_true(all(c("foreign_keys", "real_synthetic_separation", "monte_carlo_complete") %in% names(q)))
  expect_true(all(nzchar(q)))
})

test_that("the database builds, passes its checks, matches R and is idempotent", {
  skip_if_not_installed("RSQLite")
  skip_if_no_data(db_inputs_available(), "processed data / R results not built")
  sim <- file.exists(proj_path("results", "metrics", "monte_carlo_calibration.csv")) &&
    Sys.getenv("SPSO_DB_NO_SIM") != "1"
  f <- tempfile(fileext = ".sqlite"); on.exit(unlink(f), add = TRUE)
  build_database(f, with_simulation = sim)
  con <- db_connect(f); on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  qc <- db_quality_checks(con)
  expect_true(all(qc$status == "pass"), info = paste(qc$check[qc$status != "pass"], collapse = ", "))
  cmp <- compare_sql_r(con)
  expect_true(all(cmp$status == "pass"), info = paste(cmp$comparison[cmp$status != "pass"], collapse = ", "))
  expect_gt(sum(cmp$n_compared), 600)
  h1 <- db_content_hash(con)
  DBI::dbDisconnect(con)
  build_database(f, with_simulation = sim)
  con <- db_connect(f)
  expect_identical(db_content_hash(con), h1)
  # Missing values keep their status: suppressed cells are never stored as 0.
  st <- DBI::dbGetQuery(con, "SELECT value_status, COUNT(*) AS n, SUM(value IS NULL) AS n_null
                              FROM pub_national GROUP BY value_status")
  expect_equal(st$n[st$value_status != "observed"], st$n_null[st$value_status != "observed"])
  expect_gt(st$n[st$value_status == "suppressed"], 0)
})

test_that("constraints and checks reject invalid content", {
  skip_if_not_installed("RSQLite")
  skip_if_no_data(db_inputs_available(), "processed data / R results not built")
  f <- tempfile(fileext = ".sqlite"); on.exit(unlink(f), add = TRUE)
  build_database(f, with_simulation = FALSE)
  con <- db_connect(f); on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  ins <- function(sql) expect_error(DBI::dbExecute(con, sql))
  # a suppressed value carrying a number, a negative count, an unknown diploma
  ins("INSERT INTO pub_national (source_sheet, source_cell, diploma_code, block, item, sex, population,
       training_year, geo_code, measure_type, value, value_status)
       VALUES ('X', 'A1', 'DEES', 'b', 'i', 'T', 'all', 'ALL', 'AGG_FRANCE', 'count', 5, 'suppressed')")
  ins("INSERT INTO pub_national (source_sheet, source_cell, diploma_code, block, item, sex, population,
       training_year, geo_code, measure_type, value, value_status)
       VALUES ('X', 'A2', 'DEES', 'b', 'i', 'T', 'all', 'ALL', 'AGG_FRANCE', 'count', -1, 'observed')")
  ins("INSERT INTO pub_national (source_sheet, source_cell, diploma_code, block, item, sex, population,
       training_year, geo_code, measure_type, value, value_status)
       VALUES ('X', 'A3', 'NOPE', 'b', 'i', 'T', 'all', 'ALL', 'AGG_FRANCE', 'count', 1, 'observed')")
  # a non-synthetic unit in the synthetic population
  ins("INSERT INTO sim_population VALUES ('U1', 'SYN-E1', '11', 'DEES', 'public', 'S1', 5, 5, 5, 5, 5,
       1, 1, 0, 1, 1, 0, 0, 1)")
  # an uncatalogued table, and a synthetic table declared as real, are reported
  DBI::dbExecute(con, "CREATE TABLE pub_mix (x INTEGER)")
  DBI::dbExecute(con, "UPDATE meta_table_catalog SET data_nature = 'real' WHERE table_name = 'sim_population'")
  qc <- db_quality_checks(con)
  expect_equal(qc$status[qc$check == "real_synthetic_separation"], "fail")
  expect_equal(qc$n_violations[qc$check == "real_synthetic_separation"], 2)
  # an altered R result is caught by the SQL/R comparison
  DBI::dbExecute(con, "UPDATE pub_indicator_r SET value = value + 1
                       WHERE indicator = 'enrolled_total' AND grp = 'DEES'")
  cmp <- compare_sql_r(con)
  expect_equal(cmp$n_mismatch[cmp$comparison == "enrolled_total"], 1)
})

test_that("SQL/R comparison: a key missing on one side is a mismatch, not 'both missing'", {
  skip_if_not_installed("RSQLite")
  skip_if_no_data(db_inputs_available(), "processed data / R results not built")
  f <- tempfile(fileext = ".sqlite"); on.exit(unlink(f), add = TRUE)
  build_database(f, with_simulation = FALSE)
  con <- db_connect(f); on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  # DPF has no published share of women (NULL in SQL, NA in R): agreement.
  cmp0 <- compare_sql_r(con)
  expect_equal(cmp0$n_both_missing[cmp0$comparison == "share_women_enrolled"], 1)
  expect_equal(cmp0$status[cmp0$comparison == "share_women_enrolled"], "pass")
  # Remove that R row: the SQL value is NULL and the R key is absent. Before
  # the audit fix this was counted as "both missing" and passed.
  DBI::dbExecute(con, "DELETE FROM pub_indicator_r WHERE indicator = 'share_women_enrolled' AND grp = 'DPF'")
  cmp <- compare_sql_r(con)
  r <- cmp[cmp$comparison == "share_women_enrolled", ]
  expect_equal(r$n_key_only_sql, 1); expect_equal(r$n_both_missing, 0); expect_equal(r$status, "fail")
  # An R value set to NULL while SQL has a value is a mismatch.
  DBI::dbExecute(con, "UPDATE pub_indicator_r SET value = NULL WHERE indicator = 'success_rate' AND grp = 'DEES'")
  cmp <- compare_sql_r(con)
  expect_equal(cmp$n_mismatch[cmp$comparison == "success_rate"], 1)
})

test_that("Monte Carlo summaries are merged only if shared rows are identical", {
  a <- data.frame(scenario = c("S", "S"), method = c("classes", "naive"), target = "t", bias = c("1", "2"),
                  family = "nonresponse", run = "definitive")
  b <- data.frame(scenario = c("S", "S"), method = c("classes", "linear"), target = "t", bias = c("1", "3"),
                  family = "calibration", run = "definitive", note = NA)
  m <- merge_mc_summaries(a, b)
  expect_equal(nrow(m), 3); expect_equal(sort(m$method), c("classes", "linear", "naive"))
  b$bias[1] <- "1.0001"
  expect_error(merge_mc_summaries(a, b), "disagree")
  expect_error(merge_mc_summaries(rbind(a, a[1, ]), b), "Duplicated key")
})
