# Phase 8 - SQLite database of the harmonised public data (pub_*) and, in
# separate tables, of the synthetic population and simulation results (sim_*).
# Schema: sql/schema.sql; indicators: sql/indicators.sql; checks:
# sql/quality_checks.sql. Uses DBI + RSQLite (RSQLite and bit64 load only from
# the Posit Package Manager binaries on the development machine).
#
# The build is idempotent: the schema script drops and recreates every object
# and no build timestamp is stored, so two builds give identical contents
# (db_content_hash()).

#' Statements of an SQL script (comments removed, split on ';' at line end).
sql_statements <- function(file) {
  txt <- readLines(file, encoding = "UTF-8", warn = FALSE)
  txt <- sub("--.*$", "", txt)
  s <- strsplit(paste(txt, collapse = "\n"), ";[ \t]*(\n|$)")[[1]]
  s <- trimws(s)
  s[nchar(s) > 0]
}

#' Named queries of a script: blocks introduced by "-- name: <id>".
sql_named_queries <- function(file) {
  txt <- readLines(file, encoding = "UTF-8", warn = FALSE)
  starts <- grep("^-- name: ", txt)
  if (!length(starts)) stop("No named query in ", file, call. = FALSE)
  ends <- c(starts[-1] - 1, length(txt))
  q <- mapply(function(a, b) {
    body <- sub("--.*$", "", txt[(a + 1):b])
    sub(";\\s*$", "", trimws(paste(body[nchar(trimws(body)) > 0], collapse = "\n")))
  }, starts, ends)
  stats::setNames(q, sub("^-- name: ", "", txt[starts]))
}

db_connect <- function(path) {
  if (!requireNamespace("RSQLite", quietly = TRUE)) stop("RSQLite is not available", call. = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  con
}

#' Coerce a data frame to the columns and types of an existing table, then append.
db_load <- function(con, table, df) {
  info <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", table, ")"))
  miss <- setdiff(info$name[info$notnull == 1 & is.na(info$dflt_value)], names(df))
  if (length(miss)) stop("Table ", table, ": missing column(s) ", paste(miss, collapse = ", "), call. = FALSE)
  df <- df[, intersect(info$name, names(df)), drop = FALSE]
  for (k in names(df)) {
    ty <- toupper(info$type[info$name == k])
    v <- df[[k]]
    if (is.character(v) && info$notnull[info$name == k] == 0) v[!is.na(v) & v == ""] <- NA
    df[[k]] <- if (ty %in% c("REAL", "INTEGER")) {
      if (is.logical(v)) as.numeric(v) else suppressWarnings(as.numeric(v))
    } else as.character(v)
  }
  DBI::dbAppendTable(con, table, df)
  invisible(nrow(df))
}

read_chr <- function(file) {
  d <- utils::read.csv(file, colClasses = "character", na.strings = "", encoding = "UTF-8", check.names = FALSE)
  d
}

table_catalog <- function() {
  data.frame(table_name = c(
    "meta_build", "meta_table_catalog", "meta_source_file",
    "ref_value_status", "ref_diploma", "ref_geography", "ref_series_row", "ref_series_break",
    "pub_national", "pub_regional", "pub_series", "pub_indicator_r", "pub_series_annual_r",
    "pub_drees_reproduction", "pub_qc_results",
    "sim_population", "sim_mc_summary", "sim_imputation_summary", "sim_weights_summary",
    "sim_calibration_diagnostics", "sim_regional_comparison"),
    data_nature = c(rep("metadata", 3), rep("reference", 5), rep("real", 3), rep("real_result", 4),
                    rep("synthetic", 6)),
    description = c(
      "Build settings (no timestamp: the build is idempotent)", "Nature of every table",
      "Raw source files and their SHA-256 (observed vs reference)",
      "Value statuses (observed, suppressed, not applicable, ...)", "Diplomas (15 + ALL)",
      "Regions, DROM and aggregates", "Rows of the long series", "Breaks of the long series",
      "DREES Ecoles 2024, national tables (long format, provenance per cell)",
      "DREES Ecoles 2024, regional tables", "DREES long series 1967-2025",
      "Indicators 2024 computed in R", "Long-series annual totals computed in R",
      "Reproduction of DREES published figures", "Quality-rule results (2024 workbook)",
      "Synthetic population v2 (no real school)", "Monte Carlo of non-response and calibration",
      "Monte Carlo of item imputation", "Weight diagnostics", "Calibration diagnostics",
      "Regional (11 experimental groups) Monte Carlo comparison"),
    stringsAsFactors = FALSE)
}

#' Stack the two Monte Carlo summary files. 'classes' and 'full_response'
#' appear in both: such rows must be identical (all columns except family and
#' note), and are then kept once; any disagreement or within-file duplicate
#' stops the build.
merge_mc_summaries <- function(a, b) {
  k <- c("scenario", "method", "target")
  if (anyDuplicated(a[, k]) || anyDuplicated(b[, k])) stop("Duplicated key within a Monte Carlo summary file", call. = FALSE)
  mc <- rbind_fill(a, b)
  vc <- setdiff(names(mc), c("family", "note"))
  dk <- duplicated(mc[, k]) | duplicated(mc[, k], fromLast = TRUE)
  if (anyDuplicated(unique(mc[dk, vc])[, k]))
    stop("Monte Carlo files disagree on a (scenario, method, target) present in both", call. = FALSE)
  mc[!duplicated(mc[, k]), ]
}

#' Build (or rebuild) the database.
#' @param with_simulation load the sim_* tables (requires the definitive
#'   Monte Carlo outputs; FAST outputs are refused).
build_database <- function(path = proj_path("results", "database", "observatory.sqlite"),
                           with_simulation = TRUE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (s in sql_statements(proj_path("sql", "schema.sql"))) DBI::dbExecute(con, s)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  DBI::dbWithTransaction(con, {
    db_load(con, "meta_table_catalog", table_catalog())
    src <- read_sources()
    db_load(con, "meta_source_file", data.frame(
      source_id = src$source_id, local_path = src$local_path, reference_sha256 = src$reference_sha256,
      observed_sha256 = vapply(src$local_path, function(p) file_sha256(proj_path(p)), character(1)),
      size_bytes = file.size(proj_path(src$local_path))))
    db_load(con, "ref_value_status", data.frame(
      value_status = c("observed", "suppressed", "not_applicable", "not_available", "not_surveyed", "empty"),
      source_code = c(NA, "s.", "-", "n.d", "(empty 2001 cell)", "(empty cell)"),
      has_value = c(1, 0, 0, 0, 0, 0),
      description = c("Published value (an observed zero is 0 with this status)",
                      "Statistical confidentiality: value withheld, never imputed",
                      "Not applicable", "Not available in the source",
                      "No survey that year (2001)", "Diploma not existing or out of scope")))
    dp <- read_chr(proj_path("data", "processed", "ref_diplomas.csv"))
    db_load(con, "ref_diploma", rbind(
      data.frame(diploma_code = "ALL", diploma_label_fr = "Ensemble des formations", rncp_level = NA,
                 level_equivalent = NA, max_training_years = NA, is_aggregate = 1),
      data.frame(diploma_code = dp$diploma_code, diploma_label_fr = dp$diploma_label_fr,
                 rncp_level = dp$rncp_level, level_equivalent = dp$level_equivalent_fr,
                 max_training_years = dp$max_training_years, is_aggregate = 0)))
    db_load(con, "ref_geography", read_chr(proj_path("data", "processed", "ref_geography.csv")))
    se <- read_chr(proj_path("data", "processed", "series_longues_long.csv"))
    rows <- unique(se[, c("diploma_code", "row_type")])
    if (anyDuplicated(rows$diploma_code)) stop("A series code has several row types", call. = FALSE)
    db_load(con, "ref_series_row", data.frame(series_code = rows$diploma_code, row_type = rows$row_type,
      diploma_code = ifelse(rows$diploma_code %in% c("ALL", dp$diploma_code), rows$diploma_code, NA)))
    db_load(con, "ref_series_break", read_chr(proj_path("data", "processed", "series_longues_breaks.csv")))
    db_load(con, "pub_national", read_chr(proj_path("data", "processed", "ecoles2024_national_long.csv")))
    db_load(con, "pub_regional", read_chr(proj_path("data", "processed", "ecoles2024_regional_long.csv")))
    db_load(con, "pub_series", se)
    ind <- read_chr(proj_path("results", "tables", "indicators_2024.csv"))
    names(ind)[names(ind) == "group"] <- "grp"; ind$category[is.na(ind$category)] <- ""
    db_load(con, "pub_indicator_r", ind)
    db_load(con, "pub_series_annual_r", read_chr(proj_path("results", "tables", "series_annual_totals.csv")))
    db_load(con, "pub_drees_reproduction", read_chr(proj_path("results", "tables", "drees_reproduction.csv")))
    db_load(con, "pub_qc_results", read_chr(proj_path("results", "quality", "qc_results.csv")))
    meta <- c(schema = "sql/schema.sql", r_version = as.character(getRversion()),
              rsqlite_version = as.character(utils::packageVersion("RSQLite")),
              sqlite_version = DBI::dbGetQuery(con, "SELECT sqlite_version() AS v")$v)
    if (with_simulation) {
      # The Monte Carlo must have passed scripts/verify_monte_carlo.R, on the
      # same run as the summaries loaded below.
      ic <- read_chr(proj_path("results", "tables", "mc_integrity_checks.csv"))
      if (any(ic$status != "pass")) stop("Monte Carlo integrity checks failed: run scripts/verify_monte_carlo.R", call. = FALSE)
      verified_run <- ic$value[ic$check == "run label"]
      pop <- read_chr(proj_path("data", "synthetic", "synthetic_population_v2.csv"))
      pop$synthetic <- ifelse(toupper(pop$synthetic) == "TRUE", 1, 0)
      db_load(con, "sim_population", pop)
      mc <- merge_mc_summaries(read_chr(proj_path("results", "metrics", "monte_carlo_nonresponse.csv")),
                               read_chr(proj_path("results", "metrics", "monte_carlo_calibration.csv")))
      run <- unique(mc$run)
      if (length(run) != 1 || !startsWith(run, "definitive")) stop("Simulation results are not from one definitive run", call. = FALSE)
      if (!identical(verified_run, run)) stop("mc_integrity_checks.csv does not refer to the run being loaded", call. = FALSE)
      db_load(con, "sim_mc_summary", mc)
      db_load(con, "sim_imputation_summary", read_chr(proj_path("results", "tables", "imputation_comparison.csv")))
      db_load(con, "sim_weights_summary", read_chr(proj_path("results", "tables", "weights_summary.csv")))
      db_load(con, "sim_calibration_diagnostics", read_chr(proj_path("results", "tables", "calibration_diagnostics.csv")))
      db_load(con, "sim_regional_comparison", read_chr(proj_path("results", "tables", "regional_estimation_comparison.csv")))
      meta <- c(meta, mc_run = run, mc_replicates = sub(".*R = ([0-9]+).*", "\\1", run))
    }
    db_load(con, "meta_build", data.frame(key = names(meta), value = unname(meta)))
  })
  invisible(path)
}

#' Run the integrity checks; returns one row per check.
db_quality_checks <- function(con, file = proj_path("sql", "quality_checks.sql")) {
  q <- sql_named_queries(file)
  do.call(rbind, lapply(names(q), function(n) {
    r <- tryCatch(DBI::dbGetQuery(con, q[[n]]), error = function(e) e)
    if (inherits(r, "error")) return(data.frame(check = n, n_violations = NA_integer_, status = "error",
                                                detail = conditionMessage(r), stringsAsFactors = FALSE))
    data.frame(check = n, n_violations = nrow(r), status = ifelse(nrow(r) == 0, "pass", "fail"),
               detail = if (nrow(r)) paste(utils::capture.output(print(utils::head(r, 3))), collapse = " | ") else "",
               stringsAsFactors = FALSE)
  }))
}

db_indicator_queries <- function(con, file = proj_path("sql", "indicators.sql")) {
  q <- sql_named_queries(file)
  lapply(q, function(s) DBI::dbGetQuery(con, s))
}

#' Compare SQL indicators with the R results stored in the database.
compare_sql_r <- function(con, res = db_indicator_queries(con), tol = 1e-9) {
  cmp <- function(name, sql_key, sql_val, r) {
    # A key present on one side only is a mismatch, never "both missing";
    # duplicated keys are a mismatch too. Both values explicitly NULL/NA for
    # a key present on both sides count as agreement (e.g. a suppressed cell).
    m <- merge(data.frame(key = sql_key, sql = sql_val, in_sql = TRUE),
               data.frame(key = r$key, r = r$value, in_r = TRUE), by = "key", all = TRUE)
    both <- !is.na(m$in_sql) & !is.na(m$in_r)
    both_na <- both & is.na(m$sql) & is.na(m$r)
    d <- abs(m$sql - m$r)
    ok <- both & (both_na | (!is.na(d) & d <= tol * pmax(1, abs(m$r))))
    dup <- sum(duplicated(sql_key)) + sum(duplicated(r$key))
    data.frame(comparison = name, n_compared = nrow(m), n_both_missing = sum(both_na),
               n_key_only_sql = sum(is.na(m$in_r)), n_key_only_r = sum(is.na(m$in_sql)), n_duplicated_keys = dup,
               n_mismatch = sum(!ok) + dup, max_abs_diff = if (any(!is.na(d))) max(d, na.rm = TRUE) else NA_real_,
               status = ifelse(all(ok) && dup == 0, "pass", "fail"), stringsAsFactors = FALSE)
  }
  ri <- DBI::dbGetQuery(con, "SELECT indicator, grp, category, value FROM pub_indicator_r")
  rk <- function(ind) { x <- ri[ri$indicator == ind & ri$category == "", ]; data.frame(key = x$grp, value = x$value) }
  e <- res$enrolment_by_diploma; s <- res$success_rate_by_diploma; g <- res$regional_enrolment
  sa <- res$series_annual_totals
  ra <- DBI::dbGetQuery(con, "SELECT * FROM pub_series_annual_r")
  sk <- paste(sa$measure, sa$year); rkk <- paste(ra$measure, ra$year)
  rbind(
    cmp("enrolled_total", e$diploma_code, e$enrolled, rk("enrolled_total")),
    cmp("share_women_enrolled", e$diploma_code, e$share_women_enrolled, rk("share_women_enrolled")),
    cmp("share_year1_in_enrolled", e$diploma_code, e$share_year1_in_enrolled, rk("share_year1_in_enrolled")),
    cmp("success_rate", s$diploma_code, s$success_rate, rk("success_rate")),
    cmp("enrolled_by_region", g$geo_code[g$item == "enrolled"], g$value[g$item == "enrolled"], rk("enrolled_by_region")),
    cmp("share_enrolled_by_region", g$geo_code[g$item == "enrolled"], g$share_of_france[g$item == "enrolled"],
        rk("share_enrolled_by_region")),
    cmp("programmes_total_by_region", g$geo_code[g$item == "programmes_total"], g$value[g$item == "programmes_total"],
        rk("programmes_total_by_region")),
    cmp("series_total", sk, sa$total, data.frame(key = rkk, value = ra$total)),
    cmp("series_total_excl_dpf_mjpm", sk, sa$total_excl_dpf_mjpm, data.frame(key = rkk, value = ra$total_excl_dpf_mjpm)),
    cmp("series_change_pct_total", sk, sa$change_pct_total, data.frame(key = rkk, value = ra$change_pct_total)),
    cmp("series_change_pct_excl", sk, sa$change_pct_excl_dpf_mjpm, data.frame(key = rkk, value = ra$change_pct_excl_dpf_mjpm)))
}

#' Deterministic hash of the whole database content (tables ordered by
#' name, rows ordered by all columns): used to test idempotence.
db_content_hash <- function(con) {
  tabs <- sort(DBI::dbListTables(con))
  h <- vapply(tabs, function(t) {
    d <- DBI::dbGetQuery(con, paste0("SELECT * FROM ", t))
    if (nrow(d)) d <- d[do.call(order, unname(as.list(d))), , drop = FALSE]
    rownames(d) <- NULL
    digest::digest(d, algo = "sha256")
  }, character(1))
  digest::digest(h, algo = "sha256")
}
