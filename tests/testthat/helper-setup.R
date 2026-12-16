# Loaded automatically by testthat before the tests.
source(file.path("..", "..", "R", "paths.R"))
source(proj_path("R", "io.R"))
load_project_functions()

raw_available <- function() file.exists(raw_workbook_path())

# Parse the raw workbook once per test run.
.cache <- new.env()
get_parsed <- function() {
  if (is.null(.cache$wb)) {
    .cache$wb <- read_raw_workbook()
    .cache$nat <- parse_national(.cache$wb$cells)
    .cache$reg <- parse_regional(.cache$wb$cells)
    .cache$desc <- parse_diploma_descriptions(.cache$wb$cells)
  }
  .cache
}

series_available <- function() file.exists(source_path("series_longues_1967_2025"))
get_series <- function() {
  if (is.null(.cache$series)) {
    .cache$series <- parse_series(read_raw_workbook("series_longues_1967_2025")$cells)
  }
  .cache$series
}
processed_available <- function() {
  all(file.exists(proj_path("data", "processed", c("ecoles2024_national_long.csv",
                                                   "ecoles2024_regional_long.csv",
                                                   "series_longues_long.csv"))))
}

# Small synthetic cell grid in the layout of the long-series sheets.
fake_series_cells <- function() {
  cell <- function(r, c, v) data.frame(sheet = "Chrono Inscrits totaux", address = paste0(LETTERS[c], r),
                                       row = r, col = c, type = "n", value = v, formula = NA,
                                       stringsAsFactors = FALSE)
  rbind(cell(1, 1, "Effectifs totaux"), cell(6, 2, "2000"), cell(6, 3, "2001"), cell(6, 4, "2002"),
        cell(7, 1, "Niveau 3"), cell(7, 2, "10"), cell(7, 4, "12"),
        cell(8, 1, "Accompagnant \u00e9ducatif et social (3)"), cell(8, 2, "10"), cell(8, 4, "12"),
        cell(9, 1, "Niveau 6 (5 et 8 )"), cell(9, 2, "-"), cell(9, 4, "s."),
        cell(10, 1, "Ensemble (8)"), cell(10, 2, "10"), cell(10, 4, "12"),
        cell(12, 1, "(3) note"))
}

# Small fully synthetic population (independent of the DREES files) for the
# non-response / imputation / calibration tests.
toy_population <- function(N = 400, seed = 11) {
  with_seed(seed, {
    reg <- sample(c("11", "84", "93", "01"), N, replace = TRUE, prob = c(0.4, 0.3, 0.2, 0.1))
    dip <- sample(c("DEES", "DEAES", "DEME", "DEEJE"), N, replace = TRUE)
    prev <- as.integer(round(stats::rlnorm(N, log(40), 0.7)))
    enr <- as.integer(pmax(0, round(prev * exp(stats::rnorm(N, 0.02, 0.15)))))
    cand <- stats::rbinom(N, enr, 0.35)
    data.frame(unit_id = sprintf("SYN-U%04d", seq_len(N)), establishment_id = sprintf("SYN-E%04d", ceiling(seq_len(N) / 2)),
               region = reg, diploma_code = dip,
               legal_status = ifelse(stats::runif(N) < 0.8, "private_nonprofit", "public"),
               size_class = as.character(cut(prev, c(-Inf, 20, 60, 150, Inf),
                                             labels = c("S1_le20", "S2_21_60", "S3_61_150", "S4_gt150"))),
               enrolled_prev = prev,
               enrolled_prev_mid = as.integer(round(prev * exp(stats::rnorm(N, 0, 0.4)))),
               enrolled_prev_low = as.integer(round(prev * exp(stats::rnorm(N, 0, 1)))),
               enrolled = enr, enrolled_year1 = stats::rbinom(N, enr, 0.5), women = stats::rbinom(N, enr, 0.8),
               interruptions_definitive = stats::rbinom(N, enr, 0.05), candidates = cand,
               graduates = stats::rbinom(N, cand, 0.75), stringsAsFactors = FALSE) -> p
    p$is_private <- as.integer(p$legal_status != "public")
    p$synthetic <- TRUE
    p
  })
}

# Data-dependent tests skip when the data are absent, except when
# SPSO_REQUIRE_DATA=1 (set in CI): there a missing input is a failure, so an
# integration test can never be skipped silently.
skip_if_no_data <- function(condition, message) {
  if (isTRUE(condition)) return(invisible(TRUE))
  if (Sys.getenv("SPSO_REQUIRE_DATA") == "1") stop("required data missing: ", message, call. = FALSE)
  testthat::skip(message)
}
