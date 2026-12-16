# Input/output helpers shared by the pipeline scripts.

source_path <- function(source_id) {
  s <- read_sources()
  proj_path(s$local_path[s$source_id == source_id])
}

raw_workbook_path <- function() source_path("ecoles_2024")

# Read a raw source workbook after checking it against its reference SHA-256
# (config/sources.csv). Never writes to the raw file.
read_raw_workbook <- function(source_id = "ecoles_2024") {
  s <- read_sources()
  s <- s[s$source_id == source_id, ]
  if (nrow(s) != 1) stop("Unknown source_id: ", source_id, call. = FALSE)
  path <- proj_path(s$local_path)
  if (!file.exists(path)) {
    stop("Raw file missing; run scripts/01_download_raw.R first.", call. = FALSE)
  }
  if (!identical(file_sha256(path), s$reference_sha256)) {
    stop("Raw file does not match its reference SHA-256: ", s$local_path, call. = FALSE)
  }
  wb <- xlsx_read_workbook(path)
  attr(wb, "source") <- s
  wb
}

write_csv_utf8 <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  message("Wrote ", sub(paste0("^", find_project_root(), "/?"), "", path),
          " (", nrow(x), " rows)")
  invisible(path)
}

read_csv_utf8 <- function(path) {
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "",
                  fileEncoding = "UTF-8", colClasses = "character")
}

col_int_to_letters <- function(i) {
  vapply(i, function(n) {
    s <- ""
    while (n > 0) {
      r <- (n - 1) %% 26
      s <- paste0(LETTERS[r + 1], s)
      n <- (n - 1) %/% 26
    }
    s
  }, character(1))
}

load_project_functions <- function() {
  for (f in c("paths", "download", "xlsx_reader", "reference", "parse_national",
              "parse_regional", "parse_series", "quality_checks", "corrections",
              "compute_indicators", "reproduce_drees", "generate_population",
              "stratified_sampling", "survey_weights", "nonresponse", "replication",
              "nonresponse_adjustment", "imputation", "calibration", "nonresponse_simulation",
              "visualization", "inventory", "database",
              "dictionary", "io")) {
    sys.source(proj_path("R", paste0(f, ".R")), envir = globalenv())
  }
}
