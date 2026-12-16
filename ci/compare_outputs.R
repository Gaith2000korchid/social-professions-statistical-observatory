# Compare regenerated output files with a snapshot of the committed ones.
#
# Usage: Rscript ci/compare_outputs.R <snapshot_dir> <file> [<file> ...]
#   <file> is a path relative to the project root; the committed copy is
#   <snapshot_dir>/<file>. Exit status 1 if any file differs.
#
# Rules (replace `git diff`, which is too strict across operating systems):
#   * CSV: same column names, same number of rows, same row order; a column
#     whose non-missing values all parse as numbers in both files is compared
#     with a relative tolerance (default 1e-8, SPSO_CI_TOL), other columns
#     must be identical strings; a missing value matches only a missing value.
#   * JSON: parsed, then compared with all.equal() and the same tolerance.
#   * Line endings and the trailing newline are ignored (CSV are parsed).

compare_csv_frames <- function(a, b, tol = 1e-8) {
  if (!identical(names(a), names(b)))
    return(sprintf("columns differ: [%s] vs [%s]", paste(names(a), collapse = ","),
                   paste(names(b), collapse = ",")))
  if (nrow(a) != nrow(b)) return(sprintf("row count differs: %d vs %d", nrow(a), nrow(b)))
  problems <- character(0)
  for (col in names(a)) {
    x <- a[[col]]; y <- b[[col]]
    x[!is.na(x) & x == ""] <- NA; y[!is.na(y) & y == ""] <- NA
    na_diff <- is.na(x) != is.na(y)
    if (any(na_diff)) {
      problems <- c(problems, sprintf("%s: missing in one file only at row %d", col, which(na_diff)[1]))
      next
    }
    both <- !is.na(x)
    nx <- suppressWarnings(as.numeric(x[both])); ny <- suppressWarnings(as.numeric(y[both]))
    if (any(both) && !anyNA(nx) && !anyNA(ny)) {
      bad <- abs(nx - ny) > tol * pmax(1, abs(nx), abs(ny))
      if (any(bad)) {
        i <- which(bad)[1]
        problems <- c(problems, sprintf("%s: %d numeric differences, first at row %d (%s vs %s)",
                                        col, sum(bad), which(both)[i], x[both][i], y[both][i]))
      }
    } else if (any(x[both] != y[both])) {
      i <- which(x[both] != y[both])[1]
      problems <- c(problems, sprintf("%s: %d text differences, first at row %d (%s vs %s)",
                                      col, sum(x[both] != y[both]), which(both)[i], x[both][i], y[both][i]))
    }
  }
  if (length(problems)) paste(problems, collapse = "; ") else NA_character_
}

compare_output_file <- function(committed, rebuilt, tol = 1e-8) {
  if (!file.exists(committed)) return("no committed copy")
  if (!file.exists(rebuilt)) return("not regenerated")
  if (grepl("\\.json$", rebuilt)) {
    r <- all.equal(jsonlite::fromJSON(committed), jsonlite::fromJSON(rebuilt), tolerance = tol)
    return(if (isTRUE(r)) NA_character_ else paste(r, collapse = "; "))
  }
  rd <- function(f) utils::read.csv(f, colClasses = "character", na.strings = c("", "NA"),
                                    check.names = FALSE, encoding = "UTF-8")
  compare_csv_frames(rd(committed), rd(rebuilt), tol)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 2) {
  tol <- as.numeric(Sys.getenv("SPSO_CI_TOL", "1e-8"))
  snap <- args[1]; files <- args[-1]
  res <- vapply(files, function(f) compare_output_file(file.path(snap, f), f, tol), character(1))
  for (f in files) cat(sprintf("%-60s %s\n", f, if (is.na(res[[f]])) "identical (within tolerance)" else paste("DIFFERS:", res[[f]])))
  if (any(!is.na(res))) {
    cat(sprintf("\n%d of %d files differ from the committed version.\n", sum(!is.na(res)), length(res)))
    quit(status = 1)
  }
  cat(sprintf("\nAll %d files match the committed version (relative tolerance %g).\n", length(res), tol))
}
