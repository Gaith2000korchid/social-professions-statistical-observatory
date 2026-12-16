# Helpers shared by the Quarto reports. The reports only read files produced
# by the pipeline (results/, data/processed/, data/synthetic/); they compute
# no new statistic beyond formatting and simple selections.

spso_root <- local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, ".spso-root"))) {
    up <- dirname(d)
    if (identical(up, d)) stop("Project root (.spso-root) not found", call. = FALSE)
    d <- up
  }
  d
})

rd <- function(...) utils::read.csv(file.path(spso_root, ...), stringsAsFactors = FALSE,
                                    encoding = "UTF-8", check.names = FALSE)

# French number formatting (thin space as thousands separator, comma decimal).
fmt <- function(x, digits = 0) {
  out <- formatC(as.numeric(x), format = "f", digits = digits, big.mark = " ", decimal.mark = ",")
  out[is.na(x)] <- ""
  out
}

kt <- function(x, caption = NULL, ...) {
  rownames(x) <- NULL
  knitr::kable(x, format = "pipe", caption = caption, ...)
}

# Figure already produced by the pipeline (results/figures), with a Quarto
# cross-reference id (fig-<id>). The path is written relative to the folder of
# the document that pandoc converts (SPSO_DOC_DIR, set by render_reports.R:
# "reports" for the native Quarto route, "reports/_knit" for the fallback),
# because pandoc on Linux reads an absolute path as a relative one (it prefixes "./").
fig <- function(file, caption, id, dir = c("results", "figures")) {
  stopifnot(file.exists(do.call(file.path, c(list(spso_root), as.list(dir), file))))
  doc_dir <- Sys.getenv("SPSO_DOC_DIR", "reports")
  up <- paste(rep("..", length(strsplit(doc_dir, "/", fixed = TRUE)[[1]])), collapse = "/")
  p <- paste(c(up, dir, file), collapse = "/")
  cat(sprintf("![%s](%s){#fig-%s width=85%%}\n\n", caption, p, id))
}
