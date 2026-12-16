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
# cross-reference id (fig-<id>).
fig <- function(file, caption, id, dir = c("results", "figures")) {
  p <- normalizePath(do.call(file.path, c(list(spso_root), as.list(dir), file)), winslash = "/", mustWork = TRUE)
  cat(sprintf("![%s](%s){#fig-%s width=85%%}\n\n", caption, p, id))
}
