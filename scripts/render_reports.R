# Phase 9 - render the Quarto reports to self-contained HTML and check them.
# Usage (from the project root): Rscript scripts/render_reports.R
#
# Normal route: `quarto render reports/<name>.qmd` (Quarto's knitr engine,
# which needs the rmarkdown package).
# Fallback route, used only when rmarkdown cannot be loaded (on the Windows
# development machine Smart App Control blocks htmltools.dll, an rmarkdown
# dependency): knitr::knit() runs the R chunks into reports/_knit/<name>.md,
# then `quarto render` turns that markdown into HTML. Same source, same
# results; only the execution engine differs. No protection is bypassed.
#
# Quarto is found with QUARTO_PATH, else on the PATH.
# Exit status 1 if a report fails to render or fails its checks.

source(file.path("R", "paths.R"))
setwd(find_project_root())

quarto <- Sys.getenv("QUARTO_PATH", unname(Sys.which("quarto")))
if (!nzchar(quarto)) stop("Quarto not found (set QUARTO_PATH or add quarto to the PATH)", call. = FALSE)
native <- !identical(Sys.getenv("SPSO_RENDER_ROUTE"), "knitr") &&  # SPSO_RENDER_ROUTE=knitr forces the fallback
  !inherits(try(loadNamespace("rmarkdown"), silent = TRUE), "try-error")
message("Quarto: ", system2(quarto, "--version", stdout = TRUE),
        " | route: ", if (native) "quarto + knitr engine" else "knitr::knit + quarto (rmarkdown unavailable)")

reports <- strsplit(Sys.getenv("SPSO_REPORTS", "statistical_report,survey_methodology"), ",")[[1]]
render_one <- function(name) {
  qmd <- file.path("reports", paste0(name, ".qmd"))
  html <- file.path("reports", paste0(name, ".html"))
  unlink(html)
  if (native) {
    Sys.setenv(SPSO_DOC_DIR = "reports")
    st <- system2(quarto, c("render", shQuote(qmd), "--to", "html"))
  } else {
    kdir <- file.path("reports", "_knit"); dir.create(kdir, showWarnings = FALSE)
    md <- file.path(kdir, paste0(name, ".md"))
    Sys.setenv(SPSO_DOC_DIR = "reports/_knit")
    old <- setwd("reports")
    knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE, error = FALSE, fig.path = file.path("_knit", paste0(name, "_files"), ""))
    ok <- try(knitr::knit(basename(qmd), output = file.path("_knit", basename(md)), encoding = "UTF-8", quiet = TRUE))
    setwd(old)
    if (inherits(ok, "try-error")) return(FALSE)
    st <- system2(quarto, c("render", shQuote(md), "--to", "html"))
    if (st == 0) file.copy(file.path(kdir, paste0(name, ".html")), html, overwrite = TRUE)
  }
  st == 0 && file.exists(html)
}

check_html <- function(name) {
  html <- file.path("reports", paste0(name, ".html"))
  txt <- paste(readLines(html, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  count <- function(p) lengths(regmatches(txt, gregexpr(p, txt, perl = TRUE)))
  data.frame(report = name, size_kb = round(file.size(html) / 1024),
             embedded_images = count("<img[^>]+src=\"data:image/"),
             external_images = count("<img[^>]+src=\"(?!data:)"),
             tables = count("<table"),
             equations = count("<math[ >]"), unconverted_tex = count("class=\"math (display|inline)\">\\\\[\\[(]"),
             unresolved_refs = count("\\?@(fig|tbl|sec|eq)-"),
             r_errors = count("## Error|Error in "),
             external_scripts = count("<script[^>]+src=\"http"), links = count("<a href=\"http"))
}

ok <- vapply(reports, render_one, logical(1))
if (!all(ok)) stop("Rendering failed: ", paste(reports[!ok], collapse = ", "), call. = FALSE)
chk <- do.call(rbind, lapply(reports, check_html))
chk$route <- if (native) "quarto-knitr" else "knitr-then-quarto"
print(chk, row.names = FALSE)
write.csv(chk, file.path("reports", "render_checks.csv"), row.names = FALSE)
bad <- chk$embedded_images == 0 | chk$external_images > 0 | chk$tables == 0 |
  chk$unresolved_refs > 0 | chk$r_errors > 0 | chk$unconverted_tex > 0 | chk$external_scripts > 0
if (any(bad)) { message("Report checks failed: ", paste(chk$report[bad], collapse = ", ")); quit(status = 1) }
cat("REPORTS OK\n")
