# CI only - compare the internal xlsx reader (R/xlsx_reader.R) with readxl on
# every sheet of both raw workbooks. readxl cannot be loaded on the Windows
# development machine (Smart App Control blocks its DLL), so this comparison
# runs only on Linux. The folder ci/ is excluded from renv's dependency scan
# (.renvignore): readxl is installed by the CI job, not recorded in renv.lock.
# Usage: Rscript ci/compare_readxl.R   (exit status 1 on any unexplained difference)
#
# Every differing cell is written to results/quality/xlsx_reader_vs_readxl_details.csv
# with a class. Only three classes are accepted, each checked on the values:
#   xml_end_of_line      readxl keeps the literal CR of a CRLF line break; the
#                        internal reader applies XML 1.0 end-of-line handling
#                        (section 2.11: CRLF -> LF). Accepted only if the values
#                        are equal once CRLF is replaced by LF.
#   whitespace_only_cell the cell holds only spaces (xml:space="preserve"); the
#                        internal reader keeps them, readxl returns an empty cell.
#   rich_text_space_run  listed cell by cell in ci/readxl_known_differences.csv
#                        (readxl drops a rich-text run made of one space); accepted
#                        only if the values are equal once all whitespace is removed.
# Any other difference is 'unexplained' and fails the job.

source(file.path("R", "paths.R"))
setwd(find_project_root())
source(file.path("R", "io.R"))
load_project_functions()
if (!requireNamespace("readxl", quietly = TRUE)) stop("readxl is not installed", call. = FALSE)

same_value <- function(a, b) {
  na <- suppressWarnings(as.numeric(a)); nb <- suppressWarnings(as.numeric(b))
  num <- !is.na(na) & !is.na(nb)
  ok <- a == b
  ok[num] <- abs(na[num] - nb[num]) <= 1e-9 * pmax(1, abs(nb[num]))
  ok
}

details <- list()

compare_one <- function(source_id) {
  wb <- read_raw_workbook(source_id)
  path <- source_path(source_id)
  do.call(rbind, lapply(wb$sheets$sheet, function(sh) {
    own <- wb$cells[wb$cells$sheet == sh, ]
    own <- own[own$type != "b" & own$type != "e", ]   # booleans/errors: none expected
    if (!nrow(own)) return(data.frame(source_id = source_id, sheet = sh, n_internal = 0, n_readxl = 0,
                                      n_missing = 0, n_extra = 0, n_different = 0))
    rng <- paste0("A1:", col_int_to_letters(max(own$col)), max(own$row))
    rx <- readxl::read_excel(path, sheet = sh, range = rng, col_names = FALSE, col_types = "text",
                             trim_ws = FALSE, .name_repair = "minimal")
    m <- as.matrix(rx)
    idx <- which(!is.na(m) & m != "", arr.ind = TRUE)
    other <- data.frame(row = idx[, 1], col = idx[, 2], value_rx = m[idx], stringsAsFactors = FALSE)
    j <- merge(own[, c("row", "col", "value")], other, by = c("row", "col"), all = TRUE)
    both <- !is.na(j$value) & !is.na(j$value_rx)
    diff <- !both | !same_value(ifelse(is.na(j$value), "", j$value), ifelse(is.na(j$value_rx), "", j$value_rx))
    if (any(diff)) details[[length(details) + 1]] <<- data.frame(source_id = source_id, sheet = sh,
      cell = paste0(col_int_to_letters(j$col[diff]), j$row[diff]), internal = j$value[diff], readxl = j$value_rx[diff])
    data.frame(source_id = source_id, sheet = sh, n_internal = nrow(own), n_readxl = nrow(other),
               n_missing = sum(is.na(j$value_rx)), n_extra = sum(is.na(j$value)),
               n_different = sum(!same_value(j$value[both], j$value_rx[both])))
  }))
}

res <- do.call(rbind, lapply(read_sources()$source_id, compare_one))
dir.create(proj_path("results", "quality"), showWarnings = FALSE)
write_csv_utf8(res, proj_path("results", "quality", "xlsx_reader_vs_readxl.csv"))
print(res, row.names = FALSE)
det <- if (length(details)) do.call(rbind, details) else
  data.frame(source_id = character(), sheet = character(), cell = character(), internal = character(), readxl = character())
known <- utils::read.csv(file.path("ci", "readxl_known_differences.csv"), colClasses = "character", encoding = "UTF-8")
cls <- function(src, sh, cell, a, b) {
  if (!is.na(a) && !is.na(b) && identical(gsub("\r\n", "\n", b, fixed = TRUE), a)) return("xml_end_of_line")
  if (!is.na(a) && is.na(b) && grepl("^[ ]+$", a)) return("whitespace_only_cell")
  listed <- any(known$source_id == src & known$sheet == sh & known$cell == cell & known$class == "rich_text_space_run")
  if (listed && !is.na(a) && !is.na(b) && identical(gsub("[[:space:]]", "", a), gsub("[[:space:]]", "", b))) return("rich_text_space_run")
  "unexplained"
}
det$class <- if (nrow(det)) mapply(cls, det$source_id, det$sheet, det$cell, det$internal, det$readxl, USE.NAMES = FALSE) else character()
# The details file is uploaded as a CI artifact: it keeps only a 50-character
# escaped excerpt, the length and an MD5 of each text (DREES text is not
# redistributed in full, see docs/data_reuse.md).
excerpt <- function(v) ifelse(is.na(v), NA, encodeString(substr(v, 1, 50)))
md5 <- function(v) vapply(v, function(s) if (is.na(s)) NA_character_ else {
  tf <- tempfile(); writeBin(charToRaw(enc2utf8(s)), tf); on.exit(unlink(tf)); unname(tools::md5sum(tf)) }, "", USE.NAMES = FALSE)
write_csv_utf8(data.frame(det[, c("source_id", "sheet", "cell", "class")],
                          internal_excerpt = excerpt(det$internal), internal_nchar = nchar(det$internal), internal_md5 = md5(det$internal),
                          readxl_excerpt = excerpt(det$readxl), readxl_nchar = nchar(det$readxl), readxl_md5 = md5(det$readxl)),
               proj_path("results", "quality", "xlsx_reader_vs_readxl_details.csv"))
if (nrow(det)) { cat("\nCells that differ (internal reader vs readxl; first 50 characters, escaped):\n")
  short <- function(v) ifelse(is.na(v), "<NA>", encodeString(substr(v, 1, 50)))
  print(data.frame(det[, c("source_id", "sheet", "cell", "class")], internal = short(det$internal), readxl = short(det$readxl)), row.names = FALSE) }
bad <- res$n_missing + res$n_extra + res$n_different
cat(sprintf("readxl %s: %d sheets, %d internal cells, %d differing cells\n",
            as.character(utils::packageVersion("readxl")), nrow(res), sum(res$n_internal), sum(bad)))
print(table(class = factor(det$class, levels = c("xml_end_of_line", "whitespace_only_cell", "rich_text_space_run", "unexplained"))))
stopifnot(nrow(det) == sum(bad))
if (any(det$class == "unexplained")) { cat("Unexplained differences: see the details above.\n"); quit(status = 1) }
cat("All differences are explained representation differences; no cell value differs.\n")
