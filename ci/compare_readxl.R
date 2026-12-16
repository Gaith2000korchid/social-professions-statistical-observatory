# CI only - compare the internal xlsx reader (R/xlsx_reader.R) with readxl on
# every sheet of both raw workbooks. readxl cannot be loaded on the Windows
# development machine (Smart App Control blocks its DLL), so this comparison
# runs only on Linux. The folder ci/ is excluded from renv's dependency scan
# (.renvignore): readxl is installed by the CI job, not recorded in renv.lock.
# Usage: Rscript ci/compare_readxl.R   (exit status 1 on any difference)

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
write_csv_utf8(det, proj_path("results", "quality", "xlsx_reader_vs_readxl_details.csv"))
if (nrow(det)) { cat("\nCells that differ (internal reader vs readxl):\n"); print(det, row.names = FALSE) }
bad <- res$n_missing + res$n_extra + res$n_different
cat(sprintf("readxl %s: %d sheets, %d internal cells, %d differences\n",
            as.character(utils::packageVersion("readxl")), nrow(res), sum(res$n_internal), sum(bad)))
if (any(bad > 0)) quit(status = 1)
