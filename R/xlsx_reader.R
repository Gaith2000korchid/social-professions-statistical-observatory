# Minimal, dependency-light reader for .xlsx workbooks (Office Open XML).
#
# Why not readxl/openxlsx? On the development machine, Windows Smart App
# Control blocks the compiled DLLs of readxl, openxlsx, openxlsx2, tidyxl and
# data.table (see docs/environment.md). An .xlsx file is a zip archive of XML
# parts, so it can be read with utils::unzip() and xml2. This reader returns
# cells in long ("tidy cells") format, which is also the most faithful
# representation for inspecting presentation-oriented statistical tables:
# every non-empty cell keeps its address, its raw type and its raw value.
#
# Scope: worksheets only (no charts), shared strings incl. rich text runs,
# inline strings, booleans, errors, cached formula results, merged ranges and
# legacy cell comments (notes). Number formats/dates are not interpreted.

xlsx_unzip <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  exdir <- tempfile("xlsx_")
  dir.create(exdir)
  utils::unzip(path, exdir = exdir)
  exdir
}

xlsx_read_part <- function(exdir, part) {
  f <- file.path(exdir, part)
  if (!file.exists(f)) return(NULL)
  xml2::xml_ns_strip(xml2::read_xml(f))
}

# Attribute lookup that ignores namespace prefixes (e.g. "r:id" -> "id").
xml_attr_any_ns <- function(nodes, local_name) {
  vapply(nodes, function(n) {
    a <- xml2::xml_attrs(n)
    hit <- a[sub("^.*:", "", names(a)) == local_name]
    if (length(hit)) unname(hit[[1]]) else NA_character_
  }, character(1))
}

# Resolve a relationship target relative to the directory of its source part.
resolve_target <- function(base_dir, target) {
  if (startsWith(target, "/")) return(sub("^/", "", target))
  parts <- strsplit(file.path(base_dir, target), "/", fixed = TRUE)[[1]]
  out <- character()
  for (p in parts) {
    if (p == "..") out <- head(out, -1) else if (p != "." && p != "") out <- c(out, p)
  }
  paste(out, collapse = "/")
}

read_rels <- function(exdir, rels_part, base_dir) {
  doc <- xlsx_read_part(exdir, rels_part)
  if (is.null(doc)) {
    return(data.frame(id = character(), type = character(), target = character()))
  }
  rel <- xml2::xml_find_all(doc, "//Relationship")
  data.frame(
    id = xml2::xml_attr(rel, "Id"),
    type = basename(xml2::xml_attr(rel, "Type")),
    target = vapply(xml2::xml_attr(rel, "Target"), resolve_target, character(1),
                    base_dir = base_dir, USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

#' List worksheets of a workbook with their visibility and XML part.
xlsx_sheets <- function(path, exdir = NULL) {
  if (is.null(exdir)) {
    exdir <- xlsx_unzip(path)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  }
  wb <- xlsx_read_part(exdir, "xl/workbook.xml")
  sh <- xml2::xml_find_all(wb, "//sheets/sheet")
  rels <- read_rels(exdir, "xl/_rels/workbook.xml.rels", "xl")
  rid <- xml_attr_any_ns(sh, "id")
  state <- xml2::xml_attr(sh, "state")
  data.frame(
    position = seq_along(sh),
    sheet = xml2::xml_attr(sh, "name"),
    state = ifelse(is.na(state), "visible", state),
    part = rels$target[match(rid, rels$id)],
    stringsAsFactors = FALSE
  )
}

shared_strings <- function(exdir) {
  doc <- xlsx_read_part(exdir, "xl/sharedStrings.xml")
  if (is.null(doc)) return(character())
  si <- xml2::xml_find_all(doc, "/sst/si")
  # Concatenate all text runs, excluding phonetic runs (rPh).
  vapply(si, function(node) {
    t <- xml2::xml_find_all(node, ".//t[not(ancestor::rPh)]")
    paste(xml2::xml_text(t), collapse = "")
  }, character(1))
}

# Convert column letters ("A", "AB") to integer indices.
col_letters_to_int <- function(x) {
  vapply(strsplit(toupper(x), ""), function(ch) {
    sum((match(ch, LETTERS)) * 26^(rev(seq_along(ch)) - 1))
  }, numeric(1))
}

parse_ref <- function(ref) {
  data.frame(
    row = as.integer(sub("^[A-Z]+", "", ref)),
    col = as.integer(col_letters_to_int(sub("[0-9]+$", "", ref)))
  )
}

#' Read all non-empty cells of one worksheet in long format.
#'
#' @return data.frame with columns sheet, address, row, col, type
#'   ("s" shared string, "n" number, "b" boolean, "str" formula string,
#'   "inlineStr", "e" error), value (character, as stored), formula.
xlsx_cells <- function(path, sheet, exdir = NULL, sst = NULL, sheets = NULL) {
  if (is.null(exdir)) {
    exdir <- xlsx_unzip(path)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  }
  if (is.null(sheets)) sheets <- xlsx_sheets(path, exdir)
  if (is.null(sst)) sst <- shared_strings(exdir)
  part <- sheets$part[match(sheet, sheets$sheet)]
  if (is.na(part)) stop("Sheet not found: ", sheet, call. = FALSE)

  doc <- xlsx_read_part(exdir, part)
  cells <- xml2::xml_find_all(doc, "//sheetData/row/c")
  empty <- data.frame(sheet = character(), address = character(),
                      row = integer(), col = integer(), type = character(),
                      value = character(), formula = character(),
                      stringsAsFactors = FALSE)
  if (!length(cells)) return(empty)

  ref <- xml2::xml_attr(cells, "r")
  type <- xml2::xml_attr(cells, "t")
  type[is.na(type)] <- "n"
  v_node <- xml2::xml_find_first(cells, "./v")
  value <- xml2::xml_text(v_node)
  value[is.na(xml2::xml_name(v_node))] <- NA_character_
  is_inline <- type == "inlineStr"
  if (any(is_inline)) {
    value[is_inline] <- vapply(cells[is_inline], function(n) {
      paste(xml2::xml_text(xml2::xml_find_all(n, "./is//t")), collapse = "")
    }, character(1))
  }
  is_shared <- type == "s" & !is.na(value)
  value[is_shared] <- sst[as.integer(value[is_shared]) + 1L]
  f_node <- xml2::xml_find_first(cells, "./f")
  formula <- xml2::xml_text(f_node)
  formula[is.na(xml2::xml_name(f_node))] <- NA_character_

  rc <- parse_ref(ref)
  out <- data.frame(sheet = sheet, address = ref, row = rc$row, col = rc$col,
                    type = type, value = value, formula = formula,
                    stringsAsFactors = FALSE)
  # Keep only cells holding a value (styled empty cells are dropped).
  out <- out[!is.na(out$value) & out$value != "", , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Merged cell ranges of one worksheet.
xlsx_merged <- function(path, sheet, exdir = NULL, sheets = NULL) {
  if (is.null(exdir)) {
    exdir <- xlsx_unzip(path)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  }
  if (is.null(sheets)) sheets <- xlsx_sheets(path, exdir)
  part <- sheets$part[match(sheet, sheets$sheet)]
  doc <- xlsx_read_part(exdir, part)
  refs <- xml2::xml_attr(xml2::xml_find_all(doc, "//mergeCells/mergeCell"), "ref")
  if (!length(refs)) {
    return(data.frame(sheet = character(), range = character(),
                      first_row = integer(), first_col = integer(),
                      last_row = integer(), last_col = integer()))
  }
  a <- parse_ref(sub(":.*$", "", refs))
  b <- parse_ref(sub("^.*:", "", refs))
  data.frame(sheet = sheet, range = refs, first_row = a$row, first_col = a$col,
             last_row = b$row, last_col = b$col, stringsAsFactors = FALSE)
}

#' Legacy cell comments (notes) of one worksheet.
xlsx_comments <- function(path, sheet, exdir = NULL, sheets = NULL) {
  if (is.null(exdir)) {
    exdir <- xlsx_unzip(path)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  }
  if (is.null(sheets)) sheets <- xlsx_sheets(path, exdir)
  part <- sheets$part[match(sheet, sheets$sheet)]
  rels_part <- file.path(dirname(part), "_rels", paste0(basename(part), ".rels"))
  rels <- read_rels(exdir, rels_part, dirname(part))
  cpart <- rels$target[rels$type == "comments"]
  empty <- data.frame(sheet = character(), address = character(),
                      text = character(), stringsAsFactors = FALSE)
  if (!length(cpart)) return(empty)
  doc <- xlsx_read_part(exdir, cpart[1])
  cm <- xml2::xml_find_all(doc, "//commentList/comment")
  if (!length(cm)) return(empty)
  data.frame(
    sheet = sheet,
    address = xml2::xml_attr(cm, "ref"),
    text = vapply(cm, function(n) paste(xml2::xml_text(xml2::xml_find_all(n, ".//t")),
                                        collapse = ""), character(1)),
    stringsAsFactors = FALSE
  )
}

#' Read a whole workbook once: sheets, cells, merged ranges and comments.
xlsx_read_workbook <- function(path) {
  exdir <- xlsx_unzip(path)
  on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  sheets <- xlsx_sheets(path, exdir)
  sst <- shared_strings(exdir)
  cells <- lapply(sheets$sheet, xlsx_cells, path = path, exdir = exdir,
                  sst = sst, sheets = sheets)
  merged <- lapply(sheets$sheet, xlsx_merged, path = path, exdir = exdir,
                   sheets = sheets)
  comments <- lapply(sheets$sheet, xlsx_comments, path = path, exdir = exdir,
                     sheets = sheets)
  list(sheets = sheets,
       cells = do.call(rbind, cells),
       merged = do.call(rbind, merged),
       comments = do.call(rbind, comments))
}

#' Rebuild a rectangular character grid (rows x cols) from long cells.
cells_to_grid <- function(cells) {
  if (!nrow(cells)) return(matrix(character(), 0, 0))
  m <- matrix(NA_character_, max(cells$row), max(cells$col))
  m[cbind(cells$row, cells$col)] <- cells$value
  m
}
