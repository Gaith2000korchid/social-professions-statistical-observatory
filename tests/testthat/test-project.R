test_that("no top-level function is defined in two R modules", {
  # load_project_functions() sources every module into one environment: a
  # name defined twice would silently replace the earlier definition.
  files <- list.files(proj_path("R"), pattern = "\\.R$", full.names = TRUE)
  defs <- do.call(rbind, lapply(files, function(f) {
    ex <- parse(f, keep.source = FALSE)
    nm <- vapply(ex, function(e) {
      if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
          is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) as.character(e[[2]]) else NA_character_
    }, character(1))
    if (all(is.na(nm))) NULL else data.frame(name = nm[!is.na(nm)], file = basename(f))
  }))
  dup <- defs[defs$name %in% defs$name[duplicated(defs$name)], ]
  expect_equal(nrow(dup), 0, info = paste(dup$name, dup$file, collapse = "; "))
})

test_that("versionable code contains no machine-specific absolute path", {
  abs_path_re <- "(^|[[:space:]\"'(=])[A-Za-z]:[/\\\\]|/Users/|/home/"
  expect_true(grepl(abs_path_re, 'p <- "C:/data/x.csv"')); expect_false(grepl(abs_path_re, 'u <- "https://a.b"'))
  files <- c(list.files(proj_path("R"), "\\.R$", full.names = TRUE),
             list.files(proj_path("scripts"), "\\.R$", full.names = TRUE),
             list.files(proj_path("reports"), "\\.(R|qmd)$", full.names = TRUE),
             list.files(proj_path("sql"), "\\.sql$", full.names = TRUE),
             list.files(proj_path("ci"), "\\.R$", full.names = TRUE),
             proj_path(".github", "workflows", "ci.yml"))
  hits <- unlist(lapply(files, function(f) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    i <- grep(abs_path_re, x)
    if (length(i)) paste0(basename(f), ":", i) else character(0)
  }))
  expect_length(hits, 0)
})

test_that("parallel exports name the environment of the objects", {
  # clusterExport() looks in .GlobalEnv by default: a script sourced into a
  # local environment (e.g. by a driver) would fail to export its objects.
  x <- unlist(lapply(list.files(proj_path("scripts"), "\\.R$", full.names = TRUE), readLines, warn = FALSE))
  calls <- grep("clusterExport\\(", x, value = TRUE)
  expect_gt(length(calls), 0)
  expect_true(all(grepl("envir\\s*=", calls)))
})

test_that("CI output comparison tolerates rounding noise but not real changes", {
  sys.source(proj_path("ci", "compare_outputs.R"), envir = environment())
  a <- data.frame(k = c("a", "b", "c"), v = c("1.5", "2", ""), s = c("x", "y", "z"))
  b <- a; b$v[1] <- "1.50000000000001"
  expect_true(is.na(compare_csv_frames(a, b)))              # floating noise
  b <- a; b$v[2] <- "2.001"
  expect_match(compare_csv_frames(a, b), "numeric differences")
  b <- a; b$v[3] <- "0"
  expect_match(compare_csv_frames(a, b), "missing in one file only")  # NA vs value
  b <- a; b$s[2] <- "Y"
  expect_match(compare_csv_frames(a, b), "text differences")
  expect_match(compare_csv_frames(a, a[1:2, ]), "row count differs")
  expect_match(compare_csv_frames(a, a[, c("k", "v")]), "columns differ")
  f <- tempfile(fileext = ".csv"); utils::write.csv(a, f, row.names = FALSE)
  expect_equal(compare_output_file(f, tempfile()), "not regenerated")
  expect_true(is.na(compare_output_file(f, f)))
})
