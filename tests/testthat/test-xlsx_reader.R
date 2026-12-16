test_that("column letters convert to indices and back", {
  expect_equal(col_letters_to_int(c("A", "Z", "AA", "AZ", "BA", "XFD")),
               c(1, 26, 27, 52, 53, 16384))
  expect_equal(col_int_to_letters(c(1, 26, 27, 52, 53, 16384)),
               c("A", "Z", "AA", "AZ", "BA", "XFD"))
})

test_that("cell references are parsed into row/col", {
  r <- parse_ref(c("A1", "Q25", "AB103"))
  expect_equal(r$row, c(1L, 25L, 103L))
  expect_equal(r$col, c(1L, 17L, 28L))
})

test_that("relationship targets are resolved relative to their part", {
  expect_equal(resolve_target("xl", "worksheets/sheet1.xml"), "xl/worksheets/sheet1.xml")
  expect_equal(resolve_target("xl/worksheets", "../comments1.xml"), "xl/comments1.xml")
  expect_equal(resolve_target("xl", "/xl/worksheets/sheet2.xml"), "xl/worksheets/sheet2.xml")
})

test_that("cells_to_grid rebuilds a rectangular grid", {
  cells <- data.frame(row = c(1L, 2L), col = c(1L, 3L), value = c("a", "b"))
  g <- cells_to_grid(cells)
  expect_equal(dim(g), c(2L, 3L))
  expect_equal(g[2, 3], "b")
  expect_true(is.na(g[1, 2]))
})

test_that("raw workbook is read with its real structure", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  wb <- get_parsed()$wb
  expect_equal(nrow(wb$sheets), 38L)
  expect_true(all(wb$sheets$state == "visible"))
  expect_equal(nrow(wb$cells), 13848L)
  expect_equal(nrow(wb$merged), 1421L)
  expect_equal(nrow(wb$comments), 1L)
  v <- function(s, a) wb$cells$value[wb$cells$sheet == s & wb$cells$address == a]
  expect_equal(v("TOTAL", "F12"), "57190")
  expect_equal(v("TOTAL", "D82"), "1112")
  expect_equal(v("DEAES", "D13"), "s.")
  expect_match(v("Sommaire", "A1"), "2024")
  # Shared formula children keep their cached value.
  expect_equal(v("VAE totale", "O26"), "7231")
})
