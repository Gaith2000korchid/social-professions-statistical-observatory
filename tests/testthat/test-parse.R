nat_value <- function(nat, item, diploma = "ALL", sex = "T", year = "ALL",
                      pop = "all", geo = "AGG_FRANCE") {
  x <- nat[nat$item == item & nat$diploma_code == diploma & nat$sex == sex &
           nat$training_year == year & nat$population == pop & nat$geo_code == geo, ]
  expect_equal(nrow(x), 1L)
  x$value
}

test_that("national tables have unique keys and complete dimensions", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  nat <- get_parsed()$nat
  key <- c("diploma_code", "item", "sex", "population", "training_year", "geo_code")
  expect_equal(sum(duplicated(nat[key])), 0L)
  for (k in key) expect_false(anyNA(nat[[k]]), info = k)
  expect_setequal(unique(nat$diploma_code), c("ALL", diploma_reference()$diploma_code))
  expect_true(all(nat$item %in% item_docs()$item))
  expect_false(any(nat$value_status == "unknown_code"))
})

test_that("published values are kept verbatim", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  p <- get_parsed()
  for (df in list(p$nat, p$reg)) {
    obs <- df$value_status == "observed"
    expect_equal(df$value[obs], as.numeric(df$value_raw[obs]))
    expect_true(all(is.na(df$value[!obs])))
  }
})

test_that("key national figures match the DREES release of 31/10/2025", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  nat <- get_parsed()$nat
  # Release text: 57 200 students, 1 112 programmes, 20 340 graduates,
  # 5 600 interruptions of which 4 230 definitive, 32 partial VAE,
  # 1 420 reduced schooling, 15 500 ES, 9 300 AES, 6 600 ASS.
  expect_equal(nat_value(nat, "enrolled"), 57190)
  expect_equal(nat_value(nat, "programmes_total"), 1112)
  expect_equal(nat_value(nat, "graduates_standard"), 20338)
  expect_equal(nat_value(nat, "interruptions_all"), 5615)
  expect_equal(nat_value(nat, "interruptions_definitive"), 4230)
  expect_equal(nat_value(nat, "graduates_partial_vae"), 32)
  expect_equal(nat_value(nat, "graduates_reduced_schooling"), 1424)
  expect_equal(round(nat_value(nat, "enrolled", "DEES"), -2), 15500)
  expect_equal(round(nat_value(nat, "enrolled", "DEAES"), -2), 9300)
  expect_equal(round(nat_value(nat, "enrolled", "DEASS"), -2), 6600)
  # 82.6 % women; 7.4 % definitive interruption rate.
  expect_equal(round(100 * nat_value(nat, "enrolled", sex = "F") /
                       nat_value(nat, "enrolled"), 1), 82.6)
  expect_equal(round(nat_value(nat, "interruption_rate_definitive"), 1), 7.4)
})

test_that("regional tables have the expected shape and geography", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  reg <- get_parsed()$reg
  expect_equal(nrow(reg), 5880L)
  expect_equal(sum(duplicated(reg[c("source_sheet", "diploma_code", "geo_code")])), 0L)
  expect_false(anyNA(reg$geo_code))
  expect_false(anyNA(reg$diploma_code))
  expect_equal(length(unique(reg$source_sheet)), 20L)
  # Total VAE full validations (release: 7 230).
  v <- reg$value[reg$source_sheet == "VAE totale" & reg$diploma_code == "ALL" &
                 reg$geo_code == "AGG_FRANCE"]
  expect_equal(v, 7231)
})

test_that("diploma descriptions are parsed from the documentation sheet", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  d <- get_parsed()$desc
  expect_equal(nrow(d), 15L)
  expect_setequal(d$diploma_code, diploma_reference()$diploma_code)
  expect_true(all(d$rncp_level %in% 3:7))
  expect_equal(d$max_training_years[d$diploma_code == "DEME"], 2L)
  expect_true(is.na(d$max_training_years[d$diploma_code == "DPF"]))
})
