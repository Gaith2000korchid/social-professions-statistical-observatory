mk <- function(k, value, status = "observed", cell = paste0("A", seq_along(value))) {
  data.frame(k = k, value = value, value_status = status, source_sheet = "S",
             source_cell = cell, stringsAsFactors = FALSE)
}

test_that("identity_check passes, fails and handles codes correctly", {
  parts <- mk(c("a", "a", "b", "b", "c", "c"), c(1, 2, 5, NA, 3, 4),
              c("observed", "observed", "observed", "not_applicable", "observed", "suppressed"))
  total <- mk(c("a", "b", "c"), c(3, 6, 7))
  r <- identity_check("T", parts, total, "k")
  expect_equal(r$status[r$scope == "a"], "pass")
  expect_equal(r$status[r$scope == "b"], "fail")          # 5 + '-'(=0) != 6
  expect_equal(r$classification[r$scope == "b"], "minor_discrepancy")
  expect_equal(r$status[r$scope == "c"], "not_evaluable") # suppressed part
})

test_that("discrepancies are classified by size", {
  expect_equal(classify_identity(c(0, 1, -2, 3, NA)),
               c(NA, "minor_discrepancy", "minor_discrepancy", "anomaly", NA))
})

test_that("bound_check detects sub-populations larger than their parent", {
  sub <- mk(c("a", "b", "c"), c(1, 9, NA), c("observed", "observed", "suppressed"))
  par <- mk(c("a", "b", "c"), c(5, 8, 3))
  r <- bound_check("B", sub, par, "k", "x <= y")
  expect_equal(r$status, c("pass", "fail", "not_evaluable"))
})

test_that("rule catalogue ids are unique and documented", {
  rc <- rule_catalogue()
  expect_equal(anyDuplicated(rc$rule_id), 0L)
  expect_false(any(is.na(rc$description) | rc$description == ""))
})

test_that("checks on the real file: structure passes, known anomalies are found", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  p <- get_parsed()
  qc <- run_quality_checks(p$wb, p$nat, p$reg, p$desc)
  expect_true(all(qc$status[startsWith(qc$rule_id, "S")] == "pass"))
  expect_true(all(qc$rule_id %in% rule_catalogue()$rule_id))
  # 'Reg interruptions' holds definitive interruptions.
  expect_true(all(qc$status[qc$rule_id == "X05"] %in% c("pass", "not_evaluable")))
  # Documented anomaly: DEEJE Parcoursup applicants F + M = 0 != T.
  expect_true(any(qc$rule_id == "N01" & qc$status == "fail" &
                  grepl("DEEJE!D73", qc$cells)))
  # Documented particularity: DEME (2-year programme) has 3rd-year students.
  expect_true(any(qc$rule_id == "P04" & grepl("^DEME", qc$scope)))
})

test_that("reconstruction R01 is conditional, separate and not used by default", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  nat <- apply_reconstructions(get_parsed()$nat)
  log <- attr(nat, "reconstructions")
  expect_equal(nrow(log), 2L)
  expect_true(all(grepl("not confirmed", log$status)))
  dj <- nat[nat$item == "parcoursup_applicants" & nat$diploma_code == "DEEJE", ]
  # Published values are kept as published.
  expect_equal(dj$value[dj$sex %in% c("F", "M")], c(0, 0))
  # Default analysis value = published value.
  expect_identical(pick_value(nat), nat$value)
  # Opt-in: reconstructed values satisfy F + M = T and the diploma additivity.
  v <- pick_value(nat, use_reconstructed = TRUE)
  expect_equal(sum(v[nat$item == "parcoursup_applicants" & nat$diploma_code == "DEEJE" &
                       nat$sex %in% c("F", "M")]),
               dj$value[dj$sex == "T"])
  pa <- nat$item == "parcoursup_applicants"
  for (s in c("F", "M")) {
    expect_equal(sum(v[pa & nat$diploma_code != "ALL" & nat$sex == s]),
                 v[pa & nat$diploma_code == "ALL" & nat$sex == s])
  }
  # Only the two reconstructed cells differ between the two choices.
  expect_equal(sum(!is.na(nat$value_reconstructed)), 2L)
  expect_equal(sum(v != nat$value, na.rm = TRUE), 2L)
})

test_that("suppressed and unavailable cells are never reconstructed or imputed", {
  skip_if_no_data(raw_available(), "raw file not downloaded")
  p <- get_parsed()
  nat <- apply_reconstructions(p$nat)
  hidden <- nat$value_status != "observed"
  expect_true(any(nat$value_status == "suppressed"))
  expect_true(all(is.na(nat$value[hidden])))
  expect_true(all(is.na(nat$value_reconstructed[hidden])))
  expect_true(all(is.na(pick_value(nat, TRUE)[hidden & nat$value_status != "not_applicable"])))
  reg <- p$reg
  expect_true(all(is.na(reg$value[reg$value_status %in% c("suppressed", "not_available")])))
})

test_that("raw files match the reference SHA-256 recorded in config/sources.csv", {
  src <- read_sources()
  expect_true(all(nchar(src$reference_sha256) == 64))
  for (i in seq_len(nrow(src))) {
    f <- proj_path(src$local_path[i])
    skip_if_no_data(file.exists(f), paste(src$source_id[i], "not downloaded"))
    expect_equal(file_sha256(f), src$reference_sha256[i])
  }
})

test_that("fresh-install download is accepted only if it matches the reference (offline)", {
  root <- tempfile("fresh_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  payload <- tempfile(); writeBin(charToRaw("official file v1"), payload)
  fake_dl <- function(content_file) function(url, dest) {
    file.copy(content_file, dest, overwrite = TRUE); 0L
  }
  src <- data.frame(source_id = "x", publisher = "p", dataset_id = "d", attachment_id = "a",
                    attachment_title = "t", local_path = "data/raw/x/x.xlsx",
                    reference_sha256 = file_sha256(payload), stringsAsFactors = FALSE)
  dest <- file.path(root, "data/raw/x/x.xlsx")
  # 1. Matching download: file written with provenance.
  prov <- suppressMessages(fetch_source("x", src, root, fake_dl(payload)))
  expect_true(file.exists(dest))
  expect_true(prov$sha256_matches_reference)
  # 2. Present file re-verified; tampering is detected.
  expect_silent(suppressMessages(fetch_source("x", src, root, fake_dl(payload))))
  writeBin(charToRaw("tampered"), dest)
  expect_error(fetch_source("x", src, root, fake_dl(payload)), "does not match")
  # 3. Fresh install where upstream changed: refused, kept aside, nothing written.
  unlink(dest)
  other <- tempfile(); writeBin(charToRaw("official file v2"), other)
  expect_error(fetch_source("x", src, root, fake_dl(other)), "upstream file has changed")
  expect_false(file.exists(dest))
  expect_true(file.exists(paste0(dest, ".mismatch")))
})
