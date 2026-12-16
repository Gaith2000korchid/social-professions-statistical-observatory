test_that("labels are normalised (case, accents, apostrophes, hyphens)", {
  expect_equal(norm_label("  Éducateur   spécialisé "), "educateur specialise")
  expect_equal(norm_label("Provence-Alpes-Côte d’Azur"), "provence alpes cote d'azur")
  expect_equal(norm_label("Grand-Est"), norm_label("Grand Est"))
})

test_that("all observed geography variants map to INSEE codes", {
  expect_equal(map_geo_label(c("Grand-Est", "Grand Est", "Centre-Val-de-Loire",
                               "Bourgogne-France-Comté", "Réunion", "La Réunion",
                               "France entière", "France métropolitaine et DROM ")),
               c("44", "44", "24", "27", "04", "04", "AGG_FRANCE", "AGG_FRANCE"))
  expect_true(is.na(map_geo_label("Atlantis")))
  ref <- geo_reference()
  expect_true(all(unname(geo_label_map) %in% ref$geo_code))
  expect_equal(sum(ref$geo_level == "region_metro"), 13L)
  expect_equal(sum(ref$geo_level == "region_drom"), 5L)
})

test_that("diploma column labels map to codes, incl. observed variants", {
  expect_equal(map_diploma_label(c("Conseiller en économie sociale familiale",
                                   "Conseiller en économie sociale et familiale",
                                   "Mandataire Judiciaire à la Protection des Majeurs",
                                   "Total**", "Total")),
               c("DECESF", "DECESF", "MJPM", "ALL", "ALL"))
  expect_true(is.na(map_diploma_label("Unknown diploma")))
})

test_that("cell values are typed with an explicit status", {
  pv <- parse_value(c("12", "8.3000000000000007", "s.", "-", "n.d", "??", "0"))
  expect_equal(pv$value_status, c("observed", "observed", "suppressed",
                                  "not_applicable", "not_available", "unknown_code", "observed"))
  expect_equal(pv$value[c(1, 7)], c(12, 0))
  expect_true(all(is.na(pv$value[3:6])))
})

test_that("training durations convert to maximum training years", {
  expect_equal(duration_to_max_years(c("De 9 à 24 mois", "2 ans", "1 an",
                                       "30 mois maximum", "3 ans maximum",
                                       "180 heures d’enseignement théorique")),
               c(2L, 2L, 1L, 3L, 3L, NA))
})
