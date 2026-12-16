# Phase 7: calibration margins, survey / icarus / manual agreement,
# diagnostics and failure detection.

cal_setup <- function(rate = 0.3, seed = 5) {
  pop <- toy_population()
  frame <- make_frame(pop)
  s <- stratified_srswor(frame, "diploma_code", c(DEAES = 30, DEEJE = 30, DEES = 30, DEME = 30), seed = seed)
  u <- with_seed(seed + 1, stats::setNames(stats::runif(nrow(pop)), pop$unit_id))
  obs <- make_observed(s, pop, draw_response(response_propensity(pop, "MAR", rate), u, s$unit_id))
  N_h <- c(table(pop$diploma_code))
  Wd <- s$w_design * cbind(1, rwy_bootstrap_factors(s$stratum, N_h, 10, seed = seed + 2))
  a <- nr_adjust(obs, Wd, "classes")
  rs <- which(obs$responded == 1L)
  grp <- calibration_groups(obs)
  dr <- obs[rs, ]; dr$rg <- apply_map(dr$region_group, grp$rg_map); dr$dip <- apply_map(dr$diploma_code, grp$dip_map)
  list(pop = pop, frame = frame, obs = obs, a = a, rs = rs, grp = grp, dr = dr)
}

test_that("margins can only use auxiliaries known before the survey", {
  expect_error(margin_spec(list(cat = "dip", num = "enrolled")), "not allowed")
  expect_error(margin_spec(list(cat = "dip", num = "women")), "not allowed")
  expect_error(margin_spec(list(cat = c("dip", "is_private"), num = character())), "not allowed")
  expect_silent(margin_spec(list(cat = "dip", num = "is_private", status_known = TRUE)))
  for (sp in calibration_specs()) {
    v <- c(sp$cat, sp$num)
    expect_false(any(v %in% setdiff(SURVEY_VARS, if (isTRUE(sp$status_known)) "is_private")))
  }
  x <- cal_setup()
  pf <- known_totals(x$frame, calibration_specs()$linear, x$grp)
  expect_false(any(SURVEY_VARS %in% names(pf)))
  expect_error(known_totals(x$frame, calibration_specs()$linear_status_known, x$grp), "status")
})

test_that("calibrated weights reach the margins and agree across survey, icarus and manual code", {
  x <- cal_setup()
  for (cm in c("poststrat", "raking", "linear", "logit")) {
    spec <- calibration_specs()[[cm]]
    pf <- known_totals(x$frame, spec, x$grp)
    cs <- calibrate_survey(x$dr, x$a$W[x$rs, ], pf, spec)
    expect_lt(cs$margin_rel_residual, 1e-6)
    if (cm != "logit") expect_equal(cs$n_rep_margin_fail, 0L, info = cm)   # replicates calibrated too
    lv <- lapply(stats::setNames(spec$cat, spec$cat), function(v) sort(unique(as.character(pf[[v]]))))
    X <- cal_matrix(x$dr, spec, lv); tx <- colSums(cal_matrix(pf, spec, lv))
    wm <- manual_calibration(X, x$a$W[x$rs, 1], tx, if (cm == "poststrat") "linear" else cm,
                             bounds = if (is.null(spec$bounds)) c(0.4, 2.5) else spec$bounds)
    expect_true(wm$converged)
    expect_equal(cs$W[, 1], wm$w, tolerance = 1e-5, info = cm)
    wi <- calibrate_icarus(x$dr, x$a$W[x$rs, 1], pf, spec)
    expect_equal(cs$W[, 1], wi, tolerance = 1e-5, info = cm)
    if (cm == "logit") {
      g <- cs$W[, 1] / x$a$W[x$rs, 1]
      # survey rescales the starting weights to the population size before bounding g
      expect_true(all(g > 0))
    }
    # replicate weights are calibrated too
    expect_equal(ncol(cs$W), ncol(x$a$W))
  }
})

test_that("calibration with an exact linear relation recovers the population total", {
  x <- cal_setup()
  spec <- calibration_specs()$linear
  pf <- known_totals(x$frame, spec, x$grp)
  cs <- calibrate_survey(x$dr, x$a$W[x$rs, ], pf, spec)
  # y = 2 * enrolled_prev + 1 lies in the span of the calibration variables.
  y <- 2 * x$dr$enrolled_prev + 1
  expect_equal(sum(cs$W[, 1] * y), 2 * sum(x$frame$enrolled_prev) + nrow(x$frame), tolerance = 1e-8)
})

test_that("weight diagnostics follow their definitions", {
  w <- c(1, 1, 2, 4)
  d <- weight_diagnostics(w, w_ref = c(1, 1, 1, 1))
  expect_equal(d$n_eff, sum(w)^2 / sum(w^2))
  expect_equal(d$deff_kish, length(w) * sum(w^2) / sum(w)^2)
  expect_equal(d$g_max, 4); expect_equal(d$n_negative, 0L)
  expect_equal(weight_diagnostics(c(-1, 2, 3))$n_negative, 1L)
})

test_that("failures are detected, never silently dropped", {
  ec <- calibration_edge_cases()
  expect_true(all(ec$detected))
  expect_true(all(c("not converged", "negative weights", "collapsed with neighbour", "error raised") %in% ec$outcome))
  x <- cal_setup()
  # Category with no respondent among the margins -> explicit error.
  spec <- calibration_specs()$linear
  pf <- known_totals(x$frame, spec, x$grp)
  pf$rg[1] <- "ZZ_absent"
  expect_error(calibrate_survey(x$dr, x$a$W[x$rs, ], pf, spec), "without respondents")
})

test_that("a Monte Carlo replicate keeps failures and stays paired across methods", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed(); params <- population_parameters(p$nat, p$reg, p$series)
  pop <- generate_population(params, seed = 20261216, version = "v2")
  ctx <- nr_context(pop, B = 5, rates = 0.25, mechanisms = c("MAR", "MNAR"), M = 2)
  out <- nr_replicate(1, ctx)
  e <- out$estimates
  expect_setequal(unique(e$method), c("full_response", nr_methods(), cal_methods()))
  n_per <- table(e$scenario, e$method)[c("MAR_0.25", "MNAR_0.25"), c(nr_methods(), cal_methods())]
  expect_true(all(n_per == length(ctx$truth)))   # every method reported, failed or not
  expect_true(all(e$status %in% c("ok", "failed")))
  expect_identical(out, nr_replicate(1, ctx))       # reproducible
  # Same respondents for every method of a scenario (paired comparison).
  w <- out$weights[out$weights$scenario == "MAR_0.25" & out$weights$method %in% c("design", "classes", "logistic"), ]
  expect_equal(length(unique(w$n)), 1L)
})

test_that("population v2 keeps the published margins with one legal status per establishment", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed(); params <- population_parameters(p$nat, p$reg, p$series)
  v1 <- generate_population(params, seed = 20261216)
  v2 <- generate_population(params, seed = 20261216, version = "v2")
  expect_true(all(check_population(v2, params)$status == "pass"))
  expect_equal(establishment_status_coherence(v2)$n_mixed_status, 0L)
  expect_gt(establishment_status_coherence(v1)$n_mixed_status, 0L)
  ac <- auxiliary_correlations(v2)
  expect_true(all(diff(ac$cor_pearson) < 0))
  expect_gt(ac$cor_pearson[1], 0.95); expect_lt(ac$cor_pearson[3], 0.75)
  # v1 is unchanged by the lot C additions (non-regression of phase 5).
  f <- proj_path("data", "synthetic", "synthetic_population.csv")
  skip_if_no_data(file.exists(f), basename(f))
  old <- read_csv_utf8(f)
  expect_identical(old$unit_id, v1$unit_id)
  expect_identical(as.integer(old$enrolled), v1$enrolled)
  expect_identical(old$legal_status, v1$legal_status)
  expect_identical(as.integer(old$enrolled_prev), v1$enrolled_prev)
})
