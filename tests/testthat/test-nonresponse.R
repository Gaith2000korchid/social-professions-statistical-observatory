# Phase 6: non-response mechanisms, separation of frame / observed / truth,
# non-response adjustment and imputation.

toy_sample <- function(pop, n_h = c(DEAES = 30, DEEJE = 30, DEES = 30, DEME = 30), seed = 5) {
  stratified_srswor(make_frame(pop), "diploma_code", n_h, seed = seed)
}

test_that("response propensities are valid and hit the target rate", {
  pop <- toy_population()
  for (m in c("MCAR", "MAR", "MNAR")) for (t in c(0.1, 0.25, 0.4)) {
    p <- response_propensity(pop, m, t)
    expect_true(all(p > 0 & p < 1))
    expect_equal(mean(p), 1 - t, tolerance = 1e-8)
    expect_identical(names(p), pop$unit_id)
  }
  expect_equal(stats::sd(response_propensity(pop, "MCAR", 0.25)), 0)
  # MAR depends on frame variables only: changing an outcome leaves it unchanged.
  pop2 <- pop; pop2$enrolled <- pop2$enrolled * 3L; pop2$women <- 0L
  expect_identical(response_propensity(pop, "MAR", 0.25), response_propensity(pop2, "MAR", 0.25))
  expect_false(identical(response_propensity(pop, "MNAR", 0.25), response_propensity(pop2, "MNAR", 0.25)))
  q <- item_propensity(pop, "MNAR", 0.2)
  expect_equal(unname(colMeans(q)), rep(0.8, length(ITEM_VARS)), tolerance = 1e-8)
  expect_error(draw_response(c(a = 1.2), c(a = 0.5), "a"), "Invalid response probabilities")
})

test_that("non-response draws are reproducible and nested across rates", {
  pop <- toy_population(); s <- toy_sample(pop)
  u1 <- with_seed(3, stats::setNames(stats::runif(nrow(pop)), pop$unit_id))
  u2 <- with_seed(3, stats::setNames(stats::runif(nrow(pop)), pop$unit_id))
  expect_identical(u1, u2)
  r10 <- draw_response(response_propensity(pop, "MAR", 0.1), u1, s$unit_id)
  r40 <- draw_response(response_propensity(pop, "MAR", 0.4), u1, s$unit_id)
  expect_identical(r10, draw_response(response_propensity(pop, "MAR", 0.1), u2, s$unit_id))
  expect_true(all(r40 <= r10))   # respondents at 40 % non-response also respond at 10 %
})

test_that("observed data never expose masked values, propensities or the truth", {
  pop <- toy_population(); pop_before <- pop
  s <- toy_sample(pop)
  expect_false(any(SURVEY_VARS %in% names(s)))
  resp <- rep(c(1L, 0L), length.out = nrow(s))
  imask <- matrix(TRUE, nrow(s), length(ITEM_VARS), dimnames = list(NULL, ITEM_VARS)); imask[1:7, "women"] <- FALSE
  obs <- make_observed(s, pop, resp, imask)
  expect_identical(pop, pop_before)   # reference population never modified
  for (v in SURVEY_VARS) expect_true(all(is.na(obs[[v]][resp == 0L])))
  expect_true(all(is.na(obs$women[1:7])))
  expect_false(any(grepl("propens|p_true", names(obs))))
  bad <- obs; bad$enrolled[2] <- 10L
  expect_error(assert_no_leak(bad), "Leak")
  bad2 <- obs; bad2$women[1] <- 3L
  expect_error(assert_no_leak(bad2), "masked item")
  # A sample drawn from the population instead of the frame is refused.
  s_bad <- stratified_srswor(pop, "diploma_code", c(DEAES = 3, DEEJE = 3, DEES = 3, DEME = 3), seed = 1)
  expect_error(make_observed(s_bad, pop, rep(1L, 12)), "frame")
})

test_that("simulation functions refuse data that are not synthetic (real DREES tables)", {
  pop <- toy_population(); real_like <- pop; real_like$synthetic <- FALSE
  expect_error(make_frame(real_like), "synthetic")
  expect_error(response_propensity(real_like, "MAR", 0.2), "synthetic")
  skip_if_no_data(processed_available(), "processed data not built")
  nat <- load_processed()$nat
  expect_error(assert_synthetic(nat), "synthetic")
})

test_that("weighting-class adjustment preserves design totals and collapses empty classes", {
  w <- c(2, 2, 2, 4, 4, 4); r <- c(1L, 0L, 1L, 1L, 1L, 0L); cls <- c("a", "a", "a", "b", "b", "b")
  a <- class_adjust_vec(w, r, cls, min_resp = 2L, level_order = c("a", "b"))
  expect_equal(a$w, c(3, 0, 3, 6, 6, 0))
  expect_equal(sum(a$w), sum(w))
  # Class b without respondents -> merged into a, logged; totals preserved.
  r2 <- c(1L, 1L, 1L, 0L, 0L, 0L)
  a2 <- class_adjust_vec(w, r2, cls, min_resp = 2L, level_order = c("a", "b"))
  expect_equal(a2$n_collapsed, 1L); expect_equal(sum(a2$w), sum(w)); expect_true(all(a2$w[4:6] == 0))
  expect_error(collapse_groups(cls, rep(FALSE, 6), 2L), "no adjustment possible")
})

test_that("non-response adjustments give valid weights and use only frame information", {
  pop <- toy_population(); s <- toy_sample(pop)
  p <- response_propensity(pop, "MAR", 0.3)
  u <- with_seed(9, stats::setNames(stats::runif(nrow(pop)), pop$unit_id))
  obs <- make_observed(s, pop, draw_response(p, u, s$unit_id))
  N_h <- c(table(pop$diploma_code)); Fb <- rwy_bootstrap_factors(s$stratum, N_h, 10, seed = 2)
  Wd <- s$w_design * cbind(1, Fb)
  for (m in c("design", "classes", "logistic", "pscore")) {
    a <- nr_adjust(obs, Wd, m)
    expect_true(all(a$info$status == "ok"))
    expect_true(all(a$W >= 0))
    expect_true(all(a$W[obs$responded == 0L, ] == 0))
    if (m != "design") expect_true(all(a$W[obs$responded == 1L, 1] >= Wd[obs$responded == 1L, 1] - 1e-12))
  }
  expect_equal(sum(nr_adjust(obs, Wd, "classes")$W[, 1]), sum(Wd[, 1]))
  expect_error(nr_adjust(obs, Wd, "oracle")$W, NA)
  expect_identical(nr_adjust(obs, Wd, "oracle")$info$status[1], "failed")   # needs the truth explicitly
  m <- fit_response_model(obs, Wd[, 1]); expect_true(m$converged)
  expect_true(all(m$p > 0 & m$p < 1))
})

test_that("rescaled bootstrap factors are non-negative and neutral in take-all strata", {
  st <- rep(c("a", "b"), c(5, 4)); N_h <- c(a = 50, b = 4)
  F <- rwy_bootstrap_factors(st, N_h, 200, seed = 1)
  expect_true(all(F >= 0))
  expect_true(all(F[st == "b", ] == 1))
  expect_equal(mean(F[st == "a", ]), 1, tolerance = 0.05)
  expect_identical(F, rwy_bootstrap_factors(st, N_h, 200, seed = 1))
  expect_error(rwy_bootstrap_factors(c("a", "b", "b"), c(a = 5, b = 5), 2, 1), "n_h >= 2")
})

test_that("bootstrap variance agrees with the stratified SRSWOR formula", {
  pop <- toy_population(); s <- toy_sample(pop)
  obs <- make_observed(s, pop, rep(1L, nrow(s)))
  N_h <- c(table(pop$diploma_code))
  W <- s$w_design * cbind(1, rwy_bootstrap_factors(s$stratum, N_h, 3000, seed = 4))
  e <- targets_from_weights(obs, W, targets = "total_enrolled")
  vb <- replicate_variance(e[, 1], e[, -1, drop = FALSE])
  d <- obs; class(d) <- "data.frame"; d$w_final <- d$w_design
  expect_equal(unname(vb), estimate(d, "enrolled", "total")$variance, tolerance = 0.1)
})

test_that("imputation respects the logical constraints and Rubin's rules", {
  pop <- toy_population(); s <- toy_sample(pop)
  q <- item_propensity(pop, "MNAR", 0.3); rownames(q) <- pop$unit_id
  u <- with_seed(8, matrix(stats::runif(nrow(pop) * 4), nrow(pop), dimnames = list(pop$unit_id, ITEM_VARS)))
  obs <- make_observed(s, pop, rep(1L, nrow(s)), u[s$unit_id, ] < q[s$unit_id, ])
  expect_true(any(is.na(obs$women)))
  for (m in c("mean_ratio", "median_ratio", "class_ratio", "hotdeck", "abb_draw")) {
    ck <- check_imputation_constraints(impute_items(obs, obs$w_design, m))
    expect_true(all(ck), info = m)
  }
  # Observed values are never changed by imputation.
  d1 <- impute_items(obs, obs$w_design, "hotdeck")
  ok <- obs$obs_women == 1L
  expect_identical(d1$women[ok], obs$women[ok])
  rc <- rubin_combine(matrix(c(1, 2, 3), 1), matrix(c(0.5, 0.5, 0.5), 1))
  expect_equal(rc$estimate, 2); expect_equal(rc$between, 1)
  expect_equal(rc$variance, 0.5 + (1 + 1 / 3) * 1)
  expect_equal(rc$df, 2 * (1 + 1 / ((4 / 3) / 0.5))^2)
  expect_equal(rubin_combine(matrix(2, 1, 3), matrix(1, 1, 3))$df, Inf)
  expect_error(rubin_combine(matrix(1), matrix(1)), "M >= 2")
  N_h <- c(table(pop$diploma_code)); W <- s$w_design * cbind(1, rwy_bootstrap_factors(s$stratum, N_h, 10, 3))
  for (m in IMPUTATION_METHODS) {
    set.seed(1)
    e <- imputation_estimates(obs, W, m, M = 3, targets = c("women_share", "success_rate"))
    expect_true(all(is.finite(e$estimate) & e$variance > 0), info = m)
  }
})

test_that("estimators from weights match direct computations on a known population", {
  pop <- toy_population(N = 60)
  tt <- true_targets(pop)
  W <- matrix(1, nrow(pop), 1)   # census with weights 1 = population values
  e <- targets_from_weights(pop, W)
  expect_equal(unname(e[names(tt), 1]), unname(tt))
  expect_equal(unname(tt["women_share"]), sum(pop$women) / sum(pop$enrolled))
  expect_error(targets_from_weights(transform(pop, women = NA), W), "Missing value of women")
})
