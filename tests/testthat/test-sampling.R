# Small known population for exact (enumeration) checks.
toy <- data.frame(unit_id = sprintf("SYN-U%04d", 1:8), stratum = rep(c("a", "b"), c(5, 3)),
                  y = c(3, 7, 1, 9, 5, 20, 24, 31), z = c(0, 1, 0, 1, 1, 0, 1, 1),
                  stringsAsFactors = FALSE)

sample_from_idx <- function(frame, idx, n_h, N_h) {
  s <- frame[idx, ]
  s$pi <- unname((n_h / N_h)[s$stratum]); s$w_design <- 1 / s$pi; s$w_final <- s$w_design
  attr(s, "design") <- list(type = "stratified_srswor", N_h = N_h, n_h = n_h)
  s
}

test_that("round_preserve_sum keeps the total", {
  expect_equal(sum(round_preserve_sum(c(1.4, 2.4, 3.2), 7)), 7)
  expect_equal(round_preserve_sum(c(0.5, 0.5, 2), 3), c(1L, 0L, 2L))
})

test_that("allocations respect n, bounds and minima", {
  N_h <- c(a = 100, b = 50, c = 5, d = 2)
  for (m in c("proportional", "equal")) {
    n_h <- allocate(N_h, 40, m)
    expect_equal(sum(n_h), 40); expect_true(all(n_h <= N_h)); expect_true(all(n_h >= pmin(N_h, 2)))
  }
  expect_equal(allocate(N_h, 40, "equal")[["d"]], 2L)                   # capped at N_h
  ney <- allocate(N_h, 40, "neyman", S_h = c(1, 10, 1, 1))
  expect_gt(ney[["b"]], allocate(N_h, 40, "proportional")[["b"]])      # high variance -> more units
  expect_error(allocate(N_h, 200, "proportional"), "exceeds")
  expect_error(allocate(N_h, 5, "proportional"), "minimum")
  expect_error(allocate(N_h, 40, "neyman"), "S_h")
})

test_that("HT total is exactly unbiased and the variance formula is exact (enumeration)", {
  N_h <- c(a = 5, b = 3); n_h <- c(a = 2, b = 2)
  ia <- utils::combn(which(toy$stratum == "a"), 2, simplify = FALSE)
  ib <- utils::combn(which(toy$stratum == "b"), 2, simplify = FALSE)
  est <- c(); vest <- c(); hajek_p <- c()
  for (a in ia) for (b in ib) {
    s <- sample_from_idx(toy, c(a, b), n_h, N_h)
    e <- estimate(s, "y", "total"); est <- c(est, e$estimate); vest <- c(vest, e$variance)
    hajek_p <- c(hajek_p, estimate(s, "z", "proportion")$estimate)
  }
  # All 10 x 3 = 30 samples are equally likely.
  expect_equal(length(est), 30)
  expect_equal(mean(est), sum(toy$y))                                  # E(t_HT) = t_y
  exact_var <- mean((est - sum(toy$y))^2)
  expect_equal(mean(vest), exact_var)                                  # E(v) = V for stratified SRSWOR
  # With stratum weights summing to N_h, the Hajek proportion is unbiased too.
  expect_equal(mean(hajek_p), mean(toy$z))
})

test_that("SRSWOR: inclusion probabilities, weights and reproducibility", {
  s1 <- srswor(toy, 4, seed = 7); s2 <- srswor(toy, 4, seed = 7); s3 <- srswor(toy, 4, seed = 8)
  expect_identical(s1, s2)
  expect_false(identical(s1$unit_id, s3$unit_id) && identical(s1, s3))
  expect_true(all(s1$pi == 0.5)); expect_true(all(s1$w_design == 2))
  expect_true(all(check_sample(s1, toy)$status == "pass"))
  expect_true(all(c("responded", "w_nr", "w_cal", "w_final") %in% names(s1)))   # phases 6-7 placeholders
  expect_equal(s1$w_final, s1$w_design)
})

test_that("stratified SRSWOR: checks pass, impossible strata are refused", {
  s <- stratified_srswor(toy, "stratum", c(a = 2, b = 3), seed = 1, allocation = "test")
  ck <- check_sample(s, toy)
  expect_true(all(ck$status == "pass"))
  dt <- design_table(s)
  expect_equal(dt$pi_h, c(0.4, 1)); expect_true(dt$take_all[dt$stratum == "b"])
  expect_error(stratified_srswor(toy, "stratum", c(a = 6, b = 1), seed = 1), "Impossible")
  expect_error(stratified_srswor(toy, "stratum", c(a = 2), seed = 1), "every stratum")
  # The RNG state of the caller is left unchanged.
  set.seed(42); before <- .Random.seed
  invisible(stratified_srswor(toy, "stratum", c(a = 2, b = 2), seed = 3))
  expect_identical(.Random.seed, before)
})

test_that("variance is zero in take-all strata and NA when n_h = 1", {
  s <- sample_from_idx(toy, which(toy$stratum == "b"), c(b = 3), c(b = 3))
  expect_equal(estimate(s, "y", "total")$variance, 0)
  s1 <- sample_from_idx(toy, c(1, 6, 7), c(a = 1, b = 2), c(a = 5, b = 3))
  expect_true(is.na(estimate(s1, "y", "total")$variance))
})

test_that("synthetic population matches its published targets and is reproducible", {
  skip_if_no_data(processed_available(), "processed data not built")
  p <- load_processed()
  params <- population_parameters(p$nat, p$reg, p$series)
  pop <- generate_population(params, seed = 1)
  expect_true(all(check_population(pop, params)$status == "pass"))
  expect_equal(nrow(pop), 1112L)
  expect_equal(sum(pop$enrolled), 57190)
  expect_identical(pop, generate_population(params, seed = 1))
  expect_false(identical(pop$enrolled, generate_population(params, seed = 2)$enrolled))
  # Suppressed national cells are not used: their diploma falls back to the pooled rate.
  r <- params$rates$definitive_interruption_propensity
  expect_true(any(grepl("suppressed", r$source)))
})
