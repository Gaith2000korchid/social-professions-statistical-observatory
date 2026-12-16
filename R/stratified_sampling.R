# Phase 5 - Sampling designs: SRSWOR and stratified SRSWOR with
# proportional, Neyman (optimal) or equal allocation.
#
# Output of every design: a "sample" data.frame with one row per selected unit,
# its stratum, inclusion probability `pi`, design weight `w_design = 1/pi`, and
# placeholder columns for later phases (not implemented here):
#   responded (non-response, phase 6), w_nr (non-response adjustment),
#   w_cal (calibration, phase 7). `w_final` is the weight estimators use; it
#   equals w_design until those phases set it.

#' Allocate n units to strata.
#' @param N_h named vector of stratum sizes.
#' @param method "proportional" (n_h ~ N_h), "neyman" (n_h ~ N_h * S_h),
#'   or "equal" (same n_h everywhere).
#' @param S_h stratum standard deviations of a design variable (Neyman).
#' @param min_n minimum per stratum (2 makes the variance estimable).
#' Integer allocation by the largest-remainder method, then iterative capping
#' at N_h (take-all strata) with redistribution of the surplus.
allocate <- function(N_h, n, method = c("proportional", "neyman", "equal"), S_h = NULL, min_n = 2L) {
  method <- match.arg(method)
  lo <- pmin(N_h, min_n)                       # lower bound per stratum
  if (n > sum(N_h)) stop("Sample size n = ", n, " exceeds the population size ", sum(N_h), call. = FALSE)
  if (n < sum(lo)) stop("n = ", n, " is below the minimum allocation ", sum(lo), call. = FALSE)
  score <- switch(method,
    proportional = as.numeric(N_h),
    neyman = { if (is.null(S_h) || anyNA(S_h)) stop("Neyman allocation needs S_h", call. = FALSE)
               as.numeric(N_h) * pmax(S_h, 1e-8) },
    equal = rep(1, length(N_h)))
  # Continuous allocation with bounds lo <= n_h <= N_h: strata whose ideal
  # share falls outside the bounds are fixed at the bound, the others share
  # the rest in proportion to their score (repeat until stable).
  fixed <- rep(NA_real_, length(N_h))
  repeat {
    free <- is.na(fixed)
    ideal <- (n - sum(fixed, na.rm = TRUE)) * score / sum(score[free])
    up <- free & ideal > N_h; dn <- free & ideal < lo
    if (!any(up | dn)) break
    fixed[up] <- N_h[up]; fixed[dn] <- lo[dn]
  }
  x <- ifelse(is.na(fixed), ideal, fixed)
  n_h <- round_preserve_sum(x, n)
  # Rounding repair (rarely needed): keep within bounds, total unchanged.
  for (iter in seq_len(10 * length(N_h))) {
    a <- which(n_h < lo)[1]; b <- which(n_h > N_h)[1]
    if (is.na(a) && is.na(b)) break
    if (!is.na(a)) { d <- which.max(ifelse(n_h > lo, n_h - x, -Inf)); n_h[a] <- n_h[a] + 1L; n_h[d] <- n_h[d] - 1L }
    if (!is.na(b)) { d <- which.max(ifelse(n_h < N_h, x - n_h, -Inf)); n_h[b] <- n_h[b] - 1L; n_h[d] <- n_h[d] + 1L }
  }
  stopifnot(sum(n_h) == n, all(n_h <= N_h), all(n_h >= lo))
  stats::setNames(as.integer(n_h), names(N_h))
}

new_sample <- function(frame, idx, stratum, pi, design, seed) {
  s <- frame[idx, , drop = FALSE]
  s$stratum <- stratum
  s$pi <- pi
  s$w_design <- 1 / pi
  s$responded <- NA          # phase 6: response indicator
  s$w_nr <- NA_real_         # phase 6: non-response adjustment factor
  s$w_cal <- NA_real_        # phase 7: calibrated weight
  s$w_final <- s$w_design    # weight used by the estimators
  rownames(s) <- NULL
  attr(s, "design") <- design
  attr(s, "seed") <- seed
  s
}

#' Simple random sampling without replacement. pi_k = n / N for all k.
srswor <- function(frame, n, seed) {
  N <- nrow(frame)
  if (n < 1 || n > N) stop("Invalid n for SRSWOR", call. = FALSE)
  idx <- with_seed(seed, sort(sample.int(N, n)))
  new_sample(frame, idx, stratum = "ALL", pi = rep(n / N, n),
             design = list(type = "srswor", N_h = c(ALL = N), n_h = c(ALL = n)), seed = seed)
}

#' Stratified SRSWOR: independent SRSWOR of n_h units in each stratum.
#' pi_k = n_h / N_h for k in stratum h.
stratified_srswor <- function(frame, strata_var, n_h, seed, allocation = NA_character_) {
  st <- frame[[strata_var]]
  N_h <- table(st); N_h <- stats::setNames(as.integer(N_h), names(N_h))
  if (!setequal(names(n_h), names(N_h))) stop("n_h must name every stratum", call. = FALSE)
  n_h <- n_h[names(N_h)]
  if (any(n_h > N_h) || any(n_h < 1)) stop("Impossible allocation: need 1 <= n_h <= N_h", call. = FALSE)
  idx <- with_seed(seed, unlist(lapply(names(N_h), function(h) {
    pool <- which(st == h)
    pool[sort(sample.int(length(pool), n_h[[h]]))]
  })))
  new_sample(frame, idx, stratum = st[idx], pi = unname((n_h / N_h)[st[idx]]),
             design = list(type = "stratified_srswor", strata_var = strata_var, allocation = allocation,
                           N_h = N_h, n_h = n_h), seed = seed)
}

#' Table of stratum sizes, allocations and inclusion probabilities.
design_table <- function(s) {
  d <- attr(s, "design")
  data.frame(design = d$type, allocation = if (is.null(d$allocation)) NA else d$allocation,
             stratum = names(d$N_h), N_h = unname(d$N_h), n_h = unname(d$n_h[names(d$N_h)]),
             pi_h = unname(d$n_h[names(d$N_h)] / d$N_h), weight_h = unname(d$N_h / d$n_h[names(d$N_h)]),
             take_all = unname(d$n_h[names(d$N_h)] == d$N_h), stringsAsFactors = FALSE)
}

#' Design checks on a drawn sample.
check_sample <- function(s, frame) {
  d <- attr(s, "design")
  chk <- function(id, ok, detail) data.frame(check = id, status = ifelse(isTRUE(ok), "pass", "fail"),
                                             detail = detail, stringsAsFactors = FALSE)
  tab_n <- table(s$stratum)
  rbind(
    chk("unique_units", !anyDuplicated(s$unit_id), "no unit selected twice"),
    chk("units_in_frame", all(s$unit_id %in% frame$unit_id), "every sampled unit exists in the frame"),
    chk("pi_in_0_1", all(s$pi > 0 & s$pi <= 1), "0 < pi <= 1"),
    chk("weight_is_inverse_pi", all(abs(s$w_design * s$pi - 1) < 1e-12), "w_design = 1/pi"),
    chk("stratum_sizes", all(tab_n[names(d$n_h)] == d$n_h), "realised n_h = planned n_h"),
    chk("no_impossible_stratum", all(d$n_h <= d$N_h & d$n_h >= 1), "1 <= n_h <= N_h"),
    chk("weights_sum_to_N_h", all(abs(tapply(s$w_design, s$stratum, sum)[names(d$N_h)] - d$N_h) < 1e-8),
        "sum of design weights in stratum = N_h"),
    chk("sum_pi_equals_n", abs(sum(tapply(s$pi, s$stratum, function(p) p[1]) [names(d$N_h)] * d$N_h) - nrow(s)) < 1e-8,
        "sum over the population of pi_k = n"))
}
