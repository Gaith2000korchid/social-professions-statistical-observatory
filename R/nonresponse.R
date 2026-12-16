# Phase 6 - Simulated unit and item non-response on the SYNTHETIC population.
#
# Three roles are kept apart:
#   1. the SAMPLING FRAME (`make_frame()`): variables known for every unit
#      before the survey (identifiers, region, diploma, size class and last
#      year's enrolment). Sampling, non-response adjustment and calibration
#      only ever see frame variables for non-respondents;
#   2. the OBSERVED DATA (`make_observed()`): frame variables + design weights
#      for every sampled unit, survey values for respondents only, NA for
#      non-respondents and for masked items. It never contains response
#      propensities nor any masked value;
#   3. the TRUTH (the full synthetic population): only the simulator (to draw
#      response) and the evaluator (to compute bias, RMSE, coverage) use it.
#
# The synthetic population object is never modified: every function returns
# new objects. These functions refuse any input that is not flagged as
# synthetic: they must never be applied to real DREES tables, and in
# particular never to cells protected by statistical confidentiality ("s.").
#
# Response model (unit i, mechanism m, target non-response rate tau):
#   logit P(R_i = 1) = alpha + eta_i(m)
#   MCAR: eta_i = 0
#   MAR : eta_i = b_size * z(log(1 + enrolled_prev_i)) + b_drom * DROM_i
#         (frame variables only)
#   MNAR: eta_i = MAR terms + b_growth * z(log((1 + enrolled_i) / (1 + enrolled_prev_i)))
#                 + b_interr * z(interruptions_i / enrolled_i)
#                 + b_women * z(women_i / enrolled_i)
#         (depends on current values of variables of interest, unobserved
#          for non-respondents)
#   z() standardises over the population; alpha solves
#   mean_U P(R_i = 1) = 1 - tau (uniroot), so tau is the expected population
#   non-response rate. Responses are drawn as R_i = 1{U_i < p_i} with uniform
#   U_i common to all mechanisms and rates of one replicate (paired design;
#   respondent sets are nested across rates for a given mechanism).
#
# Item non-response (among unit respondents, items of ITEM_VARS):
#   logit P(item observed) = alpha_j + eta_ij, rate tau_item
#   MCAR: 0; MAR: b_size_item * z(log(1 + enrolled_prev));
#   MNAR: b_item * z(own rate y_ij / parent_ij) (units with high rates hide them).

FRAME_VARS <- c("unit_id", "establishment_id", "region", "region_group", "drom", "diploma_code",
                "size_class", "enrolled_prev", "enrolled_prev_mid", "enrolled_prev_low")
SURVEY_VARS <- c("enrolled", "enrolled_year1", "women", "interruptions_definitive",
                 "candidates", "graduates", "is_private")
ITEM_VARS <- c("enrolled_year1", "women", "interruptions_definitive", "graduates")
ITEM_PARENT <- c(enrolled_year1 = "enrolled", women = "enrolled",
                 interruptions_definitive = "enrolled", graduates = "candidates")

#' Default parameters of the response models (documented in docs/methodology.md).
nonresponse_parameters <- function() {
  list(b_size = 0.8, b_drom = -0.8,
       b_growth = 1.0, b_interr = -0.7, b_women = 0.5,
       item_rate = 0.15, b_size_item = -0.6, b_item_mnar = 1.0)
}

#' A priori grouping of regions for margins and regional estimates
#' (each group has at least ~40 programmes in the frame).
region_groups <- function() {
  c("84" = "84", "27" = "24_27", "53" = "52_53", "24" = "24_27", "94" = "93_94", "44" = "44",
    "32" = "32", "11" = "11", "28" = "28", "75" = "75", "76" = "76", "52" = "52_53",
    "93" = "93_94", "01" = "DROM", "02" = "DROM", "03" = "DROM", "04" = "DROM", "06" = "DROM")
}

assert_synthetic <- function(pop) {
  if (is.null(pop$synthetic) || is.null(pop$unit_id) || !isTRUE(all(pop$synthetic)) ||
      !all(grepl("^SYN-U", pop$unit_id)))
    stop("Non-response simulation and imputation are restricted to the synthetic population: ",
         "they must never be applied to real DREES data, nor to cells under statistical confidentiality.",
         call. = FALSE)
  invisible(TRUE)
}

#' Sampling frame: auxiliary information known before the survey, for all units.
make_frame <- function(pop) {
  assert_synthetic(pop)
  f <- pop
  f$region_group <- unname(region_groups()[f$region])
  f$drom <- as.integer(f$region %in% c("01", "02", "03", "04", "06"))
  for (a in c("enrolled_prev_mid", "enrolled_prev_low")) if (is.null(f[[a]])) f[[a]] <- NA_integer_
  out <- f[, FRAME_VARS]
  attr(out, "role") <- "frame"
  out
}

zstd <- function(x) { s <- stats::sd(x); if (!is.finite(s) || s == 0) x * 0 else (x - mean(x)) / s }
safe_rate <- function(y, parent) ifelse(parent > 0, y / pmax(parent, 1), 0)

#' Intercept giving a mean propensity equal to `target`.
solve_intercept <- function(eta, target) {
  if (target <= 0 || target >= 1) stop("Target response rate must lie in (0, 1)", call. = FALSE)
  f <- function(a) mean(stats::plogis(a + eta)) - target
  stats::uniroot(f, c(-30, 30), tol = 1e-10)$root
}

#' True unit response propensities for the whole population (simulator only).
response_propensity <- function(pop, mechanism = c("MCAR", "MAR", "MNAR"), rate, par = nonresponse_parameters()) {
  mechanism <- match.arg(mechanism)
  assert_synthetic(pop)
  drom <- as.integer(pop$region %in% c("01", "02", "03", "04", "06"))
  eta <- switch(mechanism,
    MCAR = rep(0, nrow(pop)),
    MAR = par$b_size * zstd(log1p(pop$enrolled_prev)) + par$b_drom * drom,
    MNAR = par$b_size * zstd(log1p(pop$enrolled_prev)) + par$b_drom * drom +
      par$b_growth * zstd(log((1 + pop$enrolled) / (1 + pop$enrolled_prev))) +
      par$b_interr * zstd(safe_rate(pop$interruptions_definitive, pop$enrolled)) +
      par$b_women * zstd(safe_rate(pop$women, pop$enrolled)))
  a <- solve_intercept(eta, 1 - rate)
  p <- stats::plogis(a + eta)
  stats::setNames(p, pop$unit_id)
}

#' Item response propensities (one column per item), for the whole population.
item_propensity <- function(pop, mechanism = c("MCAR", "MAR", "MNAR"), rate = nonresponse_parameters()$item_rate,
                            par = nonresponse_parameters()) {
  mechanism <- match.arg(mechanism)
  assert_synthetic(pop)
  sapply(ITEM_VARS, function(v) {
    eta <- switch(mechanism,
      MCAR = rep(0, nrow(pop)),
      MAR = par$b_size_item * zstd(log1p(pop$enrolled_prev)),
      MNAR = -par$b_item_mnar * zstd(safe_rate(pop[[v]], pop[[ITEM_PARENT[[v]]]])))
    stats::plogis(solve_intercept(eta, 1 - rate) + eta)
  })
}

#' Draw response indicators for sampled units from common uniforms.
#' @param p named propensities (names = unit_id); @param u named uniforms.
draw_response <- function(p, u, unit_ids) {
  if (any(!is.finite(p)) || any(p < 0 | p > 1)) stop("Invalid response probabilities", call. = FALSE)
  as.integer(u[unit_ids] < p[unit_ids])
}

#' Observed data for a sample: survey values for respondents, NA otherwise.
#' @param s sample of frame rows (from stratified_srswor(make_frame(pop), ...)).
#' @param pop the synthetic truth (read-only).
#' @param responded 0/1 per sampled unit.
#' @param item_observed optional logical matrix (rows = sampled units, cols = ITEM_VARS).
make_observed <- function(s, pop, responded, item_observed = NULL) {
  assert_synthetic(pop)
  if (any(names(s) %in% SURVEY_VARS)) stop("The sample must be drawn from the frame, not the population", call. = FALSE)
  stopifnot(length(responded) == nrow(s), all(responded %in% c(0L, 1L)))
  truth <- pop[match(s$unit_id, pop$unit_id), SURVEY_VARS]
  stopifnot(!anyNA(truth$enrolled))
  obs <- s
  obs$responded <- as.integer(responded)
  for (v in SURVEY_VARS) obs[[v]] <- ifelse(obs$responded == 1L, truth[[v]], NA)
  for (v in ITEM_VARS) {
    ok <- obs$responded == 1L
    if (!is.null(item_observed)) ok <- ok & item_observed[, v]
    obs[[paste0("obs_", v)]] <- as.integer(ok)
    obs[[v]][!ok] <- NA
  }
  attributes(obs)[c("design", "seed")] <- attributes(s)[c("design", "seed")]
  class(obs) <- c("spso_observed", "data.frame")
  assert_no_leak(obs)
  obs
}

#' Guard: no value of a survey variable for a non-respondent or a masked item,
#' and no response propensity in the observed data.
assert_no_leak <- function(obs) {
  if (!inherits(obs, "spso_observed")) stop("Not an observed-data object", call. = FALSE)
  nr <- obs$responded == 0L
  for (v in SURVEY_VARS) if (any(!is.na(obs[[v]][nr]))) stop("Leak: ", v, " visible for a non-respondent", call. = FALSE)
  for (v in ITEM_VARS) if (any(!is.na(obs[[v]][obs[[paste0("obs_", v)]] == 0L])))
    stop("Leak: masked item ", v, " is visible", call. = FALSE)
  if (any(grepl("propens|^p_true|^u_", names(obs)))) stop("Leak: response propensities in observed data", call. = FALSE)
  invisible(TRUE)
}

#' Response rates by group, observed (sample) and expected (population).
response_rates_by_group <- function(obs, p_true_sample, group) {
  g <- obs[[group]]
  data.frame(group_var = group, group = sort(unique(g)),
             n_sampled = as.vector(table(g)[sort(unique(g))]),
             n_respondents = as.vector(tapply(obs$responded, g, sum)[sort(unique(g))]),
             response_rate = as.vector(tapply(obs$responded, g, mean)[sort(unique(g))]),
             weighted_response_rate = as.vector((tapply(obs$responded * obs$w_design, g, sum) /
                                                   tapply(obs$w_design, g, sum))[sort(unique(g))]),
             mean_true_propensity = as.vector(tapply(p_true_sample, g, mean)[sort(unique(g))]),
             stringsAsFactors = FALSE)
}
