# Phase 6 - Imputation of item non-response (synthetic data only).
#
# Items: enrolled_year1, women, interruptions_definitive (parent: enrolled)
# and graduates (parent: candidates). Parents are never missing for unit
# respondents in this simulation. Every imputed count satisfies
# 0 <= y <= parent, hence women <= enrolled, enrolled_year1 <= enrolled and
# graduates <= candidates hold after imputation (checked by
# check_imputation_constraints()).
#
# Methods (rate r = item / parent; donors = unit respondents with the item):
#   cc          complete cases WITH reweighting: for each target the units
#               missing the item are dropped and the design weights of the
#               others are adjusted within diploma classes (weighting-class
#               adjustment for item non-response)
#   cc_unadjusted complete cases WITHOUT reweighting: units missing the item
#               are dropped and the others keep their design weights (ratios
#               are still estimable; totals of the item would be biased down)
#   mean_ratio  y = round(r_w * parent), r_w = sum w y / sum w parent over
#               all donors (ratio form of mean imputation, adapted to counts
#               bounded by their parent)
#   median_ratio y = round(med_w(r) * parent), weighted median of donor rates
#   class_ratio as mean_ratio within imputation classes (diploma, collapsed
#               to neighbouring diplomas when < 3 donors)
#   hotdeck     random hot-deck within imputation classes: donor drawn with
#               probability proportional to its weight; the donor's RATE is
#               transferred: y = round(r_donor * parent)
#   mi_abb      multiple imputation (M draws) by the approximate Bayesian
#               bootstrap (Rubin & Schenker 1986) within classes: donors are
#               resampled with replacement, then each recipient draws a donor
#               from the resampled pool and y ~ Binomial(parent, r_donor)
#               (stochastic integer imputation). Combined by Rubin's rules.
# Non-integer values: deterministic methods give r * parent, which is rounded
# to the nearest integer and then bounded to [0, parent]; mi_abb draws
# integers directly. Rounding changes totals by at most 0.5 per imputed unit.
#
# Variance: single imputations are treated with a bootstrap that RE-IMPUTES in
# every replicate (Shao & Sitter 1996), using the rescaled bootstrap weights of
# R/replication.R. The "naive" variance (imputed values treated as observed)
# is reported only as a diagnostic: it is known to be too small.
# mice could not be used: the package installs but cannot load on this
# Windows machine (vctrs.dll blocked by Smart App Control), see
# docs/limitations.md.

IMPUTATION_METHODS <- c("cc_unadjusted", "cc", "mean_ratio", "median_ratio", "class_ratio", "hotdeck", "mi_abb")

imputation_class_order <- function() {
  dr <- diploma_order()
  dr[order(diploma_family(dr), match(dr, dr))]
}

weighted_median <- function(x, w) {
  o <- order(x); x <- x[o]; w <- w[o]
  x[which(cumsum(w) >= sum(w) / 2)[1]]
}

#' Impute every item of one data set with one weight vector.
#' @param d observed data restricted to unit respondents (class spso_observed rows).
impute_items <- function(d, w, method = c("mean_ratio", "median_ratio", "class_ratio", "hotdeck", "abb_draw"),
                         min_donors = 3L) {
  method <- match.arg(method)
  out <- d
  for (v in ITEM_VARS) {
    P <- d[[ITEM_PARENT[[v]]]]
    don <- d[[paste0("obs_", v)]] == 1L
    rec <- which(!don)
    if (!length(rec)) next
    rate <- ifelse(P > 0, d[[v]] / pmax(P, 1), NA)
    okd <- don & w > 0 & P > 0
    if (sum(okd) < 1) stop("No donor for item ", v, call. = FALSE)
    imp <- switch(method,
      mean_ratio = sum(w[okd] * d[[v]][okd]) / sum(w[okd] * P[okd]) * P[rec],
      median_ratio = weighted_median(rate[okd], w[okd]) * P[rec],
      class_ratio = , hotdeck = , abb_draw = {
        cg <- collapse_groups(d$diploma_code, okd, min_donors, imputation_class_order())$group
        vals <- numeric(length(rec))
        for (g in unique(cg[rec])) {
          rg <- rec[cg[rec] == g]; dg <- which(okd & cg == g)
          vals[match(rg, rec)] <- switch(method,
            class_ratio = sum(w[dg] * d[[v]][dg]) / sum(w[dg] * P[dg]) * P[rg],
            hotdeck = rate[dg[sample.int(length(dg), length(rg), replace = TRUE, prob = w[dg])]] * P[rg],
            abb_draw = {
              pool <- dg[sample.int(length(dg), length(dg), replace = TRUE)]
              r_don <- rate[pool[sample.int(length(pool), length(rg), replace = TRUE)]]
              stats::rbinom(length(rg), P[rg], r_don)
            })
        }
        vals
      })
    out[[v]][rec] <- as.integer(pmin(pmax(round(imp), 0), P[rec]))
  }
  out
}

#' Constraint check after imputation.
check_imputation_constraints <- function(d) {
  ok <- function(x) isTRUE(all(x, na.rm = FALSE))
  c(women_le_enrolled = ok(d$women <= d$enrolled),
    year1_le_enrolled = ok(d$enrolled_year1 <= d$enrolled),
    interruptions_le_enrolled = ok(d$interruptions_definitive <= d$enrolled),
    graduates_le_candidates = ok(d$graduates <= d$candidates),
    non_negative_integers = ok(unlist(lapply(ITEM_VARS, function(v) d[[v]] >= 0 & d[[v]] == round(d[[v]])))),
    no_missing = !anyNA(d[, ITEM_VARS]))
}

#' Rubin's rules. q, u: k x M matrices of point estimates and within-imputation
#' variances. T = Ubar + (1 + 1/M) B; df = (M - 1) (1 + 1/r)^2 with
#' r = (1 + 1/M) B / Ubar (Rubin 1987); df = Inf when B = 0.
rubin_combine <- function(q, u) {
  q <- as.matrix(q); u <- as.matrix(u); M <- ncol(q)
  if (M < 2) stop("Rubin's rules need M >= 2 imputations", call. = FALSE)
  qbar <- rowMeans(q); ubar <- rowMeans(u); b <- apply(q, 1, stats::var)
  r <- (1 + 1 / M) * b / ubar
  list(estimate = qbar, within = ubar, between = b, variance = ubar + (1 + 1 / M) * b,
       df = ifelse(b > 0, (M - 1) * (1 + 1 / r)^2, Inf), fmi_approx = r / (1 + r))
}

#' Item of interest for each target (the item that may be missing).
target_item <- function(target) {
  td <- target_definitions()
  num <- td$num[match(target, td$target)]
  ifelse(num %in% ITEM_VARS, num, NA_character_)
}

#' Estimates under one imputation method for unit respondents d with weights W
#' (n_r x K, column 1 = point weights, others = replicates).
#' Returns estimate, valid variance and (single imputation) naive variance.
imputation_estimates <- function(d, W, method, M = 10L, targets = NULL) {
  W <- as.matrix(W); K <- ncol(W)
  td <- target_definitions(); if (!is.null(targets)) td <- td[td$target %in% targets, ]
  tg <- td$target
  if (method %in% c("cc", "cc_unadjusted")) {
    est <- matrix(NA_real_, length(tg), K, dimnames = list(tg, NULL))
    for (t in tg) {
      it <- target_item(t)
      Wt <- if (is.na(it)) W else if (method == "cc_unadjusted") W * (d[[paste0("obs_", it)]] == 1L) else
        apply(W, 2, function(w) class_adjust_vec(w, d[[paste0("obs_", it)]], d$diploma_code, 3L, imputation_class_order())$w)
      dd <- d; if (!is.na(it)) dd[[it]][is.na(dd[[it]])] <- 0
      est[t, ] <- targets_from_weights(dd, Wt, targets = t)[t, ]
    }
    v <- replicate_variance(est[, 1], est[, -1, drop = FALSE])
    return(data.frame(target = tg, estimate = est[, 1], variance = v, variance_naive = NA_real_,
                      df = Inf, stringsAsFactors = FALSE))
  }
  if (method == "mi_abb") {
    q <- u <- matrix(NA_real_, length(tg), M, dimnames = list(tg, NULL))
    for (m in seq_len(M)) {
      dm <- impute_items(d, W[, 1], "abb_draw")
      e <- targets_from_weights(dm, W, targets = tg)
      q[, m] <- e[, 1]; u[, m] <- replicate_variance(e[, 1], e[, -1, drop = FALSE])
    }
    rc <- rubin_combine(q, u)
    return(data.frame(target = tg, estimate = rc$estimate, variance = rc$variance, variance_naive = rc$within,
                      df = rc$df, stringsAsFactors = FALSE))
  }
  # Single imputation: re-impute in every replicate.
  d1 <- impute_items(d, W[, 1], method)
  e_fixed <- targets_from_weights(d1, W, targets = tg)
  est_rep <- vapply(seq_len(K)[-1], function(k) {
    dk <- impute_items(d, W[, k], method)
    targets_from_weights(dk, W[, k, drop = FALSE], targets = tg)[, 1]
  }, numeric(length(tg)))
  est_rep <- matrix(est_rep, nrow = length(tg))
  data.frame(target = tg, estimate = e_fixed[, 1],
             variance = replicate_variance(e_fixed[, 1], est_rep),
             variance_naive = replicate_variance(e_fixed[, 1], e_fixed[, -1, drop = FALSE]),
             df = Inf, stringsAsFactors = FALSE)
}
