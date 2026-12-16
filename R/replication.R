# Phases 6-7 - Replication variance and estimators computed from weight matrices.
#
# Rescaled bootstrap (Rao & Wu 1988; Rao, Wu & Yue 1992) for stratified SRSWOR
# with a finite-population correction:
#   in stratum h draw m_h = n_h - 1 units with replacement (r_i = number of
#   draws of unit i), lambda_h = sqrt(m_h (1 - f_h) / (n_h - 1)) = sqrt(1 - f_h),
#   replicate weight w_i^(b) = w_i * (1 - lambda_h + lambda_h * (n_h / m_h) * r_i).
#   The factor is >= 0 since lambda_h <= 1. Take-all strata (f_h = 1) get
#   lambda_h = 0 (no sampling variance). Strata with n_h = 1 are not supported.
#   V_boot(theta) = (1 / B) sum_b (theta^(b) - theta)^2   (mse form)
# Replicates are drawn on the FULL sample (respondents and non-respondents);
# every weighting step that follows (non-response adjustment, calibration,
# imputation) is re-run on each replicate, so the variance reflects them.
# A naive i.i.d. bootstrap of the respondents is never used.

#' Rescaled bootstrap replicate factors (n x B) for a stratified sample.
rwy_bootstrap_factors <- function(stratum, N_h, B, seed) {
  n <- length(stratum)
  F <- matrix(1, n, B)
  with_seed(seed, {
    for (h in sort(unique(stratum))) {
      i <- which(stratum == h); nh <- length(i)
      if (nh < 2) stop("Rescaled bootstrap needs n_h >= 2 (stratum ", h, ")", call. = FALSE)
      f <- nh / N_h[[h]]; mh <- nh - 1
      lam <- sqrt(mh * (1 - f) / (nh - 1))
      for (b in seq_len(B)) {
        r <- tabulate(sample.int(nh, mh, replace = TRUE), nbins = nh)
        F[i, b] <- 1 - lam + lam * (nh / mh) * r
      }
    }
  })
  F
}

#' Target definitions: totals, ratios of totals, Hajek proportions.
#' Each target is computed from weighted totals so that point estimates and
#' replicates use one code path.
TARGET_DEFINITIONS <- data.frame(
  target = c("total_enrolled", "women_share", "private_share", "success_rate",
             "interruption_rate", "year1_share"),
  type = c("total", "ratio", "proportion", "ratio", "ratio", "ratio"),
  num = c("enrolled", "women", "is_private", "graduates", "interruptions_definitive", "enrolled_year1"),
  den = c(NA, "enrolled", NA, "candidates", "enrolled", "enrolled"),
  stringsAsFactors = FALSE)
target_definitions <- function() TARGET_DEFINITIONS

#' Population values of the targets (evaluator only).
true_targets <- function(pop, groups = NULL) {
  td <- target_definitions()
  v <- vapply(seq_len(nrow(td)), function(k) {
    switch(td$type[k], total = sum(pop[[td$num[k]]]),
           ratio = sum(pop[[td$num[k]]]) / sum(pop[[td$den[k]]]),
           proportion = mean(pop[[td$num[k]]]))
  }, numeric(1))
  out <- stats::setNames(v, td$target)
  if (!is.null(groups)) {
    rt <- tapply(pop$enrolled, groups, sum)
    out <- c(out, stats::setNames(as.vector(rt), paste0("enrolled_rg_", names(rt))))
  }
  out
}

#' Targets from a weight vector or a weight matrix (columns = replicates).
#' Units with a zero weight in every column do not need values. Item values
#' must be complete for units with positive weight (imputed or respondents).
#' @param d data with the survey variables; @param W n x K weights.
targets_from_weights <- function(d, W, groups = NULL, targets = NULL) {
  W <- as.matrix(W)
  td <- target_definitions()
  if (!is.null(targets)) td <- td[td$target %in% targets, ]
  vars <- unique(stats::na.omit(c(td$num, td$den)))
  Y <- as.matrix(d[, vars, drop = FALSE]); Y[is.na(Y)] <- 0
  used <- rowSums(W != 0) > 0
  for (v in vars) if (anyNA(d[[v]][used])) stop("Missing value of ", v, " for a unit with positive weight", call. = FALSE)
  T <- crossprod(Y, W)                      # vars x K weighted totals
  sw <- colSums(W)
  res <- lapply(seq_len(nrow(td)), function(k) {
    switch(td$type[k], total = T[td$num[k], ], ratio = T[td$num[k], ] / T[td$den[k], ],
           proportion = T[td$num[k], ] / sw)
  })
  out <- do.call(rbind, res); rownames(out) <- td$target
  if (!is.null(groups)) {
    # A factor keeps all its levels: a region group without any respondent gets
    # an explicit estimate (0) instead of a missing row.
    gf <- if (is.factor(groups)) groups else factor(groups)
    G <- stats::model.matrix(~ 0 + gf)
    colnames(G) <- paste0("enrolled_rg_", levels(gf))
    RG <- crossprod(G * ifelse(is.na(d$enrolled), 0, d$enrolled), W)
    out <- rbind(out, RG)
  }
  out
}

#' Point estimate and replicate variance (mse form, scale 1/B).
replicate_variance <- function(theta, theta_rep) {
  B <- ncol(theta_rep)
  v <- rowSums((theta_rep - theta)^2) / B
  v[!is.finite(v)] <- NA
  v
}

#' Naive estimator: respondents treated as a simple random sample of the
#' population (unweighted), with the SRS linearised variance
#'   V(mean_z) = (1 - n_r / N) s2_z / n_r.
naive_estimates <- function(d, N, groups = NULL) {
  td <- target_definitions()
  nr <- nrow(d); f <- nr / N
  est <- se <- numeric(nrow(td)); names(est) <- names(se) <- td$target
  for (k in seq_len(nrow(td))) {
    y <- d[[td$num[k]]]
    if (td$type[k] == "total") { est[k] <- N * mean(y); z <- N * y }
    else if (td$type[k] == "proportion") { est[k] <- mean(y); z <- y }
    else { x <- d[[td$den[k]]]; r <- sum(y) / sum(x); est[k] <- r; z <- (y - r * x) / mean(x) }
    se[k] <- sqrt((1 - f) * stats::var(z) / nr)
  }
  if (!is.null(groups)) {
    lv <- if (is.factor(groups)) levels(groups) else sort(unique(groups))
    for (g in lv) {
      yg <- N * d$enrolled * (as.character(groups) == g)
      est[paste0("enrolled_rg_", g)] <- mean(yg); se[paste0("enrolled_rg_", g)] <- sqrt((1 - f) * stats::var(yg) / nr)
    }
  }
  list(estimate = est, se = se)
}

#' Weight diagnostics. Kish's design effect due to unequal weights:
#'   deff_w = n sum(w^2) / (sum w)^2 = 1 + CV^2 (CV with divisor n);
#'   n_eff = (sum w)^2 / sum(w^2).
#' This is NOT the total design effect (which also depends on clustering,
#' stratification and the correlation between weights and y).
#' Pass the weights of the units that carry the estimate (respondents) and,
#' optionally, the weights they started from (`w_ref`) for the g-factors.
weight_diagnostics <- function(w, w_ref = NULL, extreme_ratio = 3.5) {
  n <- length(w)
  cv <- sqrt(mean((w - mean(w))^2)) / mean(w)
  g <- if (!is.null(w_ref)) w / w_ref else rep(NA_real_, n)
  q <- stats::quantile(w, c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99), names = FALSE)
  data.frame(n = n, sum_w = sum(w), min_w = min(w), q01 = q[1], q05 = q[2], q25 = q[3], median_w = q[4],
             q75 = q[5], q95 = q[6], q99 = q[7], max_w = max(w), mean_w = mean(w), cv_w = cv,
             n_eff = sum(w)^2 / sum(w^2), deff_kish = 1 + cv^2,
             n_negative = sum(w < 0), n_extreme = sum(w > extreme_ratio * stats::median(w)),
             g_min = suppressWarnings(min(g)), g_max = suppressWarnings(max(g)), stringsAsFactors = FALSE)
}
