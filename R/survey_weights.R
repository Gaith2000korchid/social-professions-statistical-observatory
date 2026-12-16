# Phase 5 - Weighted estimators for (stratified) SRSWOR samples.
#
# All estimators read the weight column `w_final` (= w_design until the
# non-response and calibration phases set it), so later phases only have to
# update that column. Variance formulas below are those of stratified SRSWOR
# with design weights; they are not valid for calibrated or non-response
# adjusted weights (phases 6-7 will need their own variance estimators).
#
# Notation: stratum h, N_h units, n_h sampled, pi_k = n_h / N_h, w_k = 1/pi_k.
#   Horvitz-Thompson total   t_HT = sum_s w_k y_k
#   Variance (stratified SRSWOR)
#     V(t_HT) = sum_h N_h^2 (1 - f_h) S2_yh / n_h,   f_h = n_h / N_h
#     estimated with the sample variance s2_yh in place of S2_yh.
#   HT mean (N known)        ybar_HT = t_HT / N
#   Hajek mean               ybar_H  = sum_s w_k y_k / sum_s w_k
#   Ratio (e.g. share of women among students) R = t_y / t_x, linearised
#     variance with z_k = (y_k - R x_k) / t_x.
#   Proportion of units with a property = Hajek mean of a 0/1 variable.

ht_total <- function(y, w) sum(w * y)

#' Variance of a linear statistic sum_s w_k z_k under stratified SRSWOR.
strat_var_total <- function(z, stratum, N_h, n_h) {
  v <- 0
  for (h in names(N_h)) {
    zh <- z[stratum == h]
    if (n_h[[h]] >= N_h[[h]]) next                 # take-all stratum: no sampling variance
    if (length(zh) < 2) return(NA_real_)           # not estimable with n_h = 1
    v <- v + N_h[[h]]^2 * (1 - n_h[[h]] / N_h[[h]]) * stats::var(zh) / n_h[[h]]
  }
  v
}

#' Estimate a total, a mean (HT and Hajek), a ratio or a proportion.
#' @param s sample from srswor() / stratified_srswor().
#' @param y name of the variable of interest.
#' @param type "total", "mean_ht", "mean_hajek", "ratio" (needs `x`), "proportion".
#' @param x denominator variable for ratios.
#' @param N population size (known for HT mean).
estimate <- function(s, y, type = c("total", "mean_ht", "mean_hajek", "ratio", "proportion"),
                     x = NULL, N = sum(attr(s, "design")$N_h), level = 0.95) {
  type <- match.arg(type)
  d <- attr(s, "design"); w <- s$w_final; yy <- s[[y]]
  st <- s$stratum
  if (type == "proportion" && !all(yy %in% c(0, 1))) stop("Proportion needs a 0/1 variable", call. = FALSE)
  res <- switch(type,
    total = list(est = ht_total(yy, w), z = yy, scale = 1),
    mean_ht = list(est = ht_total(yy, w) / N, z = yy, scale = 1 / N),
    mean_hajek = , proportion = {
      m <- sum(w * yy) / sum(w)
      list(est = m, z = (yy - m), scale = 1 / sum(w))
    },
    ratio = {
      xx <- s[[x]]; tx <- ht_total(xx, w); r <- ht_total(yy, w) / tx
      list(est = r, z = (yy - r * xx), scale = 1 / tx)
    })
  v <- strat_var_total(res$z, st, d$N_h, d$n_h) * res$scale^2
  q <- stats::qnorm(1 - (1 - level) / 2)
  data.frame(variable = y, type = type, estimate = res$est, variance = v, se = sqrt(v),
             ci_low = res$est - q * sqrt(v), ci_high = res$est + q * sqrt(v),
             n = nrow(s), weight_used = "w_final", stringsAsFactors = FALSE)
}

#' Population ("true") value of the same parameter, for evaluation.
true_value <- function(pop, y, type, x = NULL) {
  switch(type,
    total = sum(pop[[y]]),
    mean_ht = , mean_hajek = , proportion = mean(pop[[y]]),
    ratio = sum(pop[[y]]) / sum(pop[[x]]))
}

#' Weighted estimate by domain (e.g. per region), Hajek mean or HT total.
#' Domain estimation without variance here (domain sizes are random).
estimate_by_domain <- function(s, y, domain, type = c("total", "mean_hajek")) {
  type <- match.arg(type)
  sp <- split(seq_len(nrow(s)), s[[domain]])
  data.frame(domain = names(sp), type = type,
             estimate = vapply(sp, function(i) {
               if (type == "total") sum(s$w_final[i] * s[[y]][i])
               else sum(s$w_final[i] * s[[y]][i]) / sum(s$w_final[i])
             }, numeric(1)),
             n = lengths(sp), stringsAsFactors = FALSE, row.names = NULL)
}
