# Phase 7 - Calibration of the non-response adjusted weights (synthetic data).
#
# Weight chain (respondents):
#   w_design_i = 1 / pi_i                       stratified SRSWOR by diploma
#   w_nr_i     = w_design_i * a_i               non-response adjustment (R/nonresponse_adjustment.R)
#   g_i        = w_final_i / w_nr_i             calibration factor
#   w_final_i  = w_nr_i * g_i                   so that sum_r w_final_i x_i = t_x (known totals)
# Calibration (Deville & Sarndal 1992) minimises sum_r w_nr_i G(w_i / w_nr_i)
# under sum_r w_i x_i = t_x; w_i = w_nr_i F(x_i' lambda) with
#   linear  F(u) = 1 + u                 (GREG; weights may become negative)
#   raking  F(u) = exp(u)                (multiplicative; = IPF for categorical margins)
#   logit   F(u) bounded in [L, U]       (g_i in [L, U])
# Post-stratification = linear calibration on one categorical variable.
#
# MARGINS: only auxiliary information known for the whole population BEFORE
# the survey (sampling frame): number of programmes per region group and per
# diploma, and last year's enrolment (three versions with decreasing
# correlation with the current enrolment, for sensitivity). In one variant
# the legal status is assumed known in the frame (consistent with the v2
# population where every establishment has one status); the private share is
# then a margin and is not evaluated as a target for that variant.
# Variables of interest of the current survey (current enrolment, women,
# graduates, ...) are NEVER used as margins: margin_spec() refuses them.
#
# Libraries: survey (calibrate / rake / postStratify on a replicate-weight
# design, so every bootstrap replicate is calibrated again) and icarus
# (cross-check of the calibrated weights). A manual Newton implementation of
# the three distance functions is kept as a fallback and compared with both.

#' Calibration specifications: variables and distance function.
calibration_specs <- function() {
  list(
    poststrat = list(cat = "dip", num = character(), calfun = "poststrat"),
    raking = list(cat = c("rg", "dip"), num = character(), calfun = "raking"),
    linear = list(cat = c("rg", "dip"), num = "enrolled_prev", calfun = "linear"),
    logit = list(cat = c("rg", "dip"), num = "enrolled_prev", calfun = "logit", bounds = c(0.4, 2.5)),
    linear_aux_mid = list(cat = c("rg", "dip"), num = "enrolled_prev_mid", calfun = "linear"),
    linear_aux_low = list(cat = c("rg", "dip"), num = "enrolled_prev_low", calfun = "linear"),
    linear_status_known = list(cat = c("rg", "dip"), num = c("enrolled_prev", "is_private"),
                               calfun = "linear", status_known = TRUE))
}

#' Guard against margins built from variables of interest.
margin_spec <- function(spec) {
  allowed <- c("rg", "dip", "enrolled_prev", "enrolled_prev_mid", "enrolled_prev_low",
               if (isTRUE(spec$status_known)) "is_private")
  vars <- c(spec$cat, spec$num)
  bad <- setdiff(vars, allowed)
  if (length(bad)) stop("Margin(s) not allowed (not known before the survey): ", paste(bad, collapse = ", "),
                        call. = FALSE)
  if (any(vars %in% setdiff(SURVEY_VARS, if (isTRUE(spec$status_known)) "is_private")))
    stop("A variable of interest cannot be a calibration margin", call. = FALSE)
  spec
}

region_group_order <- function() c("11", "24_27", "28", "32", "44", "52_53", "75", "76", "84", "93_94", "DROM")

#' Collapsed calibration groups for one sample: region groups and diplomas with
#' fewer than `min_resp` respondents are merged with a neighbour.
calibration_groups <- function(obs, min_resp = 3L) {
  ok <- obs$responded == 1L
  rg <- collapse_groups(obs$region_group, ok, min_resp, region_group_order())
  dp <- collapse_groups(obs$diploma_code, ok, min_resp, imputation_class_order())
  list(rg_map = stats::setNames(rg$group, obs$region_group), dip_map = stats::setNames(dp$group, obs$diploma_code),
       log = c(rg$log, dp$log))
}

apply_map <- function(x, map) {
  m <- map[!duplicated(names(map))]
  ifelse(x %in% names(m), unname(m[x]), x)
}

#' Population totals of the calibration variables (frame only; plus the legal
#' status in the status-known variant, passed explicitly as `status_frame`).
known_totals <- function(frame, spec, groups, status_frame = NULL) {
  margin_spec(spec)
  f <- data.frame(rg = apply_map(frame$region_group, groups$rg_map),
                  dip = apply_map(frame$diploma_code, groups$dip_map), stringsAsFactors = FALSE)
  for (v in setdiff(spec$num, "is_private")) f[[v]] <- frame[[v]]
  if ("is_private" %in% spec$num) {
    if (is.null(status_frame)) stop("status-known variant needs the frame legal status", call. = FALSE)
    f$is_private <- status_frame
  }
  f
}

#' Model matrix with fixed factor levels shared by sample and population.
cal_matrix <- function(d, spec, levels) {
  X <- matrix(1, nrow(d), 1, dimnames = list(NULL, "(Intercept)"))
  for (v in spec$cat) {
    lv <- levels[[v]][-1]
    X <- cbind(X, sapply(lv, function(l) as.numeric(d[[v]] == l)))
    colnames(X)[(ncol(X) - length(lv) + 1):ncol(X)] <- paste0(v, lv)
  }
  for (v in spec$num) { X <- cbind(X, as.numeric(d[[v]])); colnames(X)[ncol(X)] <- v }
  X
}

#' Manual calibration (Newton-Raphson on the Lagrange multipliers).
manual_calibration <- function(X, d, totals, calfun = c("linear", "raking", "logit"),
                               bounds = c(0.4, 2.5), maxit = 100, tol = 1e-10) {
  calfun <- match.arg(calfun)
  L <- bounds[1]; U <- bounds[2]; A <- (U - L) / ((1 - L) * (U - 1))
  Fn <- switch(calfun, linear = function(u) 1 + u, raking = function(u) exp(u),
               logit = function(u) (L * (U - 1) + U * (1 - L) * exp(A * u)) / ((U - 1) + (1 - L) * exp(A * u)))
  dF <- switch(calfun, linear = function(u) rep(1, length(u)), raking = function(u) exp(u),
               logit = function(u) { e <- exp(A * u); A * (U - L) * (U - 1) * (1 - L) * e / ((U - 1) + (1 - L) * e)^2 })
  lam <- rep(0, ncol(X)); lam_ok <- lam; conv <- FALSE
  for (it in seq_len(maxit)) {
    u <- drop(X %*% lam)
    res <- totals - drop(crossprod(X, d * Fn(u)))
    if (any(!is.finite(res))) { lam <- lam_ok; break }
    lam_ok <- lam
    if (max(abs(res) / pmax(abs(totals), 1)) < tol) { conv <- TRUE; break }
    H <- crossprod(X, X * (d * dF(u)))
    step <- tryCatch(solve(H, res), error = function(e) NULL)
    if (is.null(step) || any(!is.finite(step))) break
    lam <- lam + step
  }
  u <- drop(X %*% lam)
  list(w = d * Fn(u), converged = conv, iterations = it, lambda = lam)
}

#' Calibrate the respondents' weights with the survey package.
#' @param dr respondents (observed data with calibration columns rg, dip, ...).
#' @param Wr n_r x K non-response adjusted weights (column 1 = point weights).
#' @param pop_f frame-level data with the same columns (population).
#' @return list(W = n_r x K calibrated weights or NULL, status, message, residuals)
#' rep_tol: relative margin residual above which a bootstrap replicate is
#' counted as not calibrated (IPF and Newton stop on their own criteria;
#' residuals of converged replicates are < 1e-5, those of failed bounded
#' calibrations > 2e-3 in the experiment).
calibrate_survey <- function(dr, Wr, pop_f, spec, rep_tol = 1e-4) {
  margin_spec(spec)
  if (!requireNamespace("survey", quietly = TRUE)) stop("package survey not available", call. = FALSE)
  K <- ncol(Wr)
  lv <- lapply(stats::setNames(spec$cat, spec$cat), function(v) sort(unique(pop_f[[v]])))
  for (v in spec$cat) if (!all(lv[[v]] %in% dr[[v]])) stop("Calibration category without respondents: ", v, call. = FALSE)
  for (v in spec$cat) { dr[[v]] <- factor(dr[[v]], levels = lv[[v]]); pop_f[[v]] <- factor(pop_f[[v]], levels = lv[[v]]) }
  des <- survey::svrepdesign(data = dr, weights = Wr[, 1], repweights = Wr[, -1, drop = FALSE],
                             type = "other", scale = 1 / (K - 1), rscales = 1, mse = TRUE,
                             combined.weights = TRUE)
  warn <- character()
  cal <- withCallingHandlers({
    if (spec$calfun == "poststrat") {
      pt <- as.data.frame(table(dip = pop_f$dip)); names(pt) <- c("dip", "Freq")
      survey::postStratify(des, ~dip, pt)
    } else if (spec$calfun == "raking") {
      survey::rake(des, list(~rg, ~dip),
                   list(stats::setNames(as.data.frame(table(pop_f$rg)), c("rg", "Freq")),
                        stats::setNames(as.data.frame(table(pop_f$dip)), c("dip", "Freq"))),
                   control = list(maxit = 2000, epsilon = 1e-12, verbose = FALSE))
    } else {
      fml <- stats::as.formula(paste("~", paste(c(spec$cat, spec$num), collapse = " + ")))
      tot <- colSums(stats::model.matrix(fml, pop_f))
      survey::calibrate(des, fml, population = tot, calfun = spec$calfun,
                        bounds = if (is.null(spec$bounds)) c(-Inf, Inf) else spec$bounds,
                        maxit = 100, epsilon = 1e-9, compress = FALSE)
    }
  }, warning = function(cond) { warn <<- c(warn, conditionMessage(cond)); invokeRestart("muffleWarning") })
  w <- stats::weights(cal, "sampling")
  Wrep <- stats::weights(cal, "analysis")
  W <- cbind(w, as.matrix(Wrep))
  X <- cal_matrix(dr, spec, lapply(lv, as.character))
  Xp <- cal_matrix(pop_f, spec, lapply(lv, as.character))
  tx <- colSums(Xp)
  rel_res <- function(wk) max(abs(drop(crossprod(X, wk)) - tx) / pmax(abs(tx), 1))
  res_main <- rel_res(W[, 1]); res_rep <- apply(W[, -1, drop = FALSE], 2, rel_res)
  list(W = unname(W), warnings = paste(unique(warn), collapse = "; "),
       margin_rel_residual = res_main, margin_rel_residual_rep_max = max(res_rep),
       n_rep_margin_fail = sum(res_rep > rep_tol), X = X, totals = tx,
       residuals = drop(crossprod(X, W[, 1])) - tx)
}

#' icarus cross-check of the point calibrated weights (categorical margins in
#' alphabetical modality order, numeric margins with 0 modalities).
calibrate_icarus <- function(dr, w_nr, pop_f, spec) {
  if (!requireNamespace("icarus", quietly = TRUE)) stop("package icarus not available", call. = FALSE)
  meth <- switch(spec$calfun, poststrat = "linear", raking = "raking", linear = "linear", logit = "logit")
  dd <- dr; dd$w_nr_ <- w_nr
  rows <- list()
  for (v in spec$cat) {
    lv <- sort(unique(as.character(pop_f[[v]])))
    dd[[v]] <- as.character(dd[[v]])
    rows[[v]] <- c(v, length(lv), as.vector(table(factor(pop_f[[v]], levels = lv))))
  }
  for (v in spec$num) rows[[v]] <- c(v, 0, sum(pop_f[[v]]))
  width <- max(lengths(rows))
  mm <- do.call(rbind, lapply(rows, function(r) c(r, rep(NA, width - length(r)))))
  out <- utils::capture.output(w <- icarus::calibration(
    data = dd, marginMatrix = mm, colWeights = "w_nr_", method = meth,
    bounds = if (meth == "logit") spec$bounds else NULL, pct = FALSE, description = FALSE,
    popTotal = nrow(pop_f), calibTolerance = 1e-8))
  as.numeric(w)
}


#' Calibration stress tests: incompatible margins, absent category, negative
#' weights, cells without respondents, non-convergence. Returns one row per
#' case with what was detected. Nothing is dropped silently. Deterministic.
calibration_edge_cases <- function() {
  d <- data.frame(g = rep(c("a", "b"), each = 20), h = rep(c("a", "b"), times = 20), x = rep(1:20, 2))
  w0 <- rep(5, nrow(d))
  X <- cbind(1, gb = d$g == "b", x = d$x)
  row <- function(case, outcome, detected, detail) data.frame(case = case, outcome = outcome,
    detected = detected, detail = detail, stringsAsFactors = FALSE)
  out <- list()
  # 1. Margins incompatible with each other: two partitions with different totals.
  Xr <- cbind(ga = d$g == "a", gb = d$g == "b", ha = d$h == "a", hb = d$h == "b")
  m1 <- manual_calibration(Xr, w0, c(100, 100, 120, 90), "raking", maxit = 50)
  out[[1]] <- row("incompatible margins (partitions summing to 200 and 210)",
                  ifelse(m1$converged, "converged", "not converged"), !m1$converged,
                  sprintf("max abs residual %.2f", max(abs(drop(crossprod(Xr, m1$w)) - c(100, 100, 120, 90)))))
  # 2. Bounds too tight for the margins (logit g in [0.9, 1.1], x total +50 %).
  t2 <- c(200, 100, 1575)
  m2 <- manual_calibration(X, w0, t2, "logit", bounds = c(0.9, 1.1), maxit = 50)
  out[[2]] <- row("margins unreachable within the bounds (logit [0.9, 1.1])",
                  ifelse(m2$converged, "converged", "not converged"), !m2$converged,
                  sprintf("max abs residual %.1f", max(abs(drop(crossprod(X, m2$w)) - t2))))
  # 3. Category absent among respondents -> collapsed with a neighbour (logged).
  r3 <- collapse_groups(c(rep("a", 5), rep("b", 3)), c(rep(TRUE, 5), rep(FALSE, 3)), 3L, c("a", "b"))$log
  out[[3]] <- row("category without respondents", "collapsed with neighbour", length(r3) == 1, paste(r3, collapse = ";"))
  # 4. Negative weights: linear calibration towards an extreme total of x.
  t4 <- c(200, 100, 3600)
  m4 <- manual_calibration(X, w0, t4, "linear")
  out[[4]] <- row("negative weights (linear calibration, extreme total)",
                  ifelse(any(m4$w < 0), "negative weights", "none"), any(m4$w < 0),
                  sprintf("%d negative weights, min %.2f", sum(m4$w < 0), min(m4$w)))
  # 5. No respondent at all -> explicit error.
  r5 <- tryCatch(collapse_groups(c("a", "b"), c(FALSE, FALSE), 3L), error = function(e) conditionMessage(e))
  out[[5]] <- row("no respondents at all", "error raised", is.character(r5), as.character(r5))
  # 6. Non-convergence reported by survey::calibrate (same infeasible logit case).
  if (requireNamespace("survey", quietly = TRUE)) {
    des <- survey::svydesign(ids = ~1, weights = ~w, data = transform(d, w = w0))
    r6 <- tryCatch({ survey::calibrate(des, ~g + x, population = c(`(Intercept)` = 200, gb = 100, x = 1575),
                                       calfun = "logit", bounds = c(0.9, 1.1), maxit = 50); "no error" },
                   error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w))
    out[[6]] <- row("survey::calibrate logit, unreachable margins", "condition raised", r6 != "no error", r6)
  }
  do.call(rbind, out)
}
