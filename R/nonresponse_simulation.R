# Phases 6-7 - One Monte Carlo replicate of the non-response / imputation /
# calibration experiment on the synthetic population.
#
# Paired design: within a replicate, every method sees the same sample, the
# same response indicators (common uniforms, see R/nonresponse.R) and the
# same bootstrap replicate factors. The truth is used only (i) to draw
# responses, (ii) by the oracle benchmark and (iii) by the evaluator
# (summaries are computed later from the returned estimates).

#' Context shared by all replicates (built once).
nr_context <- function(pop, n = 300L, B = 50L, rates = c(0.10, 0.25, 0.40),
                       mechanisms = c("MCAR", "MAR", "MNAR"), M = 10L,
                       seeds = list(sample = 600000L, unif = 700000L, boot = 800000L, impute = 900000L)) {
  assert_synthetic(pop)
  frame <- make_frame(pop)
  N_h <- table(frame$diploma_code); N_h <- stats::setNames(as.integer(N_h), names(N_h))
  n_h <- allocate(N_h, n, "proportional")
  p_unit <- list(); p_item <- list()
  for (m in mechanisms) for (t in rates) {
    k <- paste(m, t, sep = "_")
    p_unit[[k]] <- response_propensity(pop, m, t)
    p_item[[k]] <- item_propensity(pop, m, t); rownames(p_item[[k]]) <- pop$unit_id
  }
  list(pop = pop, frame = frame, N = nrow(pop), N_h = N_h, n_h = n_h, B = B, M = M, rates = rates,
       mechanisms = mechanisms, p_unit = p_unit, p_item = p_item, seeds = seeds,
       truth = true_targets(pop, groups = frame$region_group))
}

#' Region groups as a factor with every level, so empty groups stay visible.
rg_factor <- function(x) factor(x, levels = region_group_order())

nr_methods <- function() c("naive", "design", "classes", "logistic", "pscore", "oracle")
#' Targets of the item-imputation experiment (total_enrolled is never missing:
#' it is kept as a control, identical across methods).
imputation_targets <- function() c("women_share", "success_rate", "interruption_rate", "year1_share", "total_enrolled")
cal_methods <- function() names(calibration_specs())

#' Long data frame of estimates for one method.
est_rows <- function(r, scenario, method, family, est, se, df = Inf, status = "ok", message = "") {
  data.frame(replicate = r, scenario = scenario, method = method, family = family, target = names(est),
             estimate = unname(est), se = unname(se), df = df, status = status, message = message,
             stringsAsFactors = FALSE)
}

fail_rows <- function(r, scenario, method, family, targets, msg) {
  est_rows(r, scenario, method, family, stats::setNames(rep(NA_real_, length(targets)), targets),
           rep(NA_real_, length(targets)), Inf, "failed", msg)
}

#' Run one replicate. Returns list(estimates, weights, imputation, rates).
nr_replicate <- function(r, ctx, do_unit = TRUE, do_item = TRUE) {
  pop <- ctx$pop; frame <- ctx$frame
  s <- stratified_srswor(frame, "diploma_code", ctx$n_h, seed = ctx$seeds$sample + r, allocation = "proportional")
  n <- nrow(s)
  u <- with_seed(ctx$seeds$unif + r, stats::setNames(stats::runif(ctx$N), pop$unit_id))
  u_item <- with_seed(ctx$seeds$unif + 50000L + r,
                      matrix(stats::runif(ctx$N * length(ITEM_VARS)), ctx$N, dimnames = list(pop$unit_id, ITEM_VARS)))
  Fb <- rwy_bootstrap_factors(s$stratum, ctx$N_h, ctx$B, seed = ctx$seeds$boot + r)
  Wd <- s$w_design * cbind(1, Fb)
  tnames <- names(ctx$truth)
  est <- list(); wts <- list(); rr <- list()

  # Reference: full response, design weights.
  obs_full <- make_observed(s, pop, rep(1L, n))
  e <- targets_from_weights(obs_full, Wd, groups = rg_factor(obs_full$region_group))
  est[[length(est) + 1]] <- est_rows(r, "FULL_RESPONSE", "full_response", "reference", e[, 1],
                                     sqrt(replicate_variance(e[, 1], e[, -1, drop = FALSE])))

  if (do_unit) for (k in names(ctx$p_unit)) {
    resp <- draw_response(ctx$p_unit[[k]], u, s$unit_id)
    obs <- make_observed(s, pop, resp)
    rr[[k]] <- data.frame(replicate = r, scenario = k, n_sampled = n, n_respondents = sum(resp),
                          response_rate = mean(resp), stringsAsFactors = FALSE)
    rs <- which(resp == 1L)
    # Naive: respondents as an unweighted simple random sample.
    ne <- tryCatch(naive_estimates(obs[rs, ], ctx$N, groups = rg_factor(obs$region_group[rs])), error = function(e) e)
    est[[length(est) + 1]] <- if (inherits(ne, "error")) fail_rows(r, k, "naive", "nonresponse", tnames, conditionMessage(ne)) else
      est_rows(r, k, "naive", "nonresponse", ne$estimate[tnames], ne$se[tnames])
    Wnr_classes <- NULL
    for (m in setdiff(nr_methods(), "naive")) {
      a <- tryCatch(nr_adjust(obs, Wd, m, p_oracle = if (m == "oracle") ctx$p_unit[[k]][s$unit_id] else NULL),
                    error = function(e) e)
      if (inherits(a, "error") || a$info$status[1] != "ok") {
        msg <- if (inherits(a, "error")) conditionMessage(a) else a$info$message[1]
        est[[length(est) + 1]] <- fail_rows(r, k, m, "nonresponse", tnames, msg); next
      }
      okc <- a$info$status == "ok"
      e <- targets_from_weights(obs, a$W[, okc, drop = FALSE], groups = rg_factor(obs$region_group))
      est[[length(est) + 1]] <- est_rows(r, k, m, ifelse(m == "oracle", "oracle", "nonresponse"), e[, 1],
                                         sqrt(replicate_variance(e[, 1], e[, -1, drop = FALSE])),
                                         message = if (any(!okc)) paste(sum(!okc), "replicate(s) failed") else "")
      wd <- weight_diagnostics(a$W[rs, 1], w_ref = Wd[rs, 1])
      wts[[length(wts) + 1]] <- cbind(data.frame(replicate = r, scenario = k, method = m, stringsAsFactors = FALSE), wd,
        data.frame(converged = a$info$converged[1], separation = a$info$separation[1], n_floor = a$info$n_floor[1],
                   n_collapsed = a$info$n_collapsed[1], n_failed_replicates = sum(!okc),
                   margin_rel_residual = NA_real_, n_rep_margin_fail = NA_integer_, warnings = a$info$message[1],
                   stringsAsFactors = FALSE))
      if (m == "classes") Wnr_classes <- a$W
    }
    # Calibration, starting from the response-class adjusted weights.
    if (!is.null(Wnr_classes)) {
      grp <- tryCatch(calibration_groups(obs), error = function(e) e)
      for (cm in cal_methods()) {
        spec <- calibration_specs()[[cm]]
        res <- tryCatch({
          if (inherits(grp, "error")) stop(conditionMessage(grp))
          dr <- obs[rs, ]
          dr$rg <- apply_map(dr$region_group, grp$rg_map); dr$dip <- apply_map(dr$diploma_code, grp$dip_map)
          if (isTRUE(spec$status_known)) dr$is_private <- pop$is_private[match(dr$unit_id, pop$unit_id)]
          pf <- known_totals(frame, spec, grp, status_frame = if (isTRUE(spec$status_known)) pop$is_private)
          okc <- !is.na(Wnr_classes[1, ])
          cal <- calibrate_survey(dr, Wnr_classes[rs, okc, drop = FALSE], pf, spec)
          if (cal$margin_rel_residual > 1e-6) stop("margins not reached (max relative residual ",
                                                   signif(cal$margin_rel_residual, 3), ")")
          list(dr = dr, cal = cal)
        }, error = function(e) e)
        if (inherits(res, "error")) {
          est[[length(est) + 1]] <- fail_rows(r, k, cm, "calibration", tnames, conditionMessage(res))
          wts[[length(wts) + 1]] <- data.frame(replicate = r, scenario = k, method = cm, n = NA, status = "failed",
                                               warnings = conditionMessage(res), stringsAsFactors = FALSE)
          next
        }
        e <- targets_from_weights(res$dr, res$cal$W, groups = rg_factor(res$dr$region_group))
        e_se <- sqrt(replicate_variance(e[, 1], e[, -1, drop = FALSE]))
        if (isTRUE(spec$status_known)) e_se["private_share"] <- NA   # calibrated margin, not a target
        msg <- res$cal$warnings
        if (res$cal$n_rep_margin_fail > 0) {
          # Some bootstrap replicates could not be calibrated: their weights do
          # not meet the margins, so no valid replicate variance is available.
          e_se[] <- NA
          msg <- paste0("no variance: ", res$cal$n_rep_margin_fail, " replicate calibration(s) did not converge")
        }
        est[[length(est) + 1]] <- est_rows(r, k, cm, "calibration", e[, 1], e_se, message = msg)
        wd <- weight_diagnostics(res$cal$W[, 1], w_ref = Wnr_classes[rs, 1])
        wts[[length(wts) + 1]] <- cbind(data.frame(replicate = r, scenario = k, method = cm, stringsAsFactors = FALSE), wd,
          data.frame(converged = TRUE, separation = NA, n_floor = NA, n_collapsed = length(grp$log),
                     n_failed_replicates = 0L, margin_rel_residual = res$cal$margin_rel_residual,
                     margin_rel_residual_rep_max = res$cal$margin_rel_residual_rep_max,
                     n_rep_margin_fail = res$cal$n_rep_margin_fail, warnings = res$cal$warnings,
                     stringsAsFactors = FALSE))
      }
    }
  }

  imp <- list()
  if (do_item) {
    itg <- imputation_targets()
    for (k in names(ctx$p_item)) {
      obs_i <- make_observed(s, pop, rep(1L, n), item_observed = u_item[s$unit_id, ] < ctx$p_item[[k]][s$unit_id, ])
      for (m in IMPUTATION_METHODS) {
        set.seed(ctx$seeds$impute + r)
        ie <- tryCatch(imputation_estimates(obs_i, Wd, m, M = ctx$M, targets = itg), error = function(e) e)
        if (inherits(ie, "error")) {
          imp[[length(imp) + 1]] <- data.frame(replicate = r, scenario = k, method = m, target = itg, estimate = NA,
            se = NA, se_naive = NA, df = NA, status = "failed", message = conditionMessage(ie), stringsAsFactors = FALSE)
          next
        }
        imp[[length(imp) + 1]] <- data.frame(replicate = r, scenario = k, method = m, target = ie$target,
          estimate = ie$estimate, se = sqrt(ie$variance), se_naive = sqrt(ie$variance_naive), df = ie$df,
          status = "ok", message = "", stringsAsFactors = FALSE)
      }
      if (r <= 1) {   # constraint check on one completed data set per scenario
        for (m in c("mean_ratio", "median_ratio", "class_ratio", "hotdeck", "abb_draw")) {
          ck <- check_imputation_constraints(impute_items(obs_i, Wd[, 1], m))
          if (!all(ck)) stop("Imputation constraint violated: ", m, " ", paste(names(ck)[!ck], collapse = ","))
        }
      }
    }
  }
  fill <- function(l) if (length(l)) do.call(rbind_fill, l) else NULL
  list(estimates = fill(est), weights = fill(wts), imputation = fill(imp), response = fill(rr))
}

#' rbind for data frames with differing columns (missing columns -> NA).
rbind_fill <- function(...) {
  l <- list(...)
  cols <- unique(unlist(lapply(l, names)))
  do.call(rbind, lapply(l, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] }))
}

#' Monte Carlo summary of estimates against the truth.
mc_summary <- function(est, truth, by = c("scenario", "method", "family", "target"), level = 0.95) {
  est$truth <- unname(truth[est$target])
  key <- interaction(est[, by], drop = TRUE, sep = "|")
  out <- lapply(split(est, key), function(d) {
    ok <- d$status == "ok" & is.finite(d$estimate)
    x <- d$estimate[ok]; tv <- d$truth[1]; R <- length(x)
    q <- ifelse(is.finite(d$df[ok]), stats::qt(1 - (1 - level) / 2, pmax(d$df[ok], 1)), stats::qnorm(1 - (1 - level) / 2))
    cov_ok <- ok & is.finite(d$se)
    cover <- if (any(cov_ok)) mean(abs(d$estimate[cov_ok] - tv) <= q[cov_ok[ok]] * d$se[cov_ok]) else NA
    bias <- mean(x) - tv
    data.frame(d[1, by, drop = FALSE], truth = tv, n_replicates = nrow(d), n_success = R, n_failed = nrow(d) - R,
               mean_estimate = mean(x), bias = bias, relative_bias_pct = 100 * bias / tv,
               empirical_variance = stats::var(x), rmse = sqrt(mean((x - tv)^2)),
               relative_rmse_pct = 100 * sqrt(mean((x - tv)^2)) / abs(tv),
               mc_se_bias = stats::sd(x) / sqrt(R), mean_estimated_variance = mean(d$se[cov_ok]^2),
               variance_ratio = mean(d$se[cov_ok]^2) / stats::var(x),
               coverage = cover, mc_se_coverage = if (is.na(cover)) NA else sqrt(cover * (1 - cover) / sum(cov_ok)),
               n_with_variance = sum(cov_ok), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out); rownames(out) <- NULL
  out
}
