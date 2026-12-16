# Phases 6-7 - Non-response, imputation, non-response weighting and
# calibration: Monte Carlo experiment on the FULLY SYNTHETIC population (v2).
# Nothing here describes real schools; nothing here is applied to real DREES
# tables (and in particular never to cells under statistical confidentiality).
#
# Writes:
#   data/synthetic/synthetic_population_v2.csv      population v2 (v1 file untouched)
#   data/synthetic/population_v2_parameters.json
#   results/tables/population_versions.csv          v1 vs v2: status coherence, auxiliaries
#   results/tables/nonresponse_scenarios.csv        mechanisms, parameters, realised rates
#   results/tables/imputation_comparison.csv        item non-response: imputation methods
#   results/tables/calibration_diagnostics.csv      margins, convergence, g-factors
#   results/tables/calibration_crosscheck.csv       survey vs icarus vs manual weights
#   results/tables/calibration_stress_tests.csv     incompatible margins, empty cells, ...
#   results/tables/weights_summary.csv              weight distributions by method
#   results/tables/regional_estimation_comparison.csv
#   results/metrics/monte_carlo_nonresponse.csv     naive / design / NR adjustment / oracle
#   results/metrics/monte_carlo_calibration.csv     post-stratification, raking, calibration
#   results/metrics/mc_nonresponse_replicates.rds   replicate-level results (not versioned)
#   results/figures/F14-F21 (PNG + CSV of the plotted data)
# Usage (project root): Rscript scripts/run_nonresponse_calibration.R
#   SPSO_FAST=1 for a quick run (20 replicates, 20 bootstrap replicates, M = 5).
#     FAST outputs go to results/fast/ (tables, metrics, figures) and are
#     labelled "FAST - not for reporting": they can never overwrite or be
#     mistaken for the definitive results.
#   SPSO_SUMMARY_ONLY=1 recomputes every summary, table and figure from the
#     stored replicate-level file without re-running the Monte Carlo (the
#     stored settings must match the requested mode).

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()
suppressPackageStartupMessages(library(survey))
stopifnot(requireNamespace("icarus", quietly = TRUE))

FAST <- identical(Sys.getenv("SPSO_FAST"), "1")
SUMMARY_ONLY <- identical(Sys.getenv("SPSO_SUMMARY_ONLY"), "1")
SEED_POP <- 20261216L
N_SAMPLE <- 300L
R_MC <- if (FAST) 20L else 500L
B_BOOT <- if (FAST) 20L else 50L
M_MI <- if (FAST) 5L else 10L
N_WORKERS <- max(1L, min(11L, parallel::detectCores() - 1L))
RUN_LABEL <- if (FAST) sprintf("FAST - not for reporting (R = %d, B = %d, M = %d)", R_MC, B_BOOT, M_MI) else
  sprintf("definitive (R = %d, B = %d, M = %d)", R_MC, B_BOOT, M_MI)
t_start <- Sys.time()
if (FAST) {
  tdir <- proj_path("results", "fast", "tables"); mdir <- proj_path("results", "fast", "metrics")
  fdir <- proj_path("results", "fast", "figures")
} else {
  tdir <- proj_path("results", "tables"); mdir <- proj_path("results", "metrics"); fdir <- proj_path("results", "figures")
}
for (d in c(tdir, mdir, fdir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
out_csv <- function(d, file) { d$run <- RUN_LABEL; write_csv_utf8(d, file) }
fig <- function(name, data, draw, ...) { data$run <- RUN_LABEL; save_figure(name, data, draw, ..., dir = fdir) }
# --- Populations (A2, A3) --------------------------------------------------------
p <- load_processed()
params <- population_parameters(p$nat, p$reg, p$series)
pop_v1 <- generate_population(params, seed = SEED_POP)
pop <- generate_population(params, seed = SEED_POP, version = "v2")
stopifnot(identical(pop, generate_population(params, seed = SEED_POP, version = "v2")))
pchk <- check_population(pop, params)
if (any(pchk$status != "pass")) stop("Population v2 checks failed")
sdir <- proj_path("data", "synthetic")
write_csv_utf8(pop, file.path(sdir, "synthetic_population_v2.csv"))
jsonlite::write_json(list(
  note = "Fully synthetic population v2 (single legal status per establishment). Not real schools.",
  seed = SEED_POP, rng = "Mersenne-Twister/Inversion/Rejection", n_units = nrow(pop),
  n_establishments = length(unique(pop$establishment_id)), design_settings = params$design,
  nonresponse_parameters = nonresponse_parameters(), region_groups = as.list(region_groups())),
  file.path(sdir, "population_v2_parameters.json"), auto_unbox = TRUE, pretty = TRUE, digits = 8)

coh <- rbind(cbind(version = "v1", establishment_status_coherence(pop_v1)),
             cbind(version = "v2", establishment_status_coherence(pop)))
auxc <- rbind(cbind(version = "v1", auxiliary_correlations(pop_v1)), cbind(version = "v2", auxiliary_correlations(pop)))
popv <- merge(coh, auxc, by = "version")
popv$checks_passed <- ifelse(popv$version == "v1", sum(check_population(pop_v1, params)$status == "pass"),
                             sum(pchk$status == "pass"))
popv$checks_total <- nrow(pchk)
out_csv(popv, file.path(tdir, "population_versions.csv"))

# --- Context and Monte Carlo ------------------------------------------------------
ctx <- nr_context(pop, n = N_SAMPLE, B = B_BOOT, M = M_MI)
truth <- ctx$truth
rds_file <- file.path(mdir, "mc_nonresponse_replicates.rds")
settings <- list(R = R_MC, B = B_BOOT, M = M_MI, n = N_SAMPLE, fast = FAST)

if (SUMMARY_ONLY) {
  stored <- readRDS(rds_file)
  if (!identical(stored$settings, settings)) stop("Stored replicate file does not match the requested mode")
  cat("Summary only, from", rds_file, "(", RUN_LABEL, ")\n")
  est <- stored$estimates; wts <- stored$weights; imp <- stored$imputation; rsp <- stored$response
  rep_errors <- stored$errors
} else {
  cat("Monte Carlo:", R_MC, "replicates x", length(ctx$p_unit), "unit scenarios +", length(ctx$p_item),
      "item scenarios; B =", B_BOOT, "; workers =", N_WORKERS, "-", RUN_LABEL, "\n")
  run_one <- function(r) tryCatch(nr_replicate(r, ctx),
                                  error = function(e) list(error = data.frame(replicate = r, message = conditionMessage(e))))
  if (N_WORKERS > 1) {
    cl <- parallel::makeCluster(N_WORKERS)
    parallel::clusterCall(cl, function(lp, wd) {
      .libPaths(lp); setwd(wd)
      source("R/paths.R"); source(proj_path("R", "io.R")); load_project_functions()
      suppressPackageStartupMessages(library(survey)); NULL
    }, .libPaths(), proj_path())
    parallel::clusterExport(cl, "ctx", envir = environment())
    res <- tryCatch(parallel::parLapplyLB(cl, seq_len(R_MC), run_one), finally = parallel::stopCluster(cl))
  } else {
    res <- lapply(seq_len(R_MC), run_one)
  }
  grab <- function(nm) do.call(rbind_fill, Filter(Negate(is.null), lapply(res, `[[`, nm)))
  est <- grab("estimates"); wts <- grab("weights"); imp <- grab("imputation"); rsp <- grab("response")
  rep_errors <- grab("error")
  saveRDS(list(estimates = est, weights = wts, imputation = imp, response = rsp, errors = rep_errors,
               truth = truth, settings = settings, run = RUN_LABEL, finished = format(Sys.time())), rds_file)
}
n_rep_failed <- if (is.null(rep_errors)) 0L else nrow(rep_errors)

# Completion of empty regional domains. Runs produced before the fix of
# rg_factor() (R/nonresponse_simulation.R) lacked the row of a region group
# without any respondent for the calibration methods and had an unnamed row
# for the naive estimator. The estimate of such a domain is exactly 0 (no
# respondent carries weight there), which is what the fixed code produces
# (checked: identical results on the affected replicates). The completion is
# logged; it is a no-op for runs produced by the fixed code.
complete_region_rows <- function(est, truth) {
  rg <- grep("^enrolled_rg_", names(truth), value = TRUE)
  est <- est[!is.na(est$target), ]
  runs <- unique(est[est$scenario != "FULL_RESPONSE", c("replicate", "scenario", "method")])
  key_all <- paste(runs$replicate, runs$scenario, runs$method)
  have <- est[est$target %in% rg, ]
  add <- list()
  for (t in rg) {
    miss <- !(key_all %in% paste(have$replicate[have$target == t], have$scenario[have$target == t], have$method[have$target == t]))
    if (!any(miss)) next
    r <- runs[miss, ]
    sib <- est[paste(est$replicate, est$scenario, est$method) %in% paste(r$replicate, r$scenario, r$method) &
                 est$target == "total_enrolled", ]
    sib <- sib[match(paste(r$replicate, r$scenario, r$method), paste(sib$replicate, sib$scenario, sib$method)), ]
    add[[t]] <- data.frame(replicate = r$replicate, scenario = r$scenario, method = r$method, family = sib$family,
                           target = t, estimate = ifelse(sib$status == "ok", 0, NA_real_),
                           se = ifelse(sib$status == "ok" & is.finite(sib$se), 0, NA_real_), df = Inf,
                           status = sib$status, message = "completed: no respondent in region group (estimate 0)",
                           stringsAsFactors = FALSE)
  }
  added <- if (length(add)) do.call(rbind, add) else NULL
  list(est = if (is.null(added)) est else rbind_fill(est, added), added = added)
}
cr <- complete_region_rows(est, truth)
est <- cr$est
if (is.null(cr$added)) unlink(file.path(tdir, "regional_rows_completed.csv")) else out_csv(cr$added[, c("replicate", "scenario", "method", "target", "estimate", "se", "status", "message")],
                                file.path(tdir, "regional_rows_completed.csv"))
cat("Regional rows completed (empty region groups):", if (is.null(cr$added)) 0 else nrow(cr$added), "\n")
split_scenario <- function(d) {
  d$mechanism <- ifelse(d$scenario == "FULL_RESPONSE", "none", sub("_.*", "", d$scenario))
  d$nonresponse_rate <- ifelse(d$scenario == "FULL_RESPONSE", 0, suppressWarnings(as.numeric(sub(".*_", "", d$scenario))))
  d
}

# --- Non-response scenarios -----------------------------------------------------------
growth <- log((1 + pop$enrolled) / (1 + pop$enrolled_prev))
par_nr <- nonresponse_parameters()
eq <- c(MCAR = "logit p = a",
        MAR = sprintf("logit p = a + %.1f z(log(1+enrolled_prev)) %+.1f DROM", par_nr$b_size, par_nr$b_drom),
        MNAR = sprintf("logit p = a + %.1f z(log(1+enrolled_prev)) %+.1f DROM %+.1f z(growth) %+.1f z(interruption rate) %+.1f z(women share)",
                       par_nr$b_size, par_nr$b_drom, par_nr$b_growth, par_nr$b_interr, par_nr$b_women))
eq_item <- c(MCAR = "logit q_j = a_j", MAR = sprintf("logit q_j = a_j %+.1f z(log(1+enrolled_prev))", par_nr$b_size_item),
             MNAR = sprintf("logit q_j = a_j %+.1f z(y_j / parent_j)", -par_nr$b_item_mnar))
scen <- do.call(rbind, lapply(names(ctx$p_unit), function(k) {
  pu <- ctx$p_unit[[k]]; m <- sub("_.*", "", k); rr <- rsp[rsp$scenario == k, ]
  pi <- ctx$p_item[[k]]
  rbind(data.frame(scenario = k, level = "unit", mechanism = m, target_nonresponse_rate = as.numeric(sub(".*_", "", k)),
                   equation = eq[[m]], population_mean_response = mean(pu), min_propensity = min(pu), max_propensity = max(pu),
                   cor_propensity_enrolled = suppressWarnings(stats::cor(pu, pop$enrolled)),
                   cor_propensity_growth = suppressWarnings(stats::cor(pu, growth)),
                   mc_mean_response_rate = mean(rr$response_rate), mc_sd_response_rate = stats::sd(rr$response_rate),
                   mc_min_respondents = min(rr$n_respondents), stringsAsFactors = FALSE),
        data.frame(scenario = k, level = "item", mechanism = m, target_nonresponse_rate = as.numeric(sub(".*_", "", k)),
                   equation = eq_item[[m]], population_mean_response = mean(pi), min_propensity = min(pi),
                   max_propensity = max(pi), cor_propensity_enrolled = NA, cor_propensity_growth = NA,
                   mc_mean_response_rate = NA, mc_sd_response_rate = NA, mc_min_respondents = NA, stringsAsFactors = FALSE))
}))
out_csv(scen, file.path(tdir, "nonresponse_scenarios.csv"))

# --- Monte Carlo summaries --------------------------------------------------------------
nat <- target_definitions()$target
est_nat <- est[est$target %in% nat, ]
est_nat <- est_nat[!(est_nat$method == "linear_status_known" & est_nat$target == "private_share"), ]
mcs <- split_scenario(mc_summary(est_nat, truth))
mc_nr <- mcs[mcs$family %in% c("reference", "nonresponse", "oracle"), ]
mc_cal <- mcs[mcs$family %in% c("reference", "calibration") | mcs$method == "classes", ]
mc_nr$note <- ifelse(mc_nr$method == "oracle", "uses the TRUE simulated propensities: evaluation benchmark, not applicable in practice",
              ifelse(mc_nr$method == "naive", "unweighted respondents, SRS variance", ""))
mc_cal$note <- ifelse(mc_cal$method == "classes", "starting weights of the calibrations (w_nr)", "")
ord <- function(d) d[order(d$target, d$mechanism, d$nonresponse_rate, d$method), ]
out_csv(ord(mc_nr), file.path(mdir, "monte_carlo_nonresponse.csv"))
out_csv(ord(mc_cal), file.path(mdir, "monte_carlo_calibration.csv"))

reg_methods <- c("full_response", "naive", "design", "classes", "logistic", "poststrat", "raking", "linear")
est_reg <- est[grepl("^enrolled_rg_", est$target) & est$method %in% reg_methods, ]
mreg <- split_scenario(mc_summary(est_reg, truth))
mreg$region_group <- sub("^enrolled_rg_", "", mreg$target)
# The 11 experimental region groups are NOT the 18 administrative regions:
# list the administrative regions each group contains.
geo <- geo_reference(); rgm <- region_groups()
mreg$administrative_regions <- vapply(mreg$region_group, function(g)
  paste(geo$geo_name[match(names(rgm)[rgm == g], geo$geo_code)], collapse = " + "), character(1))
mreg$unit <- "experimental region group (not an administrative region unless it contains a single region)"
out_csv(mreg[order(mreg$region_group, mreg$mechanism, mreg$nonresponse_rate, mreg$method), ],
               file.path(tdir, "regional_estimation_comparison.csv"))

# Imputation.
imp$df[is.na(imp$df)] <- Inf
mci <- split_scenario(mc_summary(imp, truth, by = c("scenario", "method", "target")))
cov_naive <- vapply(seq_len(nrow(mci)), function(i) {
  d <- imp[imp$scenario == mci$scenario[i] & imp$method == mci$method[i] & imp$target == mci$target[i] &
             imp$status == "ok" & is.finite(imp$se_naive), ]
  if (!nrow(d)) return(NA_real_)
  q <- ifelse(is.finite(d$df), stats::qt(0.975, pmax(d$df, 1)), stats::qnorm(0.975))
  mean(abs(d$estimate - truth[[mci$target[i]]]) <= q * d$se_naive)
}, numeric(1))
mci$coverage_naive_variance <- cov_naive
mci$variance_method <- c(cc_unadjusted = "bootstrap, complete cases keep their design weights",
                         cc = "bootstrap, item weighting re-estimated in each replicate",
                         mean_ratio = "bootstrap with re-imputation", median_ratio = "bootstrap with re-imputation",
                         class_ratio = "bootstrap with re-imputation", hotdeck = "bootstrap with re-imputation",
                         mi_abb = "Rubin's rules (within: bootstrap variance; t reference, Rubin 1987 df)")[mci$method]
mci$level <- "item non-response only (all sampled units respond)"
out_csv(mci[order(mci$target, mci$mechanism, mci$nonresponse_rate, mci$method), ],
               file.path(tdir, "imputation_comparison.csv"))

# Weights and calibration diagnostics.
wts$status[is.na(wts$status)] <- "ok"
wsum <- do.call(rbind, lapply(split(wts, interaction(wts$scenario, wts$method, drop = TRUE)), function(d) {
  ok <- d[d$status == "ok", ]
  data.frame(scenario = d$scenario[1], method = d$method[1], n_runs = nrow(d), n_failed = sum(d$status != "ok"),
             mean_n_respondents = mean(ok$n), min_weight = min(ok$min_w), mean_q05 = mean(ok$q05),
             mean_median = mean(ok$median_w), mean_q95 = mean(ok$q95), max_weight = max(ok$max_w),
             mean_weight = mean(ok$mean_w), mean_sum_weights = mean(ok$sum_w), mean_cv = mean(ok$cv_w),
             mean_n_eff = mean(ok$n_eff), mean_deff_kish = mean(ok$deff_kish), max_deff_kish = max(ok$deff_kish),
             total_negative_weights = sum(ok$n_negative), mean_extreme_weights = mean(ok$n_extreme),
             min_factor = min(ok$g_min), max_factor = max(ok$g_max),
             factor_definition = ifelse(d$method[1] %in% cal_methods(), "g = w_final / w_nr (classes)",
                                        "a = w_nr / w_design"), stringsAsFactors = FALSE)
}))
wsum <- split_scenario(wsum)
out_csv(wsum[order(wsum$mechanism, wsum$nonresponse_rate, wsum$method), ], file.path(tdir, "weights_summary.csv"))

cd <- wts[wts$method %in% c(cal_methods(), "logistic", "pscore", "classes"), ]
cdiag <- do.call(rbind, lapply(split(cd, interaction(cd$scenario, cd$method, drop = TRUE)), function(d) {
  ok <- d[d$status == "ok", ]
  data.frame(scenario = d$scenario[1], method = d$method[1], n_runs = nrow(d), n_failed = sum(d$status != "ok"),
             failure_messages = paste(unique(d$warnings[d$status != "ok"]), collapse = " | "),
             share_converged = mean(ok$converged %in% TRUE | is.na(ok$converged)),
             n_separation_flags = sum(ok$separation %in% TRUE), n_propensity_floor_hits = sum(ok$n_floor, na.rm = TRUE),
             share_with_collapsed_groups = mean(ok$n_collapsed > 0, na.rm = TRUE),
             max_margin_rel_residual = suppressWarnings(max(ok$margin_rel_residual, na.rm = TRUE)),
             replicate_margin_failures = sum(ok$n_rep_margin_fail, na.rm = TRUE),
             n_runs_without_variance = sum(ok$n_rep_margin_fail > 0, na.rm = TRUE),
             max_replicate_margin_rel_residual = if (all(is.na(ok$margin_rel_residual_rep_max))) NA else
               max(ok$margin_rel_residual_rep_max, na.rm = TRUE),
             n_runs_with_warnings = sum(nchar(ifelse(is.na(ok$warnings), "", ok$warnings)) > 0 &
                                          !grepl("->", ok$warnings)),
             g_min = min(ok$g_min), g_max = max(ok$g_max), total_negative_weights = sum(ok$n_negative),
             stringsAsFactors = FALSE)
}))
cdiag$max_margin_rel_residual[!is.finite(cdiag$max_margin_rel_residual)] <- NA
cdiag <- split_scenario(cdiag)
out_csv(cdiag[order(cdiag$mechanism, cdiag$nonresponse_rate, cdiag$method), ],
               file.path(tdir, "calibration_diagnostics.csv"))

# --- Illustrative sample, cross-check of libraries, stress tests -------------------------
illustrate <- function(r, k) {
  s <- stratified_srswor(ctx$frame, "diploma_code", ctx$n_h, seed = ctx$seeds$sample + r, allocation = "proportional")
  u <- with_seed(ctx$seeds$unif + r, stats::setNames(stats::runif(ctx$N), pop$unit_id))
  Fb <- rwy_bootstrap_factors(s$stratum, ctx$N_h, ctx$B, seed = ctx$seeds$boot + r)
  Wd <- s$w_design * cbind(1, Fb)
  obs <- make_observed(s, pop, draw_response(ctx$p_unit[[k]], u, s$unit_id))
  rs <- which(obs$responded == 1L)
  a <- nr_adjust(obs, Wd, "classes")
  grp <- calibration_groups(obs)
  dr <- obs[rs, ]; dr$rg <- apply_map(dr$region_group, grp$rg_map); dr$dip <- apply_map(dr$diploma_code, grp$dip_map)
  list(s = s, obs = obs, rs = rs, Wd = Wd, a = a, grp = grp, dr = dr)
}
xc <- list()
for (r in 1:10) for (k in c("MAR_0.25", "MNAR_0.4")) {
  il <- illustrate(r, k)
  for (cm in c("poststrat", "raking", "linear", "logit")) {
    spec <- calibration_specs()[[cm]]
    pf <- known_totals(ctx$frame, spec, il$grp)
    lv <- lapply(stats::setNames(spec$cat, spec$cat), function(v) sort(unique(as.character(pf[[v]]))))
    X <- cal_matrix(il$dr, spec, lv); tx <- colSums(cal_matrix(pf, spec, lv))
    wm <- manual_calibration(X, il$a$W[il$rs, 1], tx, if (cm == "poststrat") "linear" else cm,
                             bounds = if (is.null(spec$bounds)) c(0.4, 2.5) else spec$bounds)
    cs <- tryCatch(calibrate_survey(il$dr, il$a$W[il$rs, ], pf, spec), error = function(e) e)
    survey_msg <- if (inherits(cs, "error")) conditionMessage(cs) else "ok"
    if (inherits(cs, "error")) cs <- list(W = matrix(NA_real_, length(il$rs), 1), margin_rel_residual = NA_real_)
    wi <- tryCatch(calibrate_icarus(il$dr, il$a$W[il$rs, 1], pf, spec), error = function(e) rep(NA_real_, length(il$rs)))
    xc[[length(xc) + 1]] <- data.frame(replicate = r, scenario = k, method = cm, survey_status = survey_msg,
      icarus_status = ifelse(anyNA(wi), "failed", "ok"),
      survey_function = c(poststrat = "postStratify", raking = "rake", linear = "calibrate(linear)",
                          logit = "calibrate(logit, bounds 0.4-2.5)")[[cm]],
      icarus_method = c(poststrat = "linear", raking = "raking", linear = "linear", logit = "logit")[[cm]],
      max_abs_diff_survey_manual = max(abs(cs$W[, 1] - wm$w)), max_abs_diff_survey_icarus = max(abs(cs$W[, 1] - wi)),
      manual_converged = wm$converged, survey_margin_rel_residual = cs$margin_rel_residual,
      icarus_margin_rel_residual = max(abs(drop(crossprod(X, wi)) - tx) / pmax(abs(tx), 1)),
      stringsAsFactors = FALSE)
  }
}
xc <- do.call(rbind, xc)
out_csv(xc, file.path(tdir, "calibration_crosscheck.csv"))
stress <- calibration_edge_cases()
out_csv(stress, file.path(tdir, "calibration_stress_tests.csv"))

# --- Figures ----------------------------------------------------------------------------
pal <- unname(fig_palette)
mech_cols <- c(MCAR = fig_palette[["blue"]], MAR = fig_palette[["orange"]], MNAR = fig_palette[["red"]])

# F14 expected response rate by size class and mechanism (25 % non-response).
sz <- c("S1_le20", "S2_21_60", "S3_61_150", "S4_gt150")
rr_grp <- do.call(rbind, lapply(c("MCAR", "MAR", "MNAR"), function(m) {
  pu <- ctx$p_unit[[paste0(m, "_0.25")]]
  g <- paste(ifelse(ctx$frame$drom == 1, "DROM", "Metro"), ctx$frame$size_class)
  data.frame(mechanism = m, group = names(tapply(pu, g, mean)), mean_true_propensity = as.vector(tapply(pu, g, mean)),
             n_units = as.vector(table(g)[names(tapply(pu, g, mean))]), stringsAsFactors = FALSE)
}))
fig("F14_response_rate_by_group", rr_grp, function(d) {
  grp <- unique(d$group); mat <- sapply(c("MCAR", "MAR", "MNAR"), function(m) d$mean_true_propensity[d$mechanism == m][match(grp, d$group[d$mechanism == m])])
  par(mar = c(7, 5, 3, 1))
  bp <- barplot(t(mat), beside = TRUE, col = mech_cols, border = NA, ylim = c(0, 1), axes = FALSE,
                names.arg = sub(" ", "\n", grp), cex.names = 0.6, main = "Expected response rate by frame group (25 % non-response)")
  axis(2, at = seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), " %"), lwd = 0, cex.axis = 0.7); hgrid(seq(0, 1, 0.2))
  legend("topleft", legend = c("MCAR", "MAR", "MNAR"), fill = mech_cols, border = NA, bty = "n", cex = 0.7, horiz = TRUE)
  fig_note("Mean true response propensity of the synthetic units (simulator only). Groups: DROM/metropole x size class of last year's enrolment.", line = 5.5)
})

# F15 weights before / after (one illustrative sample, MAR 25 %).
il <- illustrate(1, "MAR_0.25")
wl <- list(design = il$Wd[il$rs, 1], nr_classes = il$a$W[il$rs, 1])
for (cm in c("raking", "linear", "logit")) {
  spec <- calibration_specs()[[cm]]
  wl[[cm]] <- calibrate_survey(il$dr, il$a$W[il$rs, ], known_totals(ctx$frame, spec, il$grp), spec)$W[, 1]
}
wdf <- do.call(rbind, lapply(names(wl), function(m) data.frame(weight_stage = m, unit_id = il$dr$unit_id, weight = wl[[m]])))
fig("F15_weights_before_after", wdf, function(d) {
  par(mar = c(6, 5, 3, 1))
  boxplot(weight ~ factor(weight_stage, levels = names(wl)), data = d, col = "#DCEAF5", border = fig_palette[["blue"]],
          axes = FALSE, xlab = "", ylab = "", main = "Weights of respondents: design, non-response, calibration")
  axis(1, at = seq_along(wl), labels = c("w_design", "w_nr\n(classes)", "raking", "linear", "logit\n[0.4, 2.5]"),
       lwd = 0, cex.axis = 0.7, padj = 0.5)
  axis(2, lwd = 0, cex.axis = 0.7)
  fig_note(paste0("One synthetic sample (n = ", N_SAMPLE, ", ", length(il$rs), " respondents, MAR 25 %)."), line = 4.4)
})

bias_plot <- function(name, d, value, title, xlab, ref = 0, note) {
  fig(name, d, function(dd) {
    meths <- unique(dd$method)
    mat <- sapply(c("MCAR", "MAR", "MNAR"), function(m) dd[[value]][dd$mechanism == m][match(meths, dd$method[dd$mechanism == m])])
    par(mar = c(5, 9, 3, 1))
    rng <- range(c(mat, ref), na.rm = TRUE); rng <- rng + c(-0.05, 0.05) * diff(rng)
    barplot(t(mat), beside = TRUE, horiz = TRUE, col = mech_cols, border = NA, names.arg = meths, las = 1,
            cex.names = 0.65, xlim = rng, axes = FALSE, main = title)
    axis(1, lwd = 0, cex.axis = 0.7); abline(v = ref, col = fig_palette[["dark"]], lty = 2)
    mtext(xlab, side = 1, line = 2.2, cex = 0.7)
    legend("bottomright", legend = c("MCAR", "MAR", "MNAR"), fill = mech_cols, border = NA, bty = "n", cex = 0.65)
    fig_note(note, line = 3.4)
  }, height = 1300)
}
sel_m <- c("full_response", "naive", "design", "classes", "logistic", "pscore", "oracle",
           "poststrat", "raking", "linear", "logit", "linear_aux_mid", "linear_aux_low")
fig_d <- mcs[mcs$nonresponse_rate %in% c(0, 0.25) & mcs$method %in% sel_m, ]
full_rows <- fig_d[fig_d$method == "full_response", ]
fig_d <- rbind(fig_d[fig_d$method != "full_response", ],
               do.call(rbind, lapply(c("MCAR", "MAR", "MNAR"), function(m) transform(full_rows, mechanism = m))))
fig_d$method <- factor(fig_d$method, levels = rev(sel_m)); fig_d <- fig_d[order(fig_d$method), ]
fig_d$method <- as.character(fig_d$method)
mc_note <- paste0(R_MC, " replicates, n = ", N_SAMPLE, ", 25 % unit non-response; full_response = no non-response. ",
                  "oracle uses the true propensities (benchmark only).")
bias_plot("F16_bias_by_mechanism", fig_d[fig_d$target == "total_enrolled", ], "relative_bias_pct",
          "Relative bias of the estimated total enrolment", "relative bias (%)", note = mc_note)
bias_plot("F17_rmse_by_method", fig_d[fig_d$target == "total_enrolled", ], "relative_rmse_pct",
          "Relative RMSE of the estimated total enrolment", "relative RMSE (%)", note = mc_note)
bias_plot("F18_coverage_by_method", fig_d[fig_d$target == "total_enrolled", ], "coverage",
          "Coverage of 95 % confidence intervals, total enrolment", "coverage", ref = 0.95, note = mc_note)

# F19 calibration residuals before / after (same illustrative sample, linear margins).
spec <- calibration_specs()$linear
pf <- known_totals(ctx$frame, spec, il$grp)
cs <- calibrate_survey(il$dr, il$a$W[il$rs, ], pf, spec)
lv <- lapply(stats::setNames(spec$cat, spec$cat), function(v) sort(unique(as.character(pf[[v]]))))
X <- cal_matrix(il$dr, spec, lv); tx <- colSums(cal_matrix(pf, spec, lv))
resid <- data.frame(margin = names(tx), population_total = tx,
                    rel_residual_design = drop(crossprod(X, il$Wd[il$rs, 1])) / tx - 1,
                    rel_residual_nr_classes = drop(crossprod(X, il$a$W[il$rs, 1])) / tx - 1,
                    rel_residual_calibrated = drop(crossprod(X, cs$W[, 1])) / tx - 1, stringsAsFactors = FALSE)
fig("F19_calibration_residuals", resid, function(d) {
  par(mar = c(5, 10, 3, 1))
  y <- seq_len(nrow(d))
  xr <- range(100 * c(d$rel_residual_design, d$rel_residual_nr_classes, 0))
  plot(NA, xlim = xr, ylim = c(0.5, nrow(d) + 0.5), axes = FALSE, xlab = "", ylab = "",
       main = "Relative gap to the known margins (one sample)")
  vgrid(pretty(xr)); abline(v = 0, col = fig_palette[["dark"]])
  points(100 * d$rel_residual_design, y, pch = 1, col = fig_palette[["grey"]])
  points(100 * d$rel_residual_nr_classes, y, pch = 16, col = fig_palette[["orange"]])
  points(100 * d$rel_residual_calibrated, y, pch = 4, col = fig_palette[["blue"]], cex = 1.2)
  axis(2, at = y, labels = d$margin, lwd = 0, cex.axis = 0.55); axis(1, lwd = 0, cex.axis = 0.7)
  mtext("gap to margin (%)", side = 1, line = 2.2, cex = 0.7)
  legend("bottomright", c("w_design (respondents)", "w_nr (classes)", "calibrated (linear)"), pch = c(1, 16, 4),
         col = c(fig_palette[["grey"]], fig_palette[["orange"]], fig_palette[["blue"]]), bty = "n", cex = 0.6)
  fig_note("Margins: programmes per region group / diploma (collapsed if < 3 respondents) and total of last year's enrolment.", line = 3.4)
}, height = 1500)

# F20 regional comparison (relative RMSE by region group, MAR 25 %).
rg_d <- mreg[mreg$mechanism %in% c("none", "MAR") & mreg$nonresponse_rate %in% c(0, 0.25) &
               mreg$method %in% c("full_response", "naive", "classes", "linear"),
             c("region_group", "method", "truth", "relative_bias_pct", "relative_rmse_pct", "coverage")]
fig("F20_regional_comparison", rg_d, draw_regional_rmse, height = 1400)

# F21 sensitivity to the auxiliary variable.
aux_d <- mcs[mcs$target == "total_enrolled" & mcs$method %in% c("classes", "linear", "linear_aux_mid", "linear_aux_low"),
             c("scenario", "mechanism", "nonresponse_rate", "method", "relative_bias_pct", "relative_rmse_pct", "coverage")]
aux_d$auxiliary_correlation <- c(classes = NA, linear = auxc$cor_pearson[auxc$version == "v2" & auxc$auxiliary == "enrolled_prev"],
                                 linear_aux_mid = auxc$cor_pearson[auxc$version == "v2" & auxc$auxiliary == "enrolled_prev_mid"],
                                 linear_aux_low = auxc$cor_pearson[auxc$version == "v2" & auxc$auxiliary == "enrolled_prev_low"])[aux_d$method]
fig("F21_auxiliary_sensitivity", aux_d, function(d) {
  meths <- c("classes", "linear", "linear_aux_mid", "linear_aux_low")
  par(mfrow = c(1, 3), mar = c(5, 4.5, 3, 0.5), oma = c(2, 0, 1.5, 0))
  for (m in c("MCAR", "MAR", "MNAR")) {
    dm <- d[d$mechanism == m, ]
    plot(NA, xlim = c(0.08, 0.42), ylim = c(0, max(d$relative_rmse_pct) * 1.1), axes = FALSE, xlab = "", ylab = "", main = m)
    hgrid(pretty(c(0, max(d$relative_rmse_pct))))
    for (j in seq_along(meths)) { x <- dm[dm$method == meths[j], ]; x <- x[order(x$nonresponse_rate), ]
      lines(x$nonresponse_rate, x$relative_rmse_pct, col = pal[j], lwd = 2, type = "b", pch = 16) }
    axis(1, at = c(0.1, 0.25, 0.4), labels = c("10 %", "25 %", "40 %"), lwd = 0, cex.axis = 0.8)
    axis(2, lwd = 0, cex.axis = 0.8)
    if (m == "MCAR") mtext("relative RMSE (%)", side = 2, line = 2.8, cex = 0.7, las = 0)
  }
  legend("topleft", c("w_nr (no calibration)", "linear, cor 0.98", "linear, cor 0.89", "linear, cor 0.60"),
         col = pal[1:4], lwd = 2, bty = "n", cex = 0.75)
  mtext("Total enrolment: relative RMSE by non-response rate and auxiliary strength", outer = TRUE, cex = 0.8, font = 2)
  mtext(paste(R_MC, "replicates; x axis: unit non-response rate."), side = 1, outer = TRUE, line = 0.5, adj = 0, cex = 0.55,
        col = fig_palette[["grey"]])
}, width = 2200, height = 1000)

# --- Dictionary of the v2 population and console summary --------------------------------
write_csv_utf8(build_columns_dictionary(list(synthetic_population_v2 = pop)),
               proj_path("docs", "data_dictionary_synthetic_v2.csv"))
cat("\nPopulation v1 vs v2:\n"); print(popv[, c("version", "n_establishments", "n_mixed_status", "auxiliary", "cor_pearson")], row.names = FALSE)
cat("\nReplicate-level failures:", n_rep_failed, "\n")
cat("Failed method runs:", sum(est$status != "ok") / length(unique(est$target)), "of", nrow(est) / length(unique(est$target)), "\n")
show <- mcs[mcs$target %in% c("total_enrolled", "women_share") & mcs$nonresponse_rate %in% c(0, 0.25) &
              mcs$method %in% c("full_response", "naive", "design", "classes", "logistic", "oracle", "linear", "raking"),
            c("target", "mechanism", "method", "relative_bias_pct", "relative_rmse_pct", "coverage", "n_failed")]
print(show[order(show$target, show$mechanism, show$method), ], row.names = FALSE, digits = 3)
cat("\nCross-check max |survey - manual| =", signif(max(xc$max_abs_diff_survey_manual, na.rm = TRUE), 3), "; survey failures:", sum(xc$survey_status != "ok"), "; manual not converged:", sum(!xc$manual_converged),
    "; max |survey - icarus| =", signif(max(xc$max_abs_diff_survey_icarus, na.rm = TRUE), 3), "\n")
cat("Elapsed:", format(round(Sys.time() - t_start, 1)), "\n")
