# Phase 5 - Synthetic population and sampling experiments.
# Methodological experiment on a FULLY SYNTHETIC population: this is not the
# DREES survey design, and no result here describes real schools.
#
# Writes:
#   data/synthetic/synthetic_population.csv     the population (1 112 units)
#   data/synthetic/population_parameters.json   targets, rates, seed, settings
#   results/tables/sim_population_checks.csv    structural checks
#   results/tables/sim_design_tables.csv        N_h, n_h, pi_h, weights per design
#   results/tables/sim_sample_checks.csv        checks of the drawn samples
#   results/tables/sim_estimates_one_sample.csv estimates vs truth, one sample
#   results/metrics/sim_monte_carlo.csv         bias, RMSE, coverage (R replicates)
#   results/figures/F13_*                       distribution of estimates
# Usage (from the project root): Rscript scripts/run_simulation.R

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

SEED_POP <- 20261216L   # population
SEED_SAMPLE <- 1000L    # single illustrative sample of each design
SEED_MC <- 500000L      # Monte Carlo replicates use SEED_MC + r
N_SAMPLE <- 200L
R_MC <- 1000L

p <- load_processed()
params <- population_parameters(p$nat, p$reg, p$series)
pop <- generate_population(params, seed = SEED_POP)
pop2 <- generate_population(params, seed = SEED_POP)
pchk <- rbind(check_population(pop, params),
              data.frame(check = "reproducible", status = ifelse(identical(pop, pop2), "pass", "fail"),
                         detail = paste("two generations with seed", SEED_POP, "are identical")))

sdir <- proj_path("data", "synthetic"); dir.create(sdir, showWarnings = FALSE)
write_csv_utf8(pop, file.path(sdir, "synthetic_population.csv"))
jsonlite::write_json(list(
  note = "Fully synthetic population. Not real schools. Targets are published DREES 2024 aggregates.",
  seed = SEED_POP, rng = paste(RNGkind()[1:3], collapse = "/"),
  n_units = nrow(pop), n_establishments = length(unique(pop$establishment_id)),
  design_settings = params$design, rates = params$rates, legal_status_targets = params$status,
  enrolment_trend_2023_2024 = params$trend, cell_targets = params$cells),
  file.path(sdir, "population_parameters.json"), auto_unbox = TRUE, pretty = TRUE, digits = 8)

tdir <- proj_path("results", "tables"); mdir <- proj_path("results", "metrics")
dir.create(tdir, showWarnings = FALSE); dir.create(mdir, showWarnings = FALSE)
write_csv_utf8(pchk, file.path(tdir, "sim_population_checks.csv"))

# --- Designs ---------------------------------------------------------------------
strata <- "diploma_code"
N_h <- table(pop[[strata]]); N_h <- stats::setNames(as.integer(N_h), names(N_h))
S_h <- tapply(pop$enrolled_prev, pop[[strata]], stats::sd)[names(N_h)]   # auxiliary, known in the frame
alloc <- list(
  proportional = allocate(N_h, N_SAMPLE, "proportional"),
  neyman_aux = allocate(N_h, N_SAMPLE, "neyman", S_h = S_h),
  equal = allocate(N_h, N_SAMPLE, "equal"))
draw <- function(design, seed) {
  if (design == "srswor") srswor(pop, N_SAMPLE, seed)
  else stratified_srswor(pop, strata, alloc[[design]], seed, allocation = design)
}
designs <- c("srswor", "proportional", "neyman_aux", "equal")

targets <- data.frame(
  y = c("enrolled", "graduates", "enrolled", "enrolled", "women", "graduates", "is_private", "high_interruption"),
  type = c("total", "total", "mean_ht", "mean_hajek", "ratio", "ratio", "proportion", "proportion"),
  x = c(NA, NA, NA, NA, "enrolled", "candidates", NA, NA),
  label = c("Total enrolment", "Total graduates", "Mean enrolment per programme (HT)",
            "Mean enrolment per programme (Hajek)", "Share of women among students",
            "Success rate (graduates / candidates)", "Share of private programmes",
            "Share of programmes with definitive interruptions > 10 %"),
  stringsAsFactors = FALSE)
truth <- vapply(seq_len(nrow(targets)), function(i)
  true_value(pop, targets$y[i], targets$type[i], if (is.na(targets$x[i])) NULL else targets$x[i]), numeric(1))

run_estimates <- function(s) {
  do.call(rbind, lapply(seq_len(nrow(targets)), function(i) {
    e <- estimate(s, targets$y[i], targets$type[i], x = if (is.na(targets$x[i])) NULL else targets$x[i])
    e$label <- targets$label[i]; e$truth <- truth[i]; e
  }))
}

# --- One sample per design --------------------------------------------------------
one <- list(); dtab <- list(); schk <- list()
for (d in designs) {
  s <- draw(d, SEED_SAMPLE)
  dtab[[d]] <- design_table(s)
  c1 <- check_sample(s, pop)
  s_again <- draw(d, SEED_SAMPLE)
  c1 <- rbind(c1, data.frame(check = "reproducible", status = ifelse(identical(s, s_again), "pass", "fail"),
                             detail = paste("same seed", SEED_SAMPLE, "gives the same sample")))
  c1$design <- d; schk[[d]] <- c1
  e <- run_estimates(s); e$design <- d
  e$error <- e$estimate - e$truth; e$ci_covers_truth <- e$ci_low <= e$truth & e$truth <= e$ci_high
  one[[d]] <- e
}
dtab <- do.call(rbind, dtab); dtab$design[dtab$design == "stratified_srswor"] <- dtab$allocation[dtab$design == "stratified_srswor"]
write_csv_utf8(dtab, file.path(tdir, "sim_design_tables.csv"))
write_csv_utf8(do.call(rbind, schk), file.path(tdir, "sim_sample_checks.csv"))
one <- do.call(rbind, one)
write_csv_utf8(one[, c("design", "label", "type", "variable", "truth", "estimate", "error", "se",
                       "ci_low", "ci_high", "ci_covers_truth", "n")],
               file.path(tdir, "sim_estimates_one_sample.csv"))

# --- Monte Carlo ------------------------------------------------------------------
mc <- list()
for (d in designs) {
  est <- matrix(NA_real_, R_MC, nrow(targets)); vv <- est
  for (r in seq_len(R_MC)) {
    e <- run_estimates(draw(d, SEED_MC + r))
    est[r, ] <- e$estimate; vv[r, ] <- e$variance
  }
  q <- stats::qnorm(0.975)
  cover <- colMeans(abs(est - matrix(truth, R_MC, length(truth), byrow = TRUE)) <= q * sqrt(vv), na.rm = TRUE)
  mc[[d]] <- data.frame(
    design = d, label = targets$label, type = targets$type, truth = truth,
    mean_estimate = colMeans(est), bias = colMeans(est) - truth,
    relative_bias_pct = 100 * (colMeans(est) - truth) / truth,
    mc_variance = apply(est, 2, stats::var), rmse = sqrt(colMeans((est - matrix(truth, R_MC, length(truth), byrow = TRUE))^2)),
    mean_estimated_variance = colMeans(vv),
    variance_ratio = colMeans(vv) / apply(est, 2, stats::var),
    ci95_coverage = cover,
    mc_se_of_bias = sqrt(apply(est, 2, stats::var) / R_MC),
    replicates = R_MC, n = N_SAMPLE, stringsAsFactors = FALSE)
  mc[[paste0(d, "_draws")]] <- est
}
mct <- do.call(rbind, mc[designs])
mct$cv_pct <- 100 * sqrt(mct$mc_variance) / mct$truth
write_csv_utf8(mct, file.path(mdir, "sim_monte_carlo.csv"))

# Figure: Monte Carlo distribution of the estimated total enrolment by design.
draws <- do.call(rbind, lapply(designs, function(d)
  data.frame(design = d, replicate = seq_len(R_MC), estimate_total_enrolment = mc[[paste0(d, "_draws")]][, 1])))
save_figure("F13_simulation_total_enrolment", draws, function(dd) {
  par(mar = c(6, 6.5, 3, 1))
  boxplot(estimate_total_enrolment ~ factor(design, levels = designs), data = dd, horizontal = FALSE,
          col = "#DCEAF5", border = fig_palette[["blue"]], outline = FALSE, axes = FALSE, xlab = "", ylab = "",
          main = paste0("HT estimates of total enrolment, ", R_MC, " samples of n = ", N_SAMPLE, " per design"))
  axis(1, at = 1:4, labels = c("SRSWOR", "Stratified\nproportional", "Stratified\nNeyman (aux.)", "Stratified\nequal"),
       lwd = 0, cex.axis = 0.7, padj = 0.5)
  at <- pretty(dd$estimate_total_enrolment); axis(2, at = at, labels = format(at, big.mark = " "), lwd = 0, cex.axis = 0.7)
  abline(h = truth[1], col = fig_palette[["red"]], lty = 2)
  text(4.45, truth[1], "true total", pos = 3, cex = 0.6, col = fig_palette[["red"]], xpd = TRUE)
  fig_note(paste("Synthetic population (", nrow(pop), " units, seed ", SEED_POP,
                 "). Strata: diploma. Boxes: quartiles; whiskers: 1.5 IQR.", sep = ""), line = 4.4)
})

# --- Console summary --------------------------------------------------------------
cat("\nPopulation:", nrow(pop), "units,", length(unique(pop$establishment_id)), "synthetic establishments\n")
print(pchk[, c("check", "status")], row.names = FALSE)
cat("\nAllocations (n =", N_SAMPLE, "):\n")
print(rbind(N_h = N_h, proportional = alloc$proportional, neyman_aux = alloc$neyman_aux, equal = alloc$equal))
cat("\nSample checks:", sum(do.call(rbind, schk)$status == "pass"), "pass /", nrow(do.call(rbind, schk)), "\n")
cat("\nMonte Carlo (", R_MC, " replicates):\n", sep = "")
print(mct[, c("design", "label", "relative_bias_pct", "cv_pct", "variance_ratio", "ci95_coverage")],
      row.names = FALSE, digits = 3)

# Column dictionary of the synthetic population.
write_csv_utf8(build_columns_dictionary(list(synthetic_population = pop)),
               proj_path("docs", "data_dictionary_synthetic.csv"))
