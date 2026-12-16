# Methodology

This document covers phases 4 (analysis of public data) and 5 (synthetic
population and sampling). Phases 1-3 are described in
[source_ecoles_2024.md](source_ecoles_2024.md),
[source_series_longues.md](source_series_longues.md) and
[anomalies_register.md](anomalies_register.md).

## 1. Values used

* Every indicator uses the **published values** (`value`). The conditional
  reconstruction R01 (`value_reconstructed`, 2 cells: DEEJE Parcoursup
  applicants by sex) is **not used** by any indicator; using it requires an
  explicit `pick_value(df, use_reconstructed = TRUE)` and must be stated.
* Cells coded "s." (suppressed), "-" (not applicable) or "n.d" (not available)
  have no numeric value. A ratio whose numerator or denominator is not
  observed is **not computed** (empty value, reason in `note`). A sum with a
  missing component is either not computed or explicitly reported as the sum
  of the available components with the excluded ones listed (VAE total,
  CAFDES "n.d" excluded). Nothing is imputed.
* Programmes (*formations*) are counted as published: an establishment
  counts once per programme it delivers. **Programmes are not
  establishments**; the number of establishments is not published in these
  files and is never derived.

## 2. Indicators 2024 (`results/tables/indicators_2024.csv`)

Scope: France entiere (metropole + DROM), enquete Ecoles 2024. Columns:
`indicator, dimension, group, category, value, unit, numerator, denominator,
source_cells, computation (extracted | recomputed), note`.

| Indicator | Definition |
| --- | --- |
| enrolled_total, enrolled_year1 | Published counts, all diplomas and each diploma |
| share_women_enrolled | women enrolled / enrolled x 100 |
| share_year1_in_enrolled | year-1 enrolled / enrolled x 100 |
| share_of_total_enrolment | diploma enrolled / all-diploma enrolled x 100 |
| programmes_total | published number of programmes |
| share_programmes_by_legal_status | programmes of a status / programmes x 100 (public, private non-profit, other private, undefined) |
| graduates_standard, candidates_exam_standard | published counts (excluding VAE and reduced schooling) |
| success_rate | graduates / candidates sitting the exams x 100 (standard route) |
| share_women_graduates | women graduates / graduates x 100 |
| interruptions_all, interruptions_definitive | published counts |
| interruption_rate_all, interruption_rate_definitive | **published rates, extracted** (see below) |
| share_interruption_reason | definitive interruptions with main reason r / all definitive interruptions x 100 |
| share_of_fundings | fundings by a body / all fundings x 100 (a student may have several fundings) |
| share_enrolled_without_funding | enrolled without funding / enrolled x 100 (item non-response exists, anomaly A4) |
| vae_full_validation, graduates_partial_vae, graduates_reduced_schooling | published counts |
| enrolled_by_region, programmes_total_by_region, share_* | region of the establishment; shares of the France total |

**Interruption rates.** DREES divides the interruptions of year N by an
enrolment proxy: enrolled in the first semester of N plus the mean of
enrolled in the second semesters of N-1 and N. Semester enrolments are not
published. The rates are therefore extracted as published and **never
recomputed with another denominator**. The ratio interruptions / enrolled is
a different quantity (anomaly-register item P8 shows why).

## 3. Long series (`results/tables/series_*.csv`)

* `series_by_diploma.csv`: one value per (measure, diploma, year), merging
  the level-5 and level-6 rows of the diplomas reclassified in 2021.
* `series_annual_totals.csv`: total, DPF+MJPM, total excluding DPF and MJPM,
  and year-on-year changes between consecutive available years:
  `change_pct = 100 x (X_t / X_prev - 1)`; `years_between` shows gaps (2001).
  `scope_change = TRUE` marks 2020, when DPF/MJPM enter: use
  `change_pct_excl_dpf_mjpm` across that year.
* `series_period_changes.csv`: changes over periods on the constant scope
  excluding DPF/MJPM, with the average annual rate
  `100 x ((X_to / X_from)^(1 / (to - from)) - 1)`.
* Interruption rates are not compared across the 2022 break.

## 4. Reproduction of DREES figures (`results/tables/drees_reproduction.csv`)

Official figures are listed with their exact wording and URL in
`config/official_figures.csv` (press release on the 2024 data). Each
figure is either **extracted** (a published cell read as is: checks parsing
and scope) or **recomputed** (from its components: numerator and
denominator, or two years of a series).

* `difference = computed - official`;
* `rounding_tolerance = published precision / 2` (0.05 for a percentage
  given with one decimal, 50 for a count rounded to the hundred);
* `status`: *reproduced* if |difference| <= tolerance; *not reproduced*
  otherwise; *not computable* when a component is not in the files.
* **Lower bounds** (`unit = count_lower_bound`, e.g. "plus de 29 000"
  first-year students): the statement only says that the true value
  exceeds 29 000. It is checked as a lower bound only (*consistent with
  lower bound* if computed > official, otherwise *not reproduced*). No upper
  bound is imposed and no rounding tolerance is applied
  (`rounding_tolerance` is empty). This is distinct from the rounding
  interval used for the other figures.
* **Constant scope.** Comparisons over periods that straddle 2020 exclude
  DPF and MJPM (in the series only since 2020) for every measure, including
  the number of programmes (`series_period_changes.csv`, measure
  `n_trainings`).

## 5. Synthetic population (`data/synthetic/`)

**Purpose.** A known finite population on which sampling designs and
estimators can be evaluated against the truth. It is entirely synthetic;
no unit is a real school.

**Unit.** Establishment x programme (one diploma delivered by one
establishment). N = 1 112 units, equal to the published number of
programmes, in 406 synthetic establishments.

| Element | Construction | Justification |
| --- | --- | --- |
| Units per region x diploma | equal to the published counts (`Reg formation`, all observed) | realistic geography and diploma mix |
| Establishments | in each region, max(largest diploma count, ceil(programmes / 2.5)) synthetic establishments; programmes of a diploma assigned to distinct establishments with probabilities proportional to a Gamma(1.5) "attractiveness" | multi-programme establishments; uniqueness of (establishment, diploma); the ratio 2.5 is an assumption (no published establishment count) |
| Identifiers | `SYN-Unnnn`, `SYN-Ennnn` | cannot be confused with real identifiers (UAI, SIRET) |
| Enrolment `enrolled` | published total of each region x diploma cell split across its units with lognormal weights (CV 0.6), sum-preserving integer rounding | totals equal published values exactly; skewed unit sizes |
| Legal status | exact published counts per diploma, randomly permuted within diploma | margins preserved; assigned per unit (status is an establishment attribute in reality: limit) |
| Auxiliary `enrolled_prev` | enrolled / (1 + published 2023-2024 change of the diploma) x lognormal noise (sd 0.12) | an auxiliary variable known for the whole frame, strongly correlated with y (r = 0.985) |
| `enrolled_year1`, `women`, `interruptions_definitive`, `candidates` | Binomial(enrolled, p_k), p_k ~ Beta with mean = published diploma rate and precision 30 | unit heterogeneity around published rates |
| `graduates` | Binomial(candidates, p_k), mean = published success rate | |
| `capacity_year1` | ceil(enrolled_year1 x U(1.0, 1.3)) | always >= year-1 enrolment |
| `is_private`, `high_interruption` | 0/1 derived variables | targets for proportions |

Suppressed national cells (definitive interruptions of one diploma, women of
one diploma) are not used: the all-diploma rate is used for that diploma
(`population_parameters.json`, field `source`). Rounding can produce units
with 0 enrolled when a cell total is small relative to its programme count.

Seed 20261216, RNG Mersenne-Twister / Inversion / Rejection, set locally by
`with_seed()` (the caller's RNG state is restored). Parameters, targets and
settings: `data/synthetic/population_parameters.json`.

## 6. Sampling designs (`R/stratified_sampling.R`)

Frame: the 1 112 units; n = 200; strata = diploma (H = 15).

* **SRSWOR**: pi_k = n / N for every unit.
* **Stratified SRSWOR**: independent SRSWOR of n_h units in each stratum;
  pi_k = n_h / N_h.
* **Allocations** (largest-remainder integer rounding, bounds
  min(N_h, 2) <= n_h <= N_h, iterative capping with redistribution):
  * proportional: n_h proportional to N_h;
  * Neyman on the auxiliary: n_h proportional to N_h S_h, S_h = standard
    deviation of `enrolled_prev` in stratum h (known in the frame);
  * equal (non-proportional): same n_h in every stratum, capped at N_h.
* Design weight w_k = 1 / pi_k. Each sample carries `w_design`, `w_final`
  (= w_design), and empty placeholders `responded`, `w_nr`, `w_cal` for the
  non-response and calibration phases (implemented in phases 6-7, sections 10-15).

## 7. Estimators (`R/survey_weights.R`)

With w_k = 1/pi_k, stratum h, f_h = n_h / N_h, s2_zh the sample variance of
z in stratum h:

* Horvitz-Thompson total: t_HT = sum_s w_k y_k.
* Variance estimator (stratified SRSWOR):
  v(t_HT) = sum_h N_h^2 (1 - f_h) s2_yh / n_h (0 for take-all strata;
  not estimable if some n_h = 1).
* HT mean: t_HT / N. Hajek mean: sum_s w_k y_k / sum_s w_k, variance by
  linearisation with z_k = y_k - ybar_H.
* Ratio R = t_y / t_x (share of women among students, success rate),
  linearised variable z_k = (y_k - R x_k) / t_x.
* Proportion of units with a property: Hajek mean of a 0/1 variable.
* 95 % confidence intervals: estimate +/- 1.96 se.

In stratified SRSWOR (and SRSWOR) the weights of a stratum sum exactly to
N_h, so the Hajek and HT means coincide; they differ once weights are
adjusted (phases 6-7).

## 8. Evaluation against the truth

* Single sample per design (`sim_estimates_one_sample.csv`): estimate,
  standard error, CI, error and coverage.
* Monte Carlo, R = 1 000 samples per design, seeds 500001-501000
  (`results/metrics/sim_monte_carlo.csv`): mean estimate, bias, relative
  bias, Monte Carlo variance, RMSE, CV, mean estimated variance / Monte
  Carlo variance, empirical coverage of the 95 % CI, Monte Carlo standard
  error of the bias.
* Exact check by enumeration (tests): on an 8-unit population, all 30
  stratified samples are enumerated; E(t_HT) = t_y and E(v) = V(t_HT) hold
  exactly.

## 9. Population v2 (lot C consolidation)

`generate_population(params, seed, version = "v2")`, file
`data/synthetic/synthetic_population_v2.csv` (the phase 5 file v1 is kept
unchanged and still used by `run_simulation.R`).

* **Single legal status per establishment.** Statuses are first drawn per
  programme (exact published counts per diploma, as in v1); establishments
  are then formed *within each region x status group* (same rule as v1:
  max(largest diploma count, ceil(programmes / 2.5)), Gamma(1.5)
  attractiveness, a diploma at most once per establishment). All published
  margins remain exact (checks of `check_population()` pass); the price is
  more establishments (450 instead of 406, 2.47 programmes each) because
  status groups cannot share an establishment. v1 has 142 of 406
  establishments with mixed statuses; v2 has none
  (`results/tables/population_versions.csv`).
* **Weaker auxiliaries** for sensitivity: `enrolled_prev_mid` and
  `enrolled_prev_low` = enrolled / (1 + growth) x exp(e), e ~ N(-s^2/2, s^2),
  s = 0.38 and 1.00. Realised Pearson correlations with `enrolled`:
  0.983 (`enrolled_prev`), 0.894 (`mid`), 0.603 (`low`).
* **Direction of generation.** All auxiliaries are generated *from the
  current enrolment* (`enrolled_prev = round(enrolled / (1 + g_d) x exp(e))`,
  e ~ N(0, 0.12^2), g_d the published 2023-2024 change of the diploma; note
  that this base noise has mean exp(0.0072), not 1, unlike `_mid`/`_low`).
  `size_class` is cut from `enrolled_prev`. These frame variables are
  therefore correlated with the target by construction. What a real survey
  would have before collection is the previous wave's value; the
  experiment assumes its joint distribution with the current value. The
  current value itself never enters an estimator or a margin
  (`assert_no_leak()`, `margin_spec()`).

## 10. Non-response mechanisms (`R/nonresponse.R`)

Roles are separated: the **frame** (`make_frame()`: identifiers, region,
region group, DROM flag, diploma, size class, three auxiliaries) is known
for every unit; the **observed data** (`make_observed()`) contain frame
variables for every sampled unit and survey values only for respondents
(NA otherwise, guarded by `assert_no_leak()`); the **truth** (population)
is used only to draw responses, by the oracle benchmark and by the
evaluator. The population object is never modified. All functions refuse
non-synthetic data (`assert_synthetic()`); they are never applied to real
DREES tables, in particular not to cells under statistical confidentiality.

Unit response, `logit P(R_i = 1) = a + eta_i`, z() = standardisation over
the population, `a` solved by `uniroot` so that the population mean of the
propensities equals 1 - tau, tau in {10 %, 25 %, 40 %}:

| Mechanism | eta_i | Information |
| --- | --- | --- |
| MCAR | 0 | none |
| MAR | 0.8 z(log(1 + enrolled_prev)) - 0.8 DROM | frame only |
| MNAR | MAR terms + 1.0 z(log((1 + enrolled)/(1 + enrolled_prev))) - 0.7 z(interruptions/enrolled) + 0.5 z(women/enrolled) | current values of variables of interest |

Item non-response (unit respondents; items `enrolled_year1`, `women`,
`interruptions_definitive`, `graduates`; independent masks per item),
`logit q_ij = a_j + eta_ij`: MCAR 0; MAR -0.6 z(log(1 + enrolled_prev));
MNAR -1.0 z(y_ij / parent_ij) (units with high rates hide them). Rates
10 %, 25 %, 40 %.

Draws: R_i = 1{U_i < p_i}, U_i ~ U(0, 1) common to all mechanisms, rates
and methods of a replicate (paired design; respondent sets nested across
rates). Seeds: sample 600000 + r, uniforms 700000 + r (items 750000 + r),
bootstrap 800000 + r, imputation 900000 + r.

## 11. Imputation (`R/imputation.R`)

Evaluated with item non-response only (all sampled units respond), so that
the imputation effect is isolated. Methods: complete cases without reweighting (`cc_unadjusted`: units
missing the item dropped, the others keep their design weights; ratios
remain estimable, item totals would be biased down), complete cases with
reweighting (`cc`: item respondents reweighted within diploma, a
weighting-class adjustment for item non-response), ratio-mean imputation (global
weighted rate x parent), weighted-median rate, ratio imputation within
diploma classes (collapsed to neighbouring diplomas of the same family when
< 3 donors), random hot-deck within classes (donor drawn with probability
proportional to its weight; the donor's rate is transferred), multiple
imputation by approximate Bayesian bootstrap (M = 10; donors resampled with
replacement, then y ~ Binomial(parent, donor rate)).

* **Constraints.** Imputed counts are rounded to the nearest integer and
  bounded to [0, parent]; hence women <= enrolled, enrolled_year1 <=
  enrolled, interruptions <= enrolled, graduates <= candidates
  (`check_imputation_constraints()`, checked in the simulation and tests).
  Rounding moves a total by at most 0.5 per imputed unit.
* **Variance.** Single imputations: rescaled bootstrap with re-imputation
  in each replicate (Shao & Sitter 1996). The "naive" variance (imputed
  values treated as observed) is reported only as a diagnostic
  (`coverage_naive_variance`). Multiple imputation: Rubin's rules,
  T = Ubar + (1 + 1/M) B, df = (M - 1)(1 + 1/r)^2, r = (1 + 1/M) B / Ubar,
  within-imputation variance by bootstrap; t intervals.
* **Assumptions and limits of ABB + Rubin's rules here.** (i) ABB within
  diploma classes assumes the item is missing at random *within the class*
  (ignorable given the diploma); it is invalid by construction in the MNAR
  item scenarios. (ii) Donors are drawn with equal probability while the
  analysis is weighted: the imputation model ignores the design weights
  and the size dependence of the MAR item mechanism, so imputer and
  analyst models are not congenial (Meng 1994) and Rubin's variance can be
  biased in either direction (Kim, Brick, Fuller & Kalton 2006). (iii) The
  imputed rate is transferred and a binomial draw adds within-unit noise:
  the imputation model is "donor rate x parent", not a regression on
  covariates. (iv) The within-imputation variance comes from the same
  rescaled bootstrap (sampling phase only). (v) With M = 10 the
  between-imputation variance and Rubin's df are themselves noisy.
  Rubin's rules are therefore applied as a standard approximation, not as
  a validated variance estimator for this design.
* **mice** installs but cannot be loaded on the development machine (its
  dependency vctrs is blocked by Smart App Control); it was not used.

## 12. Correction of unit non-response (`R/nonresponse_adjustment.R`)

Only information available for respondents and non-respondents is used
(frame, design weights, response indicator). Weight chain
w_nr_i = w_design_i x a_i (respondents), 0 otherwise.

* **naive**: respondents treated as an unweighted SRS of the population
  (estimates N x mean for totals), SRS variance (1 - n_r/N) s2_z / n_r;
* **design**: a_i = 1 (no correction; totals biased by the response rate);
* **classes**: a_i = (sum of w_design in class) / (sum of w_design of
  respondents in class), classes = DROM/metropole x size class (8 classes),
  a class with < 3 respondents is merged with a neighbour (merges logged);
* **logistic**: design-weighted logistic regression (quasi-binomial) of R on
  log(1 + enrolled_prev), DROM and diploma family; a_i = 1 / max(p_hat_i,
  0.05); convergence and separation are recorded; a non-converged model is
  a failure (never silently replaced);
* **pscore**: weighting-class adjustment within quintiles of p_hat;
* **oracle**: a_i = 1 / p_true_i. Uses the simulated truth: benchmark
  only, never presented as applicable.

## 13. Calibration (`R/calibration.R`)

Chain: w_final_i = w_nr_i x g_i with w_nr from the response-class
adjustment; calibration equations sum_r w_final_i x_i = t_x; distance
functions of Deville & Sarndal (1992): linear F(u) = 1 + u, raking
F(u) = exp(u), logit bounded g in [0.4, 2.5] (survey rescales the starting
weights to the population size before applying the bounds).

| Method | Margins (frame only) | Function |
| --- | --- | --- |
| poststrat | programmes per diploma | `survey::postStratify` |
| raking | programmes per region group and per diploma | `survey::rake` |
| linear | region group + diploma + total of `enrolled_prev` | `survey::calibrate(calfun = "linear")` |
| logit | same, g in [0.4, 2.5] | `survey::calibrate(calfun = "logit")` |
| linear_aux_mid / _low | same with `enrolled_prev_mid` / `_low` | idem |
| linear_status_known | linear + number of private programmes (status assumed known in the frame, consistent in v2; the private share is then a margin and is not evaluated) | idem |

Region groups are fixed a priori (11 groups: 7 regions alone, Centre-Val de
Loire + Bourgogne-Franche-Comte, Bretagne + Pays de la Loire, PACA + Corse,
the five DROM together). A group or diploma with < 3 respondents is merged
with a neighbour, in the sample and in the population totals alike.
`margin_spec()` refuses any variable of interest of the current survey
(current enrolment, women, graduates...) as a margin. The current total
enrolment is the target and is never a margin.

**Cross-check.** For 10 samples x 2 scenarios, the weights of survey,
icarus (`icarus::calibration`, same margins and method) and a manual
Newton-Raphson implementation agree (`calibration_crosscheck.csv`).

## 14. Variance with replication (`R/replication.R`)

Rescaled bootstrap for stratified SRSWOR (Rao & Wu 1988; Rao, Wu & Yue
1992), B = 50: in stratum h, m_h = n_h - 1 draws with replacement,
lambda_h = sqrt(1 - f_h), replicate factor 1 - lambda_h + lambda_h
(n_h/m_h) r_i (>= 0; 1 in take-all strata); v = (1/B) sum_b
(theta_b - theta)^2. Replicates are drawn on the full sample (respondents
and non-respondents); the response-class / logistic adjustment is re-run
in every replicate and survey re-calibrates every replicate (replicate
design `svrepdesign(type = "other", scale = 1/B, rscales = 1, mse = TRUE)`).
No i.i.d. bootstrap of respondents is used. Checked against the analytic
stratified SRSWOR variance (ratio 0.88-1.08 on single samples with
B = 1 000). When a replicate calibration does not reach the margins, the
run gets **no variance and no CI** (recorded in `message`), rather than an
invalid one. Tolerances: relative margin residual <= 1e-6 for the point
weights, <= 1e-4 for each replicate (survey's IPF stops on a criterion on
the point weights; with `rake(maxit = 2000, epsilon = 1e-12)` converged
replicates are below 1e-5, whereas the replicates of bounded logit
calibrations that fail are above 2e-3). Coverage of a method is computed on
the runs that have a variance (`n_with_variance`): when that number is
small (logit), the coverage is conditional on the runs where every
replicate could be calibrated and is not comparable with the others.

**What this bootstrap does and does not represent (not a validated
variance).**

* *Sampling* is represented with the finite-population correction
  (lambda_h = sqrt(1 - f_h)).
* *Unit non-response* is a second random phase. Resampling sampled units
  together with their response indicator carries it into the replicates,
  but scaled by the same factor lambda_h^2 = 1 - f_h. The non-response
  component of the variance is therefore under-represented by about
  f_h (27 % here), and **entirely ignored in a take-all stratum**
  (lambda_h = 0, factor 1, response pattern fixed). There is no take-all
  stratum with n = 300 and proportional allocation, but the
  under-representation shows in the Monte Carlo (mean estimated / empirical
  variance below 1 for the non-response adjusted estimators whose variance
  is dominated by the response phase, e.g. linear calibration).
  Two-phase replication (no fpc on the response phase, or an explicit
  phase-2 term) would be needed; it was not implemented.
* *Estimation of the response model and of calibration* is represented
  (re-run in each replicate). *Item imputation* is re-run in each
  replicate (single imputation) or combined by Rubin's rules (ABB).
* The oracle's variance treats the true propensities as fixed.
* B = 50 gives a variance estimate with about 50 degrees of freedom;
  normal-quantile intervals ignore this.

## 15. Monte Carlo of phases 6-7

`scripts/run_nonresponse_calibration.R`: population v2, stratified SRSWOR
by diploma, n = 300 (proportional allocation, min 2), R = 500 replicates,
9 unit scenarios (MCAR / MAR / MNAR x 10 / 25 / 40 %) and 9 item scenarios,
B = 50, M = 10; `SPSO_FAST=1` gives R = 20, B = 20, M = 5. Runs in
parallel (PSOCK cluster) with one seed per replicate, so results do not
depend on the number of workers. Targets: total enrolment, share of women,
share of private programmes, success rate, interruption rate, year-1
share, and enrolment totals of the 11 experimental region groups (not the
18 administrative regions; `regional_estimation_comparison.csv` lists the
regions in each group). Measures: truth, mean,
bias, relative bias, empirical variance, RMSE, Monte Carlo standard error
of the bias and of the coverage, mean estimated variance / empirical
variance, coverage of 95 % intervals, numbers of successes and failures.
Failed runs are kept with status `failed` and their message; summaries are
computed on successful runs and report the failure counts.
Weight diagnostics: min, quantiles, max, mean, CV, n_eff = (sum w)^2 /
sum w^2, Kish design effect due to weighting 1 + CV^2 (not the total design
effect), extreme weights (> 3.5 x median), negative weights, adjustment
and g-factors, margin residuals, convergence.

## 16. SQLite database (phase 8, `R/database.R`, `sql/`)

`scripts/build_database.R` rebuilds `results/database/observatory.sqlite`
(not versioned) from the processed files and the R results:

* **Tables.** `ref_*` (diplomas incl. the aggregate `ALL`, geography, value
  statuses, long-series rows and breaks), `pub_*` (real data: national,
  regional and long-series long tables, and the R results on them),
  `sim_*` (synthetic population v2 and Monte Carlo summaries), `meta_*`
  (build settings without timestamp, table catalogue with the nature of
  each table, raw-file SHA-256 observed vs reference).
* **Constraints.** Primary and foreign keys (`PRAGMA foreign_keys = ON`),
  natural-key uniqueness, `value IS NULL` exactly when `value_status` is
  not `observed` (a suppressed cell can never hold a number; an observed
  zero is 0 with status `observed`), non-negative counts, `SYN-`
  identifiers and internal consistency for synthetic units, Monte Carlo
  success + failure = replicates.
* **Indicators in SQL** (`sql/indicators.sql`, CTE, joins, window
  functions) are compared with the R values stored in `pub_indicator_r`
  and `pub_series_annual_r` (relative tolerance 1e-9; both missing counts
  as agreement). **Integrity checks** (`sql/quality_checks.sql`) each
  return their violating rows; a build fails if any returns a row.
* **Idempotence.** The schema drops and recreates every object; the
  content hash of a rebuild in place and of a fresh build must equal the
  first one. Simulation tables are loaded only from a single definitive
  run (FAST outputs are refused).
