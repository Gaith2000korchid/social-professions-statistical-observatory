# Limitations

## Data

* **Aggregated data only.** The public files are tables, not microdata. No
  individual record is available, and the official DREES weighting or
  non-response treatment cannot be reproduced.
* **Interruption rates** cannot be recomputed: their denominator (semester
  enrolment proxy) is not published. They are reported as published.
* **Establishments** are not counted in these files; only programmes
  (*formations*) are. The two are never treated as equivalent.
* **Confidentiality.** 2 860 cells of the 2024 workbook and 32 cells of the
  long series are suppressed ("s."). Indicators depending on them are not
  computed; nothing is reconstructed.
* **VAE.** The VAE tables mix two administrative sources (DGCS/ASP and
  DEPP); CAFDES VAE data are not available ("n.d"). The VAE total is the sum
  of the available diplomas (a lower bound).
* **Source anomalies** (anomaly register, A1-A5 and SL-A1 to SL-A4) are kept
  as published. In particular the long series contain a probable error for
  DEEJE enrolment in 1991 that propagates to the level-5 and overall totals
  of that year.
* **Vintages.** The long series (October 2026) revise the 2024 interruption
  rates slightly compared with the 2024 workbook. The press release on the
  2024 data predates the 2025 data. **The detailed 2025 workbook ("données
  Ecoles 2025") was published by DREES on 29/10/2026**, with the long series
  used here; this project analyses the detailed 2024 workbook and does not
  use the 2025 one (only the long series give 2025 values).
* **Not reproduced.** The press-release change in enrolment 2020-2023
  (+0.2 %) is not reproduced from the current series (+1.5 % all diplomas,
  +1.4 % excluding DPF/MJPM); the cause (earlier vintage or another
  definition) is unknown. Three changes involving 2023 VAE and
  reduced-schooling counts cannot be computed from the downloaded files.
* **Series breaks** (DPF/MJPM 2020, level reclassification 2021, rate
  definition 2022, AES 2016, no survey in 2001) restrict comparisons; see
  [source_series_longues.md](source_series_longues.md).

## Synthetic population and sampling

* The population is a **methodological device**: unit-level values are
  random draws. Only published aggregate margins are reproduced. Any
  conclusion is about the estimators, not about real schools.
* Modelling assumptions without published support: number of programmes
  per establishment (2.5 on average), lognormal size distribution (CV 0.6),
  beta-binomial heterogeneity (precision 30), capacity margin, auxiliary
  noise. They are documented in `population_parameters.json` and can be
  changed.
* In population v1 (phase 5) legal status is drawn per unit, so 142 of 406
  synthetic establishments mix statuses. Population v2 (phases 6-7) gives
  every establishment a single status with the same exact margins, at the
  cost of more establishments (450): the number of programmes per
  establishment is itself an unpublished assumption.
* The designs (SRSWOR and stratified SRSWOR by diploma) are experiments, not
  the DREES survey design (the Ecoles survey is exhaustive).
* Phase 5 variance formulas assume stratified SRSWOR with design weights;
  phases 6-7 use a rescaled bootstrap that re-runs non-response adjustment
  and calibration, but B = 50 replicates give a noisy variance per sample.
* Phase 5 domain estimates are produced without variance; phase 7 regional
  totals (11 region groups) have bootstrap variances, but small groups
  (DROM, ~45 programmes) have few respondents.

## Non-response, imputation and calibration (phases 6-7)

* All mechanisms are **simulated** with chosen parameters (documented in
  `docs/methodology.md`, section 10). Results show how the methods behave
  under these assumptions, not how DREES data behave. The real Ecoles
  survey's non-response is not known from the public files.
* **MNAR**: no method using only frame information removes a bias caused by
  response depending on the unobserved values; reweighting and calibration
  reduce it when the auxiliaries are correlated with those values, but a
  residual bias remains. Only the oracle (true propensities, unknown in
  practice) removes it.
* The MAR logistic model includes the true MAR covariates (size and DROM),
  which favours it; under real non-response the model would be misspecified
  to an unknown degree. Likewise, the simulated MAR mechanism depends on
  `enrolled_prev`, the very auxiliary used by linear calibration: the
  near-zero empirical bias of calibration under MAR reflects this favourable
  configuration (and is an empirical result within Monte Carlo error, not a
  proof of unbiasedness).
* **Auxiliaries are simulated from the target.** `enrolled_prev` (and its
  `_mid` / `_low` versions) is generated as current enrolment / (1 +
  published diploma trend) x lognormal noise, and `size_class` is cut from
  it. The frame is therefore correlated with the target by construction, at
  a level chosen by the experimenter; in a real survey these variables
  would come from the previous wave, known before collection, and their
  relation with current values is unknown. The MNAR "growth" term
  log((1 + enrolled) / (1 + enrolled_prev)) equals, up to the diploma trend,
  minus the noise of `enrolled_prev`: MNAR selection partly acts on the
  calibration auxiliary's error, which explains why noisier auxiliaries
  show a smaller MNAR bias (an artefact of the design, not a general
  result).
* Bounded (logit) calibration may be infeasible for some bootstrap
  replicates; such runs are reported without variance (no invented CI),
  and the logit coverage is computed only on the minority of runs where
  every replicate could be calibrated (conditional, not comparable).
* **Variances are not validated.** The rescaled bootstrap applies the
  sampling fpc to the response phase too, so the non-response component
  of the variance is under-represented (by about f_h, and entirely in a
  take-all stratum). In the definitive Monte Carlo (R = 500), the mean
  estimated / empirical variance ratio of the total under MCAR and MAR is
  0.68-0.87 for linear calibration and 0.82-0.94 for raking, against 0.98
  with full response; coverages of the corrected estimators without
  material bias lie around 0.87-0.94 instead of 0.95. Propensity-score
  classes are the exception (ratio 0.96-1.07). A two-phase replication
  method is still to be implemented. The results were not tuned to reach
  0.95.
* Multiple imputation by ABB with Rubin's rules is an approximation here
  (unweighted donors vs weighted analysis, MAR within class assumed,
  M = 10): see `docs/methodology.md`, section 11.
* Regional results concern 11 **experimental region groups** (several
  small regions pooled, the five DROM together), not the 18 administrative
  regions. With n = 300 some groups have few respondents. At 40 %
  non-response a group had no respondent in 8 replicate x scenario cases
  (7 for the DROM group, 1 for Normandie under MNAR), for every method:
  the estimate is then 0 by construction. **Such a 0 is not evidence of
  zero enrolment** and its bootstrap interval [0, 0] is not a valid
  interval; the cases are listed in
  `results/tables/regional_zero_respondent_cases.csv` and count as
  non-coverage. In production such a domain estimate would be suppressed
  or pooled, not published.
* Imputation is evaluated with item non-response only; combined unit + item
  non-response is not run in the Monte Carlo.
* Imputation classes and response classes are simple (diploma; DROM x size
  class); no model selection was performed.
* mice (multiple imputation by chained equations) could not be loaded:
  multiple imputation uses an approximate Bayesian bootstrap written in
  base R. A mice comparison remains to be done on another system.
* None of these methods is ever applied to real DREES tables, and never to
  cells under statistical confidentiality ("s."): the functions refuse
  non-synthetic input.

## Environment

* Windows Smart App Control blocks the compiled code of several CRAN
  packages (readxl, dplyr, vctrs, ggplot2...). The project uses base R, an
  internal xlsx reader (unzip + xml2) and base graphics. A comparison of the
  internal reader with readxl on another operating system is planned for the
  final audit.
* testthat's diff display (waldo/diffobj) cannot load its DLL on this
  machine: a failing expectation is reported, but without the detailed diff.
* survey 4.5 and its compiled dependencies load only from the Posit Package
  Manager binaries (the CRAN binaries of survey and Rcpp are blocked);
  icarus 0.3.4 loads. mice 3.20.0 installs but cannot load (vctrs blocked).
* **Linux validation pending.** WSL2 (Ubuntu) is available but has no R;
  installing an isolated R toolchain there (user-level, without sudo) was
  not authorised. Everything was run under R 4.6.2 for Windows. A GitHub
  Actions workflow (`.github/workflows/ci.yml`, Ubuntu 24.04) is written
  for the full pipeline, tests, quick simulation, SQLite build, readxl
  comparison and Quarto rendering, but it **has not been executed on
  GitHub yet** (no remote repository). Still to validate on Linux: that
  workflow, ggplot2, mice comparison of the multiple imputation.
* **Reports.** rmarkdown cannot be loaded here (`htmltools.dll` blocked):
  the reports are rendered by `knitr::knit()` then `quarto render` on the
  markdown (`scripts/render_reports.R`). The native Quarto route is used
  where rmarkdown loads. Formulas are rendered as MathML (no network
  needed to view the HTML).
* **Monte Carlo run time.** The definitive run took 35 min the first time
  and 3.4 h the second. Each of the 11 workers of the second run used about
  30 min of CPU time, so the longer wall time does not come from the
  computation (the stricter raking tolerance included); the machine was
  probably throttled or asleep (not demonstrated).
* **Figure F20 (regional RMSE).** Its legend used to overlap the bars of the
  DROM group. It was redrawn on 2026-12-16 from its existing data file by
  `scripts/redraw_figure_f20.R` (legend in the top margin), without
  rerunning the Monte Carlo; the CSV is unchanged (checked by MD5).
* **Figure language.** Figures carry English labels (they are shared with
  the English README); the report captions are in French.
