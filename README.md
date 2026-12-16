# Social Professions Statistical Observatory

[![ci](https://github.com/Gaith2000korchid/social-professions-statistical-observatory/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/Gaith2000korchid/social-professions-statistical-observatory/actions/workflows/ci.yml)

**Website:** [gaith2000korchid.github.io/social-professions-statistical-observatory](https://gaith2000korchid.github.io/social-professions-statistical-observatory/) · **Reports (French):** [statistical report](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/statistical_report.html) · [survey methodology](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/survey_methodology.html) · **Release:** [v1.0.0](https://github.com/Gaith2000korchid/social-professions-statistical-observatory/releases/tag/v1.0.0)

Reproducible R pipeline for the official statistics on **training for social
work professions in France** (DREES *enquête Écoles*). It covers:

- acquisition of the public files, with SHA-256 verification;
- harmonisation, quality control, indicators and reproduction of published
  figures;
- a long-term series analysis;
- a simulation study of non-response, imputation and calibration on a
  **synthetic** population;
- a validated SQLite database, and two Quarto reports.

## At a glance

| | |
| --- | --- |
| **What** | An end-to-end statistical production chain in R on French open data (DREES), from verified download to Quarto reports, plus a survey-methodology simulation study. |
| **Data** | Published aggregate tables only (no microdata). Raw and harmonised DREES files are rebuilt by the pipeline, not redistributed. The simulation uses a **synthetic** population. |
| **Methods** | Quality rules and anomaly register; reproduction of 45 published figures; Horvitz-Thompson / Hájek; MCAR / MAR / MNAR non-response; imputation (incl. ABB multiple imputation); post-stratification, raking, linear and logit calibration; rescaled bootstrap; 500-replicate Monte Carlo. |
| **Engineering** | `renv`, testthat suite (67 tests, 0 skipped with data required), SQLite database with SQL/R cross-check, integrity checks of the simulation, GitHub Actions workflow. |
| **Start here** | [Website](https://gaith2000korchid.github.io/social-professions-statistical-observatory/) and reports, in French ([statistical report](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/statistical_report.html), [survey methodology](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/survey_methodology.html)), [key results](#key-results-verified-on-the-outputs-of-this-repository), [limitations](docs/limitations.md). |

> **Status: phases 1-9 done locally** (sources, import and quality, public
> data analysis, synthetic population and sampling, non-response and
> imputation, weighting and calibration, SQL and reproducibility, reports).
> The GitHub Actions workflow **passes on Ubuntu 24.04**. Phase 10: public
> repository, GitHub Pages site and release v1.0.0 (2026-12-16). See
> [PROGRESS.md](PROGRESS.md) (in French).

This is a demonstration project. It does **not** reproduce the official DREES
weighting or non-response treatment, and its simulation results describe
methods on synthetic data, not real schools.

## Key results (verified on the outputs of this repository)

**Public data (DREES Écoles 2024 and long series 1967-2025)**

* 57 190 students enrolled in 2024 in 1 112 programmes; 82.6 % women;
  success rate at the examination 88.7 % (20 338 graduates / 22 921
  candidates). The long series gives 55 891 students in 2025 (-2.3 %).
* Of 45 figures published by DREES:
  - 40 are reproduced within rounding;
  - 1 is consistent with the stated lower bound ("more than 29 000");
  - 1 is not reproduced (2020-2023 change: +1.5 % against +0.2 % published,
    cause unknown);
  - 3 cannot be computed from the files.

  See [`drees_reproduction.csv`](results/tables/drees_reproduction.csv).
* 29 quality rules. The 2024 workbook shows 15 source anomalies and 5 minor
  discrepancies; all are kept as published and documented in the
  [anomaly register](docs/anomalies_register.md).

**Simulation (synthetic population, R = 500 replicates, B = 50 bootstrap
replicates, M = 10 imputations, n = 300)**

* Under MAR non-response, linear calibration on last year's enrolment has
  an empirical relative bias of the total ≤ 0.04 %, within Monte Carlo
  error (±0.05 %), and a relative RMSE of 1.1-1.3 %. This is an empirical
  result under a favourable design (the simulated MAR mechanism depends on
  that same auxiliary), not a proof of unbiasedness. Response-class reweighting leaves 1.0-4.6 % of bias, and the
  naive estimator 5-25 %.
* Under MNAR, every frame-based method keeps a bias that grows with the
  non-response rate (linear calibration: 0.4 / 1.3 / 2.4 % at 10 / 25 / 40 %).
* Variances are **not validated**. Under MCAR and MAR:
  - the rescaled bootstrap under-represents the response phase (variance
    ratio 0.68-0.87 for linear calibration, 0.98 with full response);
  - coverage of 95 % intervals is 0.87-0.94 for the corrected estimators.
* Bounded (logit) calibration failed in 274 of 4 500 runs. When it
  succeeds, it has a bootstrap variance only in a minority of runs (0-56
  per scenario), so its coverage is not interpretable.
* In 8 replicate × scenario cases at 40 % non-response, a region group had
  no respondent, so its estimate is 0 by construction. These cases are
  listed and are **not** presented as valid estimates.

**SQL.** 866 SQL/R comparisons agree (max difference 6e-14), 12 integrity
checks pass, and two builds give identical contents.

## Architecture

```mermaid
flowchart LR
  subgraph Sources
    S1[DREES Ecoles 2024 xlsx]
    S2[DREES long series xlsx]
  end
  S1 & S2 -->|01 download + SHA-256| RAW[data/raw<br/>not versioned]
  RAW -->|02 inventory<br/>internal xlsx reader| INT[data/interim]
  INT -->|03 harmonise + quality checks| PROC[data/processed<br/>long tables with value_status]
  PROC -->|phase 4| PUB[results/tables, figures<br/>indicators, DREES reproduction]
  PROC -->|published margins| POP[data/synthetic<br/>SYN- population]
  POP -->|phase 5| P5[sampling designs, HT / Hajek]
  POP -->|phases 6-7| MC[Monte Carlo: non-response,<br/>imputation, calibration]
  PROC & PUB & POP & MC -->|phase 8| DB[(SQLite<br/>pub_* / sim_* / ref_*)]
  DB --> CHK[SQL indicators, integrity checks,<br/>SQL vs R, idempotence]
  PUB & MC -->|phase 9| REP[Quarto HTML reports]
  TEST[testthat] -.-> PROC & MC & DB
```

Real data (`pub_*`) and synthetic data (`sim_*`) never share a table. Every
table is declared with its nature in `meta_table_catalog`, and an SQL check
enforces this.

## Installation

Requirements: R ≥ 4.6 (developed with 4.6.2), Quarto ≥ 1.4 for the reports,
and internet access for the first download. No paid software is needed.

```sh
Rscript -e "renv::restore()"      # locked package versions (renv.lock)
```

On Windows without Rtools, a locked version that CRAN no longer ships as a
binary makes the restore fail; dated Posit Package Manager snapshots solve
it (tested command in [docs/environment.md](docs/environment.md)).

On the Windows development machine, R is not on the PATH, and Smart App
Control blocks some package DLLs. The project works around this without
disabling any protection: it uses base R, an internal xlsx reader, and
specific binary builds. See [docs/environment.md](docs/environment.md).

## Reproduction

| Entry point | What it does | Time |
| --- | --- | --- |
| `Rscript scripts/run_tests.R` | test suite only (no download, no Monte Carlo) | < 1 min |
| `SPSO_FAST=1 Rscript scripts/run_all.R` | whole pipeline with a quick Monte Carlo written to `results/fast/` only (labelled "FAST - not for reporting"); the definitive results are untouched | minutes |
| `Rscript scripts/run_all.R` | whole pipeline including the definitive Monte Carlo (about 30 min of CPU per worker on 11 workers; wall time observed 35 min and 3.4 h, see `docs/limitations.md`), database, reports, tests | 45 min to 4 h |

The individual steps can be run separately:

| Step | Script | Output |
| --- | --- | --- |
| 01 | `scripts/01_download_raw.R` | raw files; SHA-256 checked against `config/sources.csv` (not downloaded again if present and valid) |
| 02 | `scripts/02_inventory_workbook.R` | `results/inventory/`, `data/interim/` |
| 03 | `scripts/03_harmonise_and_check.R` | `data/processed/`, `results/quality/` |
| 04 | `scripts/04_build_documentation.R` | data dictionaries, rule catalogue |
| 4 | `scripts/run_public_analysis.R` | indicators, long series, DREES reproduction, figures F01-F12 |
| 5 | `scripts/run_simulation.R` | synthetic population v1, designs, Monte Carlo of HT/Hájek |
| 6-7 | `scripts/run_nonresponse_calibration.R` | population v2, non-response, imputation, calibration, figures F14-F21 |
| 6-7 | `scripts/verify_monte_carlo.R` | integrity checks of the definitive Monte Carlo (completeness, uniqueness, empty region groups) |
| 6-7 | `scripts/redraw_figure_f20.R` | redraws figure F20 from its committed CSV (no Monte Carlo) |
| 8 | `scripts/build_database.R` | `results/database/` (SQLite file not versioned; check reports versioned) |
| 9 | `scripts/render_reports.R` | `reports/*.html` |

## Reports

* [`reports/statistical_report.html`](reports/statistical_report.html)
  (French): national and regional analysis of the 2024 data, historical
  trends, quality control, comparison with DREES figures.
* [`reports/survey_methodology.html`](reports/survey_methodology.html)
  (French): designs, HT and Hájek estimators, MCAR / MAR / MNAR mechanisms,
  imputation, non-response correction, calibration, Monte Carlo results,
  limits.

Both are self-contained HTML files (embedded figures, MathML formulas). They
only read files produced by the pipeline. They are published on GitHub Pages:
[statistical report](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/statistical_report.html),
[survey methodology](https://gaith2000korchid.github.io/social-professions-statistical-observatory/reports/survey_methodology.html)
(workflow `.github/workflows/pages.yml`, which deploys only `site/index.html`
and these two files).

## Data sources

| Source | Use |
| --- | --- |
| DREES, *La formation aux professions sociales - données Écoles 2024* (release of 31/10/2025) | 2024 indicators, national and regional |
| DREES, *séries longues 1967-2025* (release of October 2026) | historical analysis |

Both come from the DREES dataset
[`492_la-formation-aux-professions-sociales`](https://data.drees.solidarites-sante.gouv.fr/explore/dataset/492_la-formation-aux-professions-sociales/information/).
Their URLs and reference SHA-256 are in [`config/sources.csv`](config/sources.csv).
The raw files and their harmonised cell-level copies (`data/processed/`) are
not redistributed (no explicit reuse licence: see
[docs/data_reuse.md](docs/data_reuse.md)). Citation: *Source : DREES,
enquête Écoles 2024 / séries longues 1967-2025*.

## Methodology (summary)

* **Values keep their status.** Each value is stored as observed,
  suppressed (statistical confidentiality), not applicable or not
  available. An observed zero is distinct from a missing value. Suppressed
  cells are never imputed or reconstructed.
* **Source anomalies are reported, not corrected.** The only derived value is
  a conditional reconstruction, stored in a separate column and not used by
  default.
* **Synthetic population.** 1 112 programmes whose region × diploma enrolment
  equals the published values. The auxiliary "last year's enrolment" is
  *simulated from the current enrolment* (deflated by the published diploma
  trend, times lognormal noise), and `size_class` is cut from it: frame
  variables are thus correlated with the target by construction. In a real
  survey they would come from the previous wave, known before collection.
  The target itself is never used by an estimator or as a margin.
* **Methods compared.**
  - designs: stratified SRSWOR;
  - estimators: HT and Hájek;
  - non-response correction: response classes, logistic propensity,
    propensity-score classes;
  - imputation: ratio, hot-deck, ABB multiple imputation with Rubin's rules;
  - calibration: post-stratification, raking, linear and logit, computed with
    `survey` and cross-checked with `icarus` and a manual Newton solver
    (max weight difference 2.3e-7);
  - variance: rescaled bootstrap (Rao-Wu-Yue).

Details: [docs/methodology.md](docs/methodology.md). Limits:
[docs/limitations.md](docs/limitations.md).

## Tests and continuous integration

* `testthat`: 67 tests. They cover:
  - the xlsx reader and the parsers, checked against real cell values;
  - quality rules and indicators;
  - estimators, checked by exhaustive enumeration;
  - non-response, imputation and calibration;
  - database constraints, including negative tests (a key present on one
    side only is a mismatch);
  - the CI output comparison, absence of absolute paths, of duplicate
    function names and of parallel exports without an explicit environment.
* Last local run (2026-12-16, Windows): 397 of 398 expectations pass,
  0 skipped, 0 warnings. The 3 calibration tests that call `survey` fail
  because Smart App Control started blocking `survey.dll` on that day (see
  [docs/environment.md](docs/environment.md)); earlier the same day all 66
  tests then present passed. The Linux CI is not affected.
* With `SPSO_REQUIRE_DATA=1`, a data-dependent test fails instead of
  skipping.
* [`.github/workflows/ci.yml`](.github/workflows/ci.yml) (Ubuntu 24.04) runs:
  1. renv restore;
  2. download and SHA-256 check (raw files are never cached nor uploaded);
  3. harmonisation and quality checks, then comparison of the rebuilt public
     outputs with the committed ones (numeric tolerance 1e-8, text exact:
     `ci/compare_outputs.R`);
  4. statistical tests;
  5. synthetic population and quick Monte Carlo, integrity check of the quick
     run, and check that the synthetic outputs are reproduced and the
     definitive Monte Carlo results stay unchanged;
  6. SQLite build and validation;
  7. integration tests;
  8. comparison of the internal xlsx reader with readxl;
  9. Quarto rendering.

  First green run: 2026-12-16 (Linux: 62 + 5 tests, 423 expectations, 0
  failed, 0 skipped; readxl agrees on every cell value, see
  `ci/compare_readxl.R` for the 20 explained text-representation
  differences).

## Limitations

* Aggregated public tables only: no microdata, no reproduction of the
  official weighting.
* Simulation results depend on the simulated mechanisms and on a synthetic
  population.
* Bootstrap variances are not validated: the non-response phase is
  under-represented.
* Regional estimates cover 11 experimental groups, not the 18 regions.
* Not yet validated on Linux:
  - the CI;
  - the comparison of the internal xlsx reader with readxl;
  - the comparison with `mice`.

Full list: [docs/limitations.md](docs/limitations.md).

## Skills demonstrated

The project actually executes the following tools and methods:

* **R programming in base R:** a dependency-light xlsx reader, and
  data-quality rules with an explicit status for every value.
* **Survey statistics:**
  - stratified designs;
  - HT and Hájek estimators with linearised variances;
  - non-response modelling;
  - imputation, including multiple imputation with Rubin's rules;
  - calibration with `survey` and `icarus`;
  - replication variance;
  - Monte Carlo evaluation with Monte Carlo errors.
* **SQL (SQLite through DBI/RSQLite):**
  - a constrained schema (keys, CHECK constraints, indexes);
  - CTEs and window functions;
  - integrity checks, and automated comparison with R.
* **Reproducibility:**
  - `renv`;
  - checksum-verified inputs;
  - idempotent builds;
  - `testthat`, with negative tests;
  - Quarto reports.

The GitHub Actions workflow runs on Linux only. `mice` and
`ggplot2` were not used, because they could not be loaded on the
development machine.

## Repository layout

```text
config/      sources (URLs, SHA-256), DREES figures to reproduce
R/           functions (no side effects when sourced; loaded by R/io.R)
scripts/     pipeline steps, entry points run_all.R and run_tests.R
sql/         schema.sql, indicators.sql, quality_checks.sql
reports/     Quarto sources (.qmd), shared helpers, rendered HTML
site/        landing page of the GitHub Pages site
tests/       testthat suite
ci/          CI-only helpers (comparison of outputs with tolerance, readxl comparison)
data/        raw, interim, processed (not versioned, rebuilt by 01-03) | synthetic
results/     inventory, quality, tables, figures, metrics, database
docs/        sources, methodology, limitations, environment, dictionaries, anomalies
```

## Licence

The original code and documentation are released under the
[MIT licence](LICENSE) (copyright 2026 Gaith Korchid). The licence does
**not** cover third-party data: DREES values quoted in the derived results,
figures and reports remain under the DREES reuse conditions (source and date
of last update cited, no alteration). See [NOTICE.md](NOTICE.md) for the
attribution and [docs/data_reuse.md](docs/data_reuse.md) for the treatment
of each category of file.
