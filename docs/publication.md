# Publication plan (prepared, not executed)

Nothing in this file has been run. Creating the repository, committing,
pushing, tagging, releasing and configuring GitHub Pages all require explicit
approval. `<owner>` stands for the GitHub account that will host the
repository.

## Repository

* Name: `social-professions-statistical-observatory`
* Description (English, 350 characters max):
  > Reproducible R pipeline on French official statistics for social work
  > training (DREES): verified download, quality control, indicators,
  > SQLite cross-check, Quarto reports, and a Monte Carlo study of
  > non-response, imputation and calibration on synthetic data.
* Topics: `r`, `official-statistics`, `survey-methodology`,
  `survey-sampling`, `calibration`, `nonresponse`, `imputation`,
  `monte-carlo-simulation`, `reproducible-research`, `renv`, `quarto`,
  `sqlite`, `open-data`, `data-quality`, `testthat`, `france`
* Licence: none until approved. Proposal: MIT for the original code only
  (see `docs/data_reuse.md`).

## What is versioned and what is not

`.gitignore` decides. The versioned set is the output of
`git ls-files -o --exclude-standard` before the first commit (list and sizes
in the audit report). Excluded on purpose:

| Excluded | Reason |
| --- | --- |
| `PROJECT_PLAN.txt` | personal document |
| `data/raw/**/*.xlsx` | DREES source files (rebuilt by `01_download_raw.R`, SHA-256 checked) |
| `data/interim/`, `data/processed/`, `results/inventory/cell_comments.csv`, `results/tables/series_by_diploma.csv` | cell-level copies of DREES tables or text, rebuilt by the pipeline |
| `renv/library/` and other renv local folders | machine-specific package library |
| `results/metrics/*.rds` | 23 MB replicate-level Monte Carlo output |
| `results/database/*.sqlite` | rebuilt by `build_database.R` |
| `results/fast/` | quick-mode outputs, never definitive |
| `reports/_knit/`, `reports/*_files/`, `reports/.quarto/` | rendering intermediates |
| `.Rhistory`, `.RData`, `.Renviron`, `.env`, keys | local or secret files |

## First commit (to run only after approval)

```sh
# from the project root, on branch main (no commit exists yet)
git status --short --ignored | grep -E "PROJECT_PLAN|\.xlsx|\.sqlite|\.rds|renv/library|data/processed"   # all must show "!!"
git add -A
git status --short | wc -l            # expected: the number of files listed in the audit report
git diff --cached --stat | tail -1
git commit -m "Social Professions Statistical Observatory: pipeline, simulation study, reports"
```

Then create the remote and push (approval required):

```sh
gh repo create <owner>/social-professions-statistical-observatory --public \
  --description "Reproducible R pipeline on French official statistics for social work training (DREES): verified download, quality control, indicators, SQLite cross-check, Quarto reports, and a Monte Carlo study of non-response, imputation and calibration on synthetic data." \
  --source . --remote origin --push
gh repo edit <owner>/social-professions-statistical-observatory \
  --add-topic r,official-statistics,survey-methodology,survey-sampling,calibration,nonresponse,imputation,monte-carlo-simulation,reproducible-research,renv,quarto,sqlite,open-data,data-quality,testthat,france
```

The push starts the CI workflow (`.github/workflows/ci.yml`). Follow it with
`gh run watch`. Its first run is the first real validation on Linux.

## Release v1.0.0 (only if the CI run succeeds)

```sh
gh run list --workflow ci --limit 1          # status must be "completed / success"
git tag -a v1.0.0 -m "v1.0.0"
git push origin v1.0.0
gh release create v1.0.0 --title "v1.0.0" --notes-file docs/release_notes_v1.0.0.md \
  reports/statistical_report.html reports/survey_methodology.html
```

Release notes (to save as `docs/release_notes_v1.0.0.md` at that time):

> **v1.0.0: first public version**
>
> * Pipeline from the DREES open-data files (school survey 2024, long series
>   1967-2025): SHA-256-verified download, internal xlsx reader,
>   harmonisation with value status, 29 quality rules, anomaly register.
> * 2024 indicators and reproduction of 45 published DREES figures (40
>   reproduced, 1 consistent with a lower bound, 1 not reproduced, 3 not
>   computable).
> * Synthetic population and simulation study (500 replicates): MCAR / MAR /
>   MNAR non-response, imputation, response-class and propensity
>   reweighting, post-stratification, raking, linear and logit calibration,
>   rescaled bootstrap. Variances are not validated (see limitations).
> * SQLite database with SQL/R cross-check; two Quarto reports (French).
> * Validated by the CI run `<run URL>` on Ubuntu 24.04. Raw and harmonised
>   DREES files are not distributed; the pipeline downloads and rebuilds them.

## Reports on GitHub Pages (not configured)

GitHub shows `.html` files as source. Two options, both to be set up only
after approval:

1. **Deploy from branch (simplest).** Settings > Pages > Source: *Deploy
   from a branch*, branch `main`, folder `/ (root)`. Add an empty
   `.nojekyll` file at the root so that the files are served as they are.
   The reports are then at
   `https://<owner>.github.io/social-professions-statistical-observatory/reports/statistical_report.html`
   and `.../reports/survey_methodology.html`. Everything in the repository
   becomes browsable on the site, which adds nothing that the public
   repository does not already show.
2. **Pages workflow.** A separate workflow copies only `reports/*.html` and
   an index page into a Pages artifact (`actions/upload-pages-artifact`,
   `actions/deploy-pages`), with `pages: write` and `id-token: write`
   permissions limited to that workflow. More control, more configuration.

Recommended: option 1, then add the two URLs to the README "At a glance"
table.
