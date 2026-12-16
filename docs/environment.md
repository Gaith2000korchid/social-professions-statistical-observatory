# Development environment

Checked on 2026-12-16 on the development machine.

| Component | Status |
| --- | --- |
| OS | Windows 11 Home 10.0.26300 |
| PowerShell | Windows PowerShell 5.1 (no PowerShell 7 / `pwsh`) |
| R | 4.6.2 (ucrt), installed in `C:\Program Files\R\R-4.6.2`, **not on PATH** |
| Rtools | not installed (not needed: binary packages only) |
| Git | 2.53.0.windows.2 |
| Quarto | 1.11.9 (on PATH) |
| VS Code | 1.150.0 (`code` on PATH) |
| renv | 1.3.1, project library, **global cache disabled** for this project |

## R not on PATH

`Rscript` is not found from a shell. Either call it with its full path or add
`C:\Program Files\R\R-4.6.2\bin` to the *user* PATH (Windows settings >
Environment variables). The project does not modify the PATH itself.

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" scripts/run_all.R
```

## Windows Smart App Control blocks some package DLLs

Smart App Control is enabled in enforcement mode
(`HKLM:\SYSTEM\CurrentControlSet\Control\CI\Policy\VerifiedAndReputablePolicyState = 1`).
It refuses to load unsigned DLLs without cloud reputation:
`LoadLibrary failure: Une strategie de controle d'application a bloque ce fichier.`

Observed on 2026-12-16 (binary packages for R 4.6):

* blocked from both CRAN and Posit Package Manager (PPM): `readxl`, `openxlsx`,
  `openxlsx2`, `tidyxl`, `data.table`, `zip`, `dplyr`, `tibble`, `tidyr`,
  `purrr`, `diffobj`, `nanonext` (nanonext loaded in a later attempt);
* loadable: `xml2` (copy from the user library), `digest`, `jsonlite`,
  `rlang`, `glue`, `stringi`, `testthat`, `brio`, `magrittr`, `utf8` (PPM
  builds), `cli`, `processx` (user library copies);
* the decision depends on the exact binary (hash) and was not fully stable
  between attempts (e.g. `vctrs`, `fs` and `ps` were loadable in one copy and
  blocked in another).

The policy was **not** disabled or bypassed. Consequences for the design:

1. Excel files are read by a small, tested reader (`R/xlsx_reader.R`) built on
   `utils::unzip()` + `xml2` instead of readxl.
2. Data manipulation uses base R only (no dplyr/tidyr).
3. renv's global cache is disabled for this project (`renv::settings$use.cache(FALSE)`),
   and packages were installed from the sources whose binaries load:
   `xml2`, `digest`, `jsonlite` and the testthat runtime dependencies from the user
   library (`renv::hydrate`), `testthat`, `brio`, `magrittr`, `utf8` from PPM.
   `renv.lock` records the repository of each package.

On another machine without Smart App Control, `renv::restore()` is sufficient.
If Smart App Control blocks a package after a restore, the error message above
identifies it; the remedies are to try another binary build (CRAN vs PPM) or
to switch Smart App Control off (an irreversible OS-level decision for the
machine owner, not taken here).

## Clean restore test (2026-12-16, Windows)

The versioned files only were copied to an empty temporary folder, and
`renv::restore()` was run there with an empty library and the cache disabled
(no package taken from this machine).

* With the lockfile repository alone (CRAN), the restore **failed**:
  `processx` 3.9.0 is no longer offered as a Windows binary by CRAN (a newer
  version replaced it), so renv tried to compile it and stopped on `make`
  (Rtools is not installed). renv rolled back the whole installation.
* With dated Posit Package Manager snapshots, which keep Windows binaries of
  older versions, the restore **succeeded** (57 binary packages, none built
  from source, lockfile synchronised):

  ```r
  renv::restore(repos = c(
    PPM_DEC = "https://packagemanager.posit.co/cran/2026-12-10",
    PPM_NOV = "https://packagemanager.posit.co/cran/2026-11-15",  # processx 3.9.0
    CRAN    = "https://cloud.r-project.org"))
  ```

  **But the restored library is not usable on this machine:** Smart App
  Control blocked `survey.dll` in the new folder ("Une stratégie de contrôle
  d'application a bloqué ce fichier"), although the file is byte-identical
  (same MD5) to the one that had loaded in the project library. The block
  is not tied to the package version. The calibration
  tests and the Monte Carlo therefore cannot run from a clean restore on this
  machine; no protection was changed to work around it.
* A few minutes later, the **same `survey.dll` in the project library** was
  blocked too (it had loaded earlier that day), as was `processx.dll`;
  `htmltools` and `rmarkdown` were already blocked. All other packages
  still load. Since then, on this machine, the calibration tests that call
  `survey`, the Monte Carlo (definitive and quick) and the cross-check with
  `survey` cannot run. The committed results are unaffected; the Linux CI is
  the place where these steps run next. Possible remedies (another binary
  build of `survey`, an exception decided by the machine owner) were not
  tried without approval.
* On Linux (CI), source builds are possible, so a missing binary only makes
  the restore slower.

## Packages for phases 6-7 (checked 2026-12-16)

| Package | Version | Source | Loads | Use |
| --- | --- | --- | --- | --- |
| survey | 4.5 | PPM binary (CRAN binary blocked) | yes | replicate designs, `postStratify`, `rake`, `calibrate` |
| Rcpp | 1.1.2 | PPM binary (CRAN binary blocked) | yes | dependency of survey |
| minqa | 1.2.8 | PPM binary (CRAN binary blocked) | yes | dependency of survey |
| RcppArmadillo | 15.8.0-1 | PPM | no (blocked) | LinkingTo only for survey: not needed at run time |
| Matrix, survival, lattice, mitools, numDeriv, DBI | - | CRAN | yes | dependencies |
| icarus | 0.3.4 | CRAN | yes | calibration cross-check |
| mice | 3.20.0 | PPM | **no** (`vctrs.dll` blocked) | not used; not recorded in `renv.lock` |
| ggplot2 | - | - | no (vctrs, S7 blocked) | not used (base graphics) |

survey and icarus were actually executed (smoke tests, Monte Carlo and
tests); mice was not.

## Packages for phases 8-9 (checked 2026-12-16)

| Package | Version | Source | Loads | Use |
| --- | --- | --- | --- | --- |
| DBI | 1.4.0 | CRAN | yes | database interface |
| RSQLite | 3.54.1 (SQLite 3.54.1) | PPM binary | yes | SQLite database (`R/database.R`) |
| bit, bit64, blob, memoise, cachem, fastmap, cpp11 | - | PPM / CRAN | yes (bit64 CRAN binary blocked, PPM binary loads) | RSQLite dependencies |
| knitr | 1.52 | PPM binary | yes | runs the R chunks of the reports |
| rmarkdown | 2.32 | PPM binary | **no** (`htmltools.dll` blocked) | needed by Quarto's knitr engine |

Because rmarkdown cannot be loaded here, `scripts/render_reports.R` uses a
fallback route on this machine: `knitr::knit()` runs the `.qmd` chunks into
`reports/_knit/*.md`, then Quarto 1.11.9 renders that markdown to HTML. The
normal route (`quarto render reports/*.qmd`) is used automatically wherever
rmarkdown loads (e.g. the Linux CI). `vctrs` 0.7.4 (a blob dependency) is
recorded in `renv.lock`; this binary loads here (another vctrs binary was
blocked earlier: the decision depends on the exact build).

readxl is not recorded in `renv.lock` (its DLL is blocked here): the CI job
installs it on Linux to run `ci/compare_readxl.R` (folder excluded from
renv's dependency scan by `.renvignore`).

## WSL

WSL2 with Ubuntu 26.04.1 LTS is installed and running (Git 2.53, 12 cores),
but **R is not installed** there and `sudo` requires a password. A
user-level, isolated R environment (micromamba in the home directory) was
considered but not installed: the action was refused by the session's
permission rules, and it needs the owner's explicit authorisation. All
results of this project were produced with R 4.6.2 for Windows. Remaining
Linux validation: full pipeline + tests, ggplot2, readxl comparison, mice.
