# Source: DREES long series 1967-2025

| Field | Value |
| --- | --- |
| Publisher | DREES (Direction de la recherche, des etudes, de l'evaluation et des statistiques) |
| Dataset | `492_la-formation-aux-professions-sociales` (same dataset as the 2024 workbook) |
| Attachment | `la_formation_aux_professions_sociales_series_longues_1967_2025xlsx` |
| Local file | `data/raw/drees_series_longues/formation_professions_sociales_series_longues_1967_2025.xlsx` (not tracked) |
| Size / SHA-256 | 141 849 bytes / `d6ff4ade7580fe38777881f9c99fc57bc8ecb7b53d82dee367fd4c9c115e14cc` (reference in `config/sources.csv`) |
| Vintage | "octobre 2026 : ajout des donnees sur l'annee 2025" (sheet *Sommaire*, update history) |
| Citation | *Source : DREES, enquete Ecoles, series longues 1967-2025.* The graduates sheet cites "Drees, enquete Ecoles 1982-2025 ; SESI" (SESI presumably covers 1967-1981, before the survey existed; not stated explicitly). |

## Structure (9 sheets)

| Sheet | Content | Years | Unit |
| --- | --- | --- | --- |
| Sommaire | contents, scope, update history, warnings | - | - |
| Descriptif des formations | diploma descriptions | - | - |
| Chrono formations | number of programmes (formations) | 1982-2025 | count |
| Chrono Inscrits 1A | year-1 enrolment | 1982-2025 | count |
| Chrono Inscrits totaux | total enrolment | 1982-2025 | count |
| Chrono taux interruption 1A | interruption rate, year-1 students | 2011-2025 | % |
| Chrono taux interruption (trailing space in the name) | interruption rate, all students | 2011-2025 | % |
| Chrono diplomés | graduates excluding VAE and reduced schooling; column B = creation date | 1967-2025 | count |
| Chrono proportion femmes | share of women among graduates | 1991, 1995, 1998-2025 | % |

Layout common to the 7 "Chrono" sheets: title (A1), source (A3), scope (A4),
notes (A5 in the rate sheets), a header row of years (row 6, or row 8 in the
rate sheets), one row per level subtotal / diploma / DEAES specialty, a final
"Ensemble" row, then numbered footnotes. Codes: "-" (not applicable), "s."
(statistical confidentiality, from 2021 results), empty cells (diploma not
created, not in scope, or extinct). The parser (`R/parse_series.R`) finds the
header row from the data (first row with at least three year-like cells),
stops on any unknown row label, and keeps empty cells as explicit records.

## Nomenclature

* Level blocks: Niveau 3 (AMP, CAFAD/AVS, AES with 3 specialties, Assistant
  familial), Niveau 4 (TISF, Moniteur educateur), Niveau 5 (ETS, ES, EJE,
  CESF, ASS until 2020), Niveau 6 (the same five from 2021, DPF, MJPM,
  Mediateur familial, CAFERUIS), Niveau 7 (CAFDES, DSTS/DEIS).
* The five diplomas reclassified in 2021 appear twice (level-5 rows until 2020,
  level-6 rows from 2021); `series_by_diploma()` merges them into one series
  per diploma code and stops if both rows carry a value for the same year.
* Historical codes used by the project: `DEAMP` (aide medico-psychologique),
  `DEAVS` (CAFAD until 2004, then DEAVS), `DEIS` (row DSTS until 2006).

## Breaks of scope and definition (`data/processed/series_longues_breaks.csv`)

| Id | Break |
| --- | --- |
| B_NO_SURVEY_2001 | No survey in 2001 |
| B_DETISF_1999 | Travailleuse familiale (from 1991) becomes DETISF in 1999 |
| B_DEAVS_2004 | CAFAD replaced by DEAVS |
| B_DEIS_2006 | DSTS (level 6) replaced by DEIS (level 7) |
| B_CESF_SCHOOL | One CESF school removed 2006 to 2019/2020 |
| B_DEAES_2016 | AMP and AVS replaced by AES; 7-year extinction for remaining candidates |
| B_DEAES_SPECIALTIES | Specialty detail 2018-2020 only; may exceed the AES total |
| B_DPF_MJPM_2020 | DPF and MJPM enter the survey scope in 2020 |
| B_LEVEL_2021 | ETS, ES, EJE, CESF, ASS move from level 5 to level 6 |
| B_RATE_DEFINITIVE_2022 | Interruption rates: definitive interruptions from 2022 |

Consequences applied in the analysis:

* Totals are compared over time on a **constant scope excluding DPF and MJPM**
  (`total_excl_dpf_mjpm`); the all-diploma total is reported separately.
* Level subtotals 5 and 6 are **not** compared across 2020-2021; diplomas are
  followed individually instead.
* Interruption rates before and after 2022 are not compared (figure F09 does
  not join the two periods).
* Changes are computed between consecutive available years; 2000-2002 spans
  two years (`years_between = 2`).
* The analysis horizon is 2024 (2025 values are kept in the tables).

## Revisions noted in the update history

* January 2024: ES enrolment 2022 corrected from 14 595 to 14 619 (and the
  level and overall totals).
* November 2023: revisions of 2021 (Corse, ES enrolment and interruption rate).
* December 2022: correction of a sum error for 2015 (AVS year 1 and totals).
* November 2022: revision of 2020 MJPM enrolment and graduates.
* Observed by this project: the 2024 interruption rates differ slightly from
  the 2024 workbook (see `docs/anomalies_register.md`, SL-R1).
