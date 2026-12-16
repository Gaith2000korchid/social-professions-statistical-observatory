# Source: DREES "Ecoles" survey 2024 - social work training

## Provenance

| Field | Value |
| --- | --- |
| Publisher | DREES (Ministry of Health and Solidarity statistical office), publisher field `DREES/OSOL/BCL` |
| Survey | *Enquete annuelle aupres des ecoles de formation aux professions sociales* ("enquete Ecoles"), yearly since 1983 |
| Dataset | `492_la-formation-aux-professions-sociales` on data.drees.solidarites-sante.gouv.fr (Opendatasoft), metadata modified 2026-10-29 |
| File | attachment `la_formation_aux_professions_sociales_donnees_ecoles_2024_xlsx`, title "La formation aux professions sociales - donnees Ecoles 2024.xlsx" |
| Release | data release of 31/10/2025, "Baisse du nombre d'inscrits en premiere annee et du nombre de diplomes dans les formations aux professions sociales en 2024" |
| Downloaded | 2026-12-16T10:45:18Z, 220 267 bytes, SHA-256 `398d5377b53875e8f6713c135ce96bb99c5186362a0206c40ed015d80c0bba2f` |
| Licence | not stated (data.gouv.fr: `notspecified`); attribution "Source : DREES, enquete Ecoles 2024" kept in every table |

The full provenance record is `data/raw/drees_ecoles_2024/*.provenance.json`; the
reference SHA-256 that every later download or run must match is tracked in
`config/sources.csv`. Reuse conditions: `docs/data_reuse.md`.
The same dataset also offers files for 2011-2023, 2025 and a long series
1967-2025. They are out of scope for Lot A and were not downloaded.

## Real structure of the workbook

38 visible sheets, 13 848 non-empty cells, 1 421 merged ranges, 20 formulas
(row sums in "VAE totale", with cached values), 1 threaded comment. Details:
`results/inventory/sheet_inventory.csv`.

| Role | Sheets | Layout |
| --- | --- | --- |
| documentation | `Sommaire`, `Descriptif des formations` | Text; table of contents, warnings, diploma descriptions (duration, admission, level) |
| national by diploma | `TOTAL` + 15 sheets named by diploma code (`DEAES`, `DEAF`, `DEME`, `DEES`, `DETISF`, `DEEJE`, `DEETS`, `DECESF`, `DEASS`, `MJPM`, `DPF`, `DEMF`, `CAFERUIS`, `CAFDES`, `DEIS`) | A vertical stack of 8 presentation tables (enrolment, interruptions, definitive interruptions, reasons, diplomas, selection, legal status, funding). Row offsets vary between sheets (an extra Parcoursup row for DEES, DEEJE, DEETS, DEASS and TOTAL). 13 diploma sheets end with a regional VAE table whose columns depend on the source (DGCS/ASP: 6 columns; DEPP survey n. 62: 3 or 4 columns) |
| regional | `VAE totale` + 19 `Reg ...` sheets | One indicator per sheet: rows = geographies, columns = 15 diplomas + Total. Header row at row 6, 7 or 8. DROM are given individually (20 rows) for counts but grouped into "Antilles-Guyane" and "Reunion-Mayotte" (17 rows) for most rates/shares and some counts |

### Cell codes

| Code | Meaning (from the sheet notes) | Count |
| --- | --- | --- |
| `s.` | suppressed - statistical confidentiality (insufficient respondents) | 2 860 |
| `-` | not applicable (e.g. 3rd year of a 2-year programme) | 460 in data tables |
| `n.d` | not available (all CAFDES VAE data) | 140 |

## Statistical units and nomenclatures

* **Observation unit of the survey**: the *training programme in an
  establishment* (an establishment is counted once per programme it offers;
  note of the legal-status table). The file only contains aggregates.
* **Units counted in the tables**: enrolled students (anyone who started a
  training session during 2024), students who interrupted, candidates and
  graduates (by route: standard, partial VAE, reduced schooling), selection
  candidates, Parcoursup applicants (source Parcoursup 2024 - SIES), programmes,
  fundings (a student may have several), VAE applications (administrative
  sources DGCS/ASP and DEPP).
* **Dimensions**: diploma (15 codes + all), sex (women/men/total), training year
  (1, 2, 3, total), population (all / foreign students), geography (13
  metropolitan regions, 5 DROM, DROM groups, France metropolitaine, France
  entiere), route to the diploma, funding body, reason of interruption, legal
  status.
* **Rates**: interruption rates use an enrolment *proxy* as denominator
  (enrolled in semester 1 of year N + mean of semester-2 enrolment of N-1 and
  N). The proxy is not published, so rates cannot be recomputed from the file.

## Harmonised output (keys)

* `data/processed/ecoles2024_national_long.csv` - key
  (`diploma_code`, `item`, `sex`, `population`, `training_year`, `geo_code`).
* `data/processed/ecoles2024_regional_long.csv` - key
  (`source_sheet`, `diploma_code`, `geo_code`).
* Reference tables `ref_diplomas.csv` (parsed from `Descriptif des
  formations`) and `ref_geography.csv` (INSEE COG region codes + aggregates).

See `docs/data_dictionary_columns.csv` and `docs/data_dictionary_items.csv`.
