# Register of anomalies and particularities - Ecoles 2024

Generated from `results/quality/qc_issues.csv` (pipeline run of 2026-12-16)
and from the manual inspection of the workbook. Published values are never
modified (`value`). A separate column `value_reconstructed` holds the only
conditional reconstruction (R01, 2 cells); it is not used unless an analysis
explicitly opts in (`pick_value(df, use_reconstructed = TRUE)`).

Classification used:

* **anomaly**: violation of an accounting identity or bound that the
  definitions require, by more than 2 units, or an internal contradiction;
* **minor discrepancy**: violation by 1-2 units (compatible with
  confidentiality adjustments or rounding);
* **particularity**: unusual but definitionally possible value, kept and
  flagged;
* **metadata issue**: labels, titles or notes, no effect on values.

## Data anomalies

| Id | Cells | Finding | Rule | Treatment |
| --- | --- | --- | --- | --- |
| A1 | `DEEJE!D73:F73` | Parcoursup applicants for DEEJE: women = 0, men = 0, total = 12 269. Consequence: the sum of the diploma sheets does not match `TOTAL!D73:E73` (28 200 vs 39 884 women; 4 332 vs 4 917 men). | N01, N09 | **Conditional reconstruction R01** (column `value_reconstructed`, not used by default). Assumption: the TOTAL sheet is the exact sum of the 15 diploma sheets and the other published values are correct. Under it, women = 39 884 - 28 200 = 11 684, men = 4 917 - 4 332 = 585. They add up to the published DEEJE total (12 269): a necessary consistency condition, not a proof. Not confirmed by DREES; the published zeros stay in `value`. |
| A2 | `DEMF!E25` vs `DEMF!E9` | Newly enrolled men in year 1 (15) exceed enrolled men in year 1 (13). | N07 | Flagged only; not deducible. |
| A3 | `DEEJE!F25`, `F21`, `F9` | New (2 400) + repeating (32) students in year 1 = 2 432 > enrolled in year 1 (2 428). | N08 | Flagged only. |
| A4 | funding tables of CAFDES, DEAES, DEIS, DEME, DEMF (9 cells) | Number of fundings + students without funding < enrolled students, although the sheet note states it must be >= (e.g. DEME all years: 6 183 < 6 300; CAFDES year 2: 399 < 439). Probable item non-response on funding questions. | N10 | Flagged only; funding shares should not be computed on enrolment without caution. |
| A5 | `Reg presentees F (%)!E23` vs `DEME!D63/F63` | Share of women among DEME candidates: 75.05 % in the regional sheet vs 74.49 % recomputed from national counts (1 997 / 2 681). | X02 | Flagged only; the two publications disagree, the source of truth is unknown. |

## Minor discrepancies

| Id | Cells | Finding | Rule |
| --- | --- | --- | --- |
| M1 | `TOTAL!D51:E60` vs `TOTAL!D46:E46` | Reasons of definitive interruption: women 3 333 / men 897 in the reasons table total, but 3 332 / 898 in the definitive-interruption table; the sum of reasons gives 3 332 / 898. The total row of the reasons table looks swapped by one unit between sexes (overall total 4 230 is consistent). | N03, N04 |
| M2 | `DEAES!D26:F26` | Recent baccalaureate holders: 103 + 19 = 122 vs total 123. | N01 |

## Statistical particularities (kept as published)

| Id | Finding | Rule |
| --- | --- | --- |
| P1 | 35 region x diploma cells where VAE *admissibility* decisions exceed *booklets 1 submitted* (e.g. DEAES France: 3 843 vs 3 820). Admissibility can relate to booklets submitted in a previous year. | P01 |
| P2 | Interruption rates above 20 %: DEMF year 3 (22.5 %), DEAES year 1 in Corse (23.3 %) and PACA (23.1 %), DETISF year 1 in PACA (23.3 %), DEIS in Hauts-de-France (33.3 %; 2 programmes, 4 students enrolled in 2024). | P02 |
| P8 | DEIS in Hauts-de-France: 5 definitive interruptions in 2024 for 4 students enrolled in 2024. Consistent with the definitions (enrolment only counts students who started a session in 2024; DEIS lasts 30 months). Illustrates that "interruptions / enrolled" is not the published rate (which uses an enrolment proxy). | P05 |
| P3 | DEME (normal duration 2 years) has 8 students enrolled in a 3rd year. | P04 |
| P4 | Rates published with heterogeneous precision: some cells rounded to 0.1, others at full floating precision (e.g. `TOTAL!G43` = 9.4 while `TOTAL!G44` = 6.5331...; all MJPM/DPF rates rounded). Values such as `8.3000000000000007` are binary floating-point representations of 8.3, not errors. | P03 |
| P5 | All CAFDES VAE data are "n.d" (not available) in both the CAFDES sheet and "VAE totale"; the "Total" column of "VAE totale" is explicitly "hors CAFDES". | X04 (not evaluable) |
| P6 | Confidentiality: 2 860 suppressed cells. Regional count sheets publish totals without suppression, while national sex breakdowns of the same small populations are suppressed. Identities involving suppressed cells are "not evaluable", not failed. | all |
| P7 | Structural zeros are coded "-" in most tables but "0" in some funding tables (e.g. MJPM years 2-3, one-year programme). | - |

## Metadata issues (no effect on values)

| Id | Where | Finding | Treatment |
| --- | --- | --- | --- |
| D1 | `Reg interruptions` | Title says "definitives", scope line says "ayant interrompu leur formation" (ambiguous). | Resolved empirically: France-entiere values equal national *definitive* interruptions for all 14 evaluable diplomas and differ from all interruptions (rule X05). |
| D2 | `Reg diplomees F (%)` | Title "Effectif de femmes diplomees" but values are percentages (all within [0, 100]). | Treated as share of women (sheet name). |
| D3 | `Reg interruptions`, `Reg interruptions (%)` | Note text "remplace par l'expression"s.s."" (typo for "s."). | None needed (cells use "s."). |
| D4 | `VAE totale!A8` | "Bourgogne-France-Comte" (typo for Bourgogne-Franche-Comte). | Mapped to INSEE code 27; logged in `results/quality/label_harmonisation_log.csv`. |
| D5 | geography labels | Variants "Grand-Est"/"Grand Est", "Centre-Val-de-Loire"/"Centre-Val de Loire", "Reunion"/"La Reunion", "France metropolitaine et DROM"/"France entiere". | Normalised to INSEE codes. |
| D6 | `Reg presentes VAE partielle!A1` | An internal threaded comment (editorial note about harmonising "s" in sheet titles) was left in the published file. | Ignored (not data). |
| D7 | `DECESF` VAE title, `Reg diplomees F VAE partielle` title | Missing spaces ("familialeen 2024", "region en2024"). | None needed. |
| D8 | Funding tables | Funding body still labelled "Pole emploi" (renamed France Travail on 1 January 2024). | Kept as published (`funding_pole_emploi`). |
| D9 | `Descriptif des formations` | Footnote [3] mentions "DECSF" (typo for DECESF). | None needed. |

## Long series 1967-2025 (second source)

Checks run by `scripts/03_harmonise_and_check.R`
(`results/quality/series_additivity.csv`, `series_bounds.csv`,
`series_vs_2024_workbook.csv`). Values are kept as published; nothing is
corrected or imputed.

| Id | Cells | Finding | Check | Treatment |
| --- | --- | --- | --- | --- |
| SL-A1 | `Chrono diplomés!BG7` vs rows 8-15 | Graduates 2023, level 3: total 7 241, sum of diplomas 7 204 (gap 37). DEAMP and DEAVS cells are empty for 2023 although these diplomas still had candidates (extinction period until 2023). The level total probably includes them; the detail is missing. | level = sum of diplomas (1 failure out of 725) | Flagged; per-diploma series use published cells only. |
| SL-A2 | `Chrono Inscrits totaux!K22` | DEEJE 1991: total enrolment 134 < year-1 enrolment 990 (`Chrono Inscrits 1A!K22`); neighbouring years are about 1 900. Level and overall totals are additive with 134, so the error (if any) propagates to them. | total >= year 1 | Flagged; shown as published in figure F02 with a note. |
| SL-A3 | `Chrono Inscrits totaux!F23`, `AF23` | DECESF 1986 (610 < 640) and 2012 (1 813 < 1 816): total below year-1 enrolment. 2012 is within the period of the removed CESF school (B_CESF_SCHOOL). | total >= year 1 | Flagged only. |
| SL-A4 | `Chrono formations!U7` | Level 3, 2001: published value 0 although no survey took place in 2001 (all other 2001 cells are empty). Probably a sum of empty cells. | 2001 status | Kept, flagged `B_NO_SURVEY_2001`; 2001 is excluded from all computed changes (changes are computed between available years). |
| SL-R1 | `Chrono taux interruption!O40`, `Chrono taux interruption 1A!O40` | The 2024 interruption rates of the long series (7.37 %, all students) differ slightly from the 2024 workbook (7.41 %). Revision between vintages (series released in October 2026). All counts of the 2024 column (enrolment, year 1, programmes, graduates; 64 values) are identical to the 2024 workbook. | series vs 2024 workbook | Documented; reproduction of the 2024 press release uses the 2024 workbook vintage. |
| SL-D1 | footnotes | The end year of the removed CESF school differs between sheets (2019 or 2020); the CESF footnote says "Auverne" (typo). Footnote numbering differs between sheets (e.g. the DPF/MJPM note is (8) in some sheets, (4) in the rate sheets, and appears twice as (6) and (8) in 'Chrono Inscrits totaux'). | metadata | Footnote calls are stored per sheet (`note_calls`); break flags use the documented rules. |
