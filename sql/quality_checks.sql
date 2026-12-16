-- Integrity and consistency checks of the SQLite database.
-- Each query starts with a "-- name:" line and returns the VIOLATING rows:
-- a check passes when it returns no row. R/database.R runs every check and
-- the build fails if one of them returns rows (except checks marked
-- "-- report:", whose rows are documented anomalies compared with R).

-- name: foreign_keys
SELECT * FROM pragma_foreign_key_check;

-- name: status_value_consistency
-- `value` must be NULL exactly when the cell is not observed.
SELECT 'pub_national' AS table_name, source_sheet, source_cell, value_status, value
FROM pub_national WHERE (value_status = 'observed') <> (value IS NOT NULL)
UNION ALL
SELECT 'pub_regional', source_sheet, source_cell, value_status, value
FROM pub_regional WHERE (value_status = 'observed') <> (value IS NOT NULL)
UNION ALL
SELECT 'pub_series', source_sheet, source_cell, value_status, value
FROM pub_series WHERE (value_status = 'observed') <> (value IS NOT NULL);

-- name: suppressed_never_valued
-- Cells under statistical confidentiality never carry a value or a
-- reconstruction.
SELECT source_sheet, source_cell FROM pub_national
WHERE value_status = 'suppressed' AND (value IS NOT NULL OR value_reconstructed IS NOT NULL)
UNION ALL
SELECT source_sheet, source_cell FROM pub_regional WHERE value_status = 'suppressed' AND value IS NOT NULL
UNION ALL
SELECT source_sheet, source_cell FROM pub_series WHERE value_status = 'suppressed' AND value IS NOT NULL;

-- name: rates_within_bounds
SELECT 'pub_national' AS table_name, source_sheet, source_cell, value FROM pub_national
WHERE measure_type = 'rate_pct' AND value IS NOT NULL AND (value < 0 OR value > 100)
UNION ALL
SELECT 'pub_series', source_sheet, source_cell, value FROM pub_series
WHERE unit = 'percent' AND value IS NOT NULL AND (value < 0 OR value > 100);

-- name: regions_sum_to_france
-- Sum of the 18 regions = France for enrolment and programmes (all diplomas).
WITH r AS (
  SELECT p.item, p.diploma_code,
         SUM(CASE WHEN g.geo_level IN ('region_metro', 'region_drom') THEN p.value END) AS sum_regions,
         SUM(CASE WHEN g.geo_level IN ('region_metro', 'region_drom') AND p.value_status <> 'observed' THEN 1 ELSE 0 END) AS n_not_observed,
         MAX(CASE WHEN p.geo_code = 'AGG_FRANCE' THEN p.value END) AS france
  FROM pub_regional AS p JOIN ref_geography AS g ON g.geo_code = p.geo_code
  WHERE p.item IN ('enrolled', 'programmes_total') AND p.sex = 'T' AND p.training_year = 'ALL'
  GROUP BY p.item, p.diploma_code
)
SELECT * FROM r WHERE n_not_observed = 0 AND france IS NOT NULL AND sum_regions <> france;

-- name: series_2024_equals_workbook
-- Enrolment 2024 in the long series = enrolment in the 2024 workbook, per diploma.
SELECT s.diploma_code, s.value AS series_value, n.value AS workbook_value
FROM pub_series AS s
JOIN pub_national AS n
  ON n.diploma_code = s.diploma_code AND n.item = 'enrolled' AND n.sex = 'T'
 AND n.training_year = 'ALL' AND n.population = 'all' AND n.geo_code = 'AGG_FRANCE'
WHERE s.measure = 'enrolled_total' AND s.year = 2024 AND s.row_type IN ('diploma', 'total')
  AND s.value_status = 'observed' AND n.value_status = 'observed' AND s.value <> n.value;

-- name: source_files_match_reference
SELECT * FROM meta_source_file WHERE observed_sha256 <> reference_sha256;

-- name: real_synthetic_separation
-- Every table is catalogued; real tables are pub_*, synthetic tables sim_*.
SELECT m.name, c.data_nature
FROM sqlite_master AS m LEFT JOIN meta_table_catalog AS c ON c.table_name = m.name
WHERE m.type = 'table' AND m.name NOT LIKE 'sqlite_%'
  AND (c.data_nature IS NULL
       OR (c.data_nature = 'synthetic' AND m.name NOT LIKE 'sim\_%' ESCAPE '\')
       OR (c.data_nature IN ('real', 'real_result') AND m.name NOT LIKE 'pub\_%' ESCAPE '\')
       OR (m.name LIKE 'sim\_%' ESCAPE '\' AND c.data_nature <> 'synthetic')
       OR (m.name LIKE 'pub\_%' ESCAPE '\' AND c.data_nature NOT IN ('real', 'real_result')));

-- name: synthetic_population_constraints
SELECT unit_id FROM sim_population
WHERE synthetic <> 1 OR unit_id NOT LIKE 'SYN-U%' OR women > enrolled OR enrolled_year1 > enrolled
   OR graduates > candidates OR candidates > enrolled OR interruptions_definitive > enrolled;

-- name: synthetic_population_margins
-- Synthetic units per region x diploma = published programmes (real margins).
WITH s AS (
  SELECT region, diploma_code, COUNT(*) AS n_units, SUM(enrolled) AS enrolled
  FROM sim_population GROUP BY region, diploma_code
), p AS (
  SELECT geo_code, diploma_code,
         MAX(CASE WHEN item = 'programmes_total' THEN value END) AS programmes,
         MAX(CASE WHEN item = 'enrolled' THEN value END) AS enrolled
  FROM pub_regional
  WHERE item IN ('programmes_total', 'enrolled') AND sex = 'T' AND training_year = 'ALL' AND diploma_code <> 'ALL'
  GROUP BY geo_code, diploma_code
)
SELECT p.geo_code, p.diploma_code, p.programmes, s.n_units, p.enrolled, s.enrolled AS sim_enrolled
FROM p JOIN ref_geography AS g ON g.geo_code = p.geo_code
LEFT JOIN s ON s.region = p.geo_code AND s.diploma_code = p.diploma_code
WHERE g.geo_level IN ('region_metro', 'region_drom') AND p.programmes > 0
  AND (s.n_units IS NULL OR s.n_units <> p.programmes OR s.enrolled <> p.enrolled);

-- name: monte_carlo_complete
-- Every Monte Carlo summary covers all replicates of the definitive run.
SELECT scenario, method, target, n_replicates FROM sim_mc_summary
WHERE n_replicates <> (SELECT CAST(value AS INTEGER) FROM meta_build WHERE key = 'mc_replicates')
   OR run NOT LIKE 'definitive%';

-- name: calibrated_margin_not_evaluated
-- The private share is a calibration margin in linear_status_known: it must
-- not be evaluated as an estimated target for that method.
SELECT scenario, method, target FROM sim_mc_summary
WHERE method = 'linear_status_known' AND target = 'private_share';
