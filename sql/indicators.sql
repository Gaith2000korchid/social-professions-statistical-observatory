-- Indicators computed in SQL from the harmonised REAL data (pub_* tables).
-- Each query starts with a "-- name:" line; R/database.R runs them and
-- compares the SQL results with the R results (pub_indicator_r,
-- pub_series_annual_r). Ratios are computed only when both components are
-- observed (value_status = 'observed'), as in R: a suppressed component
-- gives NULL, never 0.

-- name: enrolment_by_diploma
-- Enrolment, share of women and share of year 1 by diploma (join + CASE).
WITH base AS (
  SELECT n.diploma_code,
         MAX(CASE WHEN n.sex = 'T' AND n.training_year = 'ALL' THEN n.value END)        AS enrolled,
         MAX(CASE WHEN n.sex = 'T' AND n.training_year = 'ALL' THEN n.value_status END) AS enrolled_status,
         MAX(CASE WHEN n.sex = 'F' AND n.training_year = 'ALL' THEN n.value END)        AS women,
         MAX(CASE WHEN n.sex = 'F' AND n.training_year = 'ALL' THEN n.value_status END) AS women_status,
         MAX(CASE WHEN n.sex = 'T' AND n.training_year = '1' THEN n.value END)          AS year1,
         MAX(CASE WHEN n.sex = 'T' AND n.training_year = '1' THEN n.value_status END)   AS year1_status
  FROM pub_national AS n
  WHERE n.item = 'enrolled' AND n.population = 'all' AND n.geo_code = 'AGG_FRANCE'
  GROUP BY n.diploma_code
)
SELECT b.diploma_code, d.diploma_label_fr, d.rncp_level,
       b.enrolled, b.enrolled_status,
       CASE WHEN b.women_status = 'observed' AND b.enrolled_status = 'observed' AND b.enrolled > 0
            THEN 100.0 * b.women / b.enrolled END AS share_women_enrolled,
       CASE WHEN b.year1_status = 'observed' AND b.enrolled_status = 'observed' AND b.enrolled > 0
            THEN 100.0 * b.year1 / b.enrolled END AS share_year1_in_enrolled
FROM base AS b
JOIN ref_diploma AS d ON d.diploma_code = b.diploma_code
ORDER BY d.is_aggregate DESC, b.enrolled DESC;

-- name: success_rate_by_diploma
-- Success rate = graduates / candidates (standard route), with the rank of
-- each diploma (window function) and a flag against the all-diploma rate
-- (scalar subquery).
WITH g AS (
  SELECT diploma_code, value AS graduates, value_status AS g_status
  FROM pub_national
  WHERE item = 'graduates_standard' AND sex = 'T' AND training_year = 'ALL'
    AND population = 'all' AND geo_code = 'AGG_FRANCE'
), c AS (
  SELECT diploma_code, value AS candidates, value_status AS c_status
  FROM pub_national
  WHERE item = 'candidates_exam_standard' AND sex = 'T' AND training_year = 'ALL'
    AND population = 'all' AND geo_code = 'AGG_FRANCE'
), r AS (
  SELECT g.diploma_code, g.graduates, c.candidates,
         CASE WHEN g.g_status = 'observed' AND c.c_status = 'observed' AND c.candidates > 0
              THEN 100.0 * g.graduates / c.candidates END AS success_rate
  FROM g JOIN c ON c.diploma_code = g.diploma_code
)
SELECT r.*,
       CASE WHEN r.diploma_code <> 'ALL' AND r.success_rate IS NOT NULL
            THEN RANK() OVER (PARTITION BY (r.diploma_code = 'ALL') ORDER BY r.success_rate DESC) END AS rank_success,
       CASE WHEN r.success_rate > (SELECT success_rate FROM r AS t WHERE t.diploma_code = 'ALL')
            THEN 1 ELSE 0 END AS above_all_diplomas
FROM r
ORDER BY r.diploma_code = 'ALL' DESC, r.success_rate DESC;

-- name: regional_enrolment
-- Enrolment and programmes by region (aggregates excluded), share of the
-- France total and rank (CTE + window functions + join to the reference).
WITH reg AS (
  SELECT p.geo_code, p.item, p.value, p.value_status
  FROM pub_regional AS p
  WHERE p.item IN ('enrolled', 'programmes_total') AND p.diploma_code = 'ALL'
    AND p.sex = 'T' AND p.training_year = 'ALL'
), fr AS (
  SELECT item, value AS france_value FROM reg WHERE geo_code = 'AGG_FRANCE'
)
SELECT reg.geo_code, g.geo_name, g.geo_level, reg.item, reg.value,
       100.0 * reg.value / fr.france_value AS share_of_france,
       RANK() OVER (PARTITION BY reg.item ORDER BY reg.value DESC) AS rank_in_france,
       SUM(reg.value) OVER (PARTITION BY reg.item) AS sum_of_regions,
       fr.france_value
FROM reg
JOIN fr ON fr.item = reg.item
JOIN ref_geography AS g ON g.geo_code = reg.geo_code
WHERE g.geo_level IN ('region_metro', 'region_drom') AND reg.value_status = 'observed'
ORDER BY reg.item, reg.value DESC;

-- name: series_annual_totals
-- Long series: overall total, DPF + MJPM (in the series only since 2020)
-- and total at constant scope, with year-on-year changes (LAG).
WITH sbd AS (
  SELECT measure, diploma_code, year, value, value_status
  FROM pub_series
  WHERE row_type IN ('diploma', 'total')
    AND value_status IN ('observed', 'suppressed', 'not_applicable')
    AND measure IN ('enrolled_total', 'enrolled_year1', 'graduates', 'n_trainings')
), tot AS (
  SELECT measure, year, value AS total FROM sbd WHERE diploma_code = 'ALL' AND value IS NOT NULL AND year <= 2025
), ex AS (
  SELECT measure, year, SUM(value) AS dpf_mjpm
  FROM sbd WHERE diploma_code IN ('DPF', 'MJPM') AND value_status = 'observed'
  GROUP BY measure, year
), t AS (
  SELECT tot.measure, tot.year, tot.total, COALESCE(ex.dpf_mjpm, 0) AS dpf_mjpm,
         tot.total - COALESCE(ex.dpf_mjpm, 0) AS total_excl_dpf_mjpm
  FROM tot LEFT JOIN ex ON ex.measure = tot.measure AND ex.year = tot.year
)
SELECT t.*,
       100.0 * (t.total - LAG(t.total) OVER w) / LAG(t.total) OVER w AS change_pct_total,
       100.0 * (t.total_excl_dpf_mjpm - LAG(t.total_excl_dpf_mjpm) OVER w)
         / LAG(t.total_excl_dpf_mjpm) OVER w AS change_pct_excl_dpf_mjpm
FROM t
WINDOW w AS (PARTITION BY t.measure ORDER BY t.year)
ORDER BY t.measure, t.year;

-- name: value_status_profile
-- How many cells of each table carry each status (aggregation + UNION ALL):
-- distinguishes observed zeros from suppressed / not applicable / missing.
SELECT 'pub_national' AS table_name, value_status,
       COUNT(*) AS n_cells, SUM(value = 0) AS n_observed_zero
FROM pub_national GROUP BY value_status
UNION ALL
SELECT 'pub_regional', value_status, COUNT(*), SUM(value = 0) FROM pub_regional GROUP BY value_status
UNION ALL
SELECT 'pub_series', value_status, COUNT(*), SUM(value = 0) FROM pub_series GROUP BY value_status
ORDER BY table_name, value_status;

-- name: suppressed_by_diploma
-- Statistical confidentiality: suppressed national cells per diploma, with
-- the share of the diploma's cells (join + conditional aggregation).
SELECT d.diploma_code, d.diploma_label_fr,
       COUNT(*) AS n_cells,
       SUM(n.value_status = 'suppressed') AS n_suppressed,
       ROUND(100.0 * SUM(n.value_status = 'suppressed') / COUNT(*), 1) AS pct_suppressed
FROM pub_national AS n
JOIN ref_diploma AS d ON d.diploma_code = n.diploma_code
GROUP BY d.diploma_code, d.diploma_label_fr
ORDER BY n_suppressed DESC;

-- name: sim_bias_total_enrolled
-- SYNTHETIC results only: relative bias and RMSE of the estimated total
-- enrolment by mechanism and method, best method per scenario (window).
SELECT scenario, mechanism, nonresponse_rate, method, family,
       ROUND(relative_bias_pct, 2) AS relative_bias_pct,
       ROUND(relative_rmse_pct, 2) AS relative_rmse_pct,
       coverage, n_success, n_failed, n_with_variance,
       RANK() OVER (PARTITION BY scenario ORDER BY relative_rmse_pct) AS rmse_rank
FROM sim_mc_summary
WHERE target = 'total_enrolled' AND family <> 'oracle'
ORDER BY mechanism, nonresponse_rate, rmse_rank;
