-- Social Professions Statistical Observatory - SQLite schema (phase 8).
--
-- Naming: ref_*  reference tables (diplomas, territories, value statuses)
--         pub_*  REAL public data (DREES Ecoles 2024 workbook, long series)
--                and results computed from them in R
--         sim_*  SYNTHETIC population and simulation results (phases 5-7)
--         meta_* build metadata and table catalogue
-- Real and synthetic data never share a table: every table is declared in
-- meta_table_catalog with its nature, and quality_checks.sql verifies it.
--
-- Missing values: `value` is NULL exactly when `value_status` is not
-- 'observed' (CHECK constraint). An observed zero is stored as 0 with status
-- 'observed'; statistical confidentiality ('s.') is 'suppressed'; '-' is
-- 'not_applicable'; 'n.d' is 'not_available'; long series also use
-- 'not_surveyed' (2001) and 'empty' (diploma not existing / out of scope).
--
-- The script is idempotent: it drops and recreates every object.

PRAGMA foreign_keys = OFF;

DROP VIEW IF EXISTS v_pub_national_observed;
DROP TABLE IF EXISTS sim_regional_comparison;
DROP TABLE IF EXISTS sim_calibration_diagnostics;
DROP TABLE IF EXISTS sim_weights_summary;
DROP TABLE IF EXISTS sim_imputation_summary;
DROP TABLE IF EXISTS sim_mc_summary;
DROP TABLE IF EXISTS sim_population;
DROP TABLE IF EXISTS pub_qc_results;
DROP TABLE IF EXISTS pub_drees_reproduction;
DROP TABLE IF EXISTS pub_indicator_r;
DROP TABLE IF EXISTS pub_series_annual_r;
DROP TABLE IF EXISTS pub_series;
DROP TABLE IF EXISTS pub_regional;
DROP TABLE IF EXISTS pub_national;
DROP TABLE IF EXISTS ref_series_break;
DROP TABLE IF EXISTS ref_series_row;
DROP TABLE IF EXISTS ref_geography;
DROP TABLE IF EXISTS ref_diploma;
DROP TABLE IF EXISTS ref_value_status;
DROP TABLE IF EXISTS meta_source_file;
DROP TABLE IF EXISTS meta_table_catalog;
DROP TABLE IF EXISTS meta_build;

PRAGMA foreign_keys = ON;

-- ---------------------------------------------------------------- metadata
CREATE TABLE meta_build (
  key   TEXT PRIMARY KEY,
  value TEXT NOT NULL
);

CREATE TABLE meta_table_catalog (
  table_name  TEXT PRIMARY KEY,
  data_nature TEXT NOT NULL CHECK (data_nature IN ('reference', 'real', 'real_result', 'synthetic', 'metadata')),
  description TEXT NOT NULL
);

CREATE TABLE meta_source_file (
  source_id        TEXT PRIMARY KEY,
  local_path       TEXT NOT NULL,
  reference_sha256 TEXT NOT NULL CHECK (length(reference_sha256) = 64),
  observed_sha256  TEXT NOT NULL CHECK (length(observed_sha256) = 64),
  size_bytes       INTEGER NOT NULL CHECK (size_bytes > 0)
);

-- --------------------------------------------------------------- references
CREATE TABLE ref_value_status (
  value_status TEXT PRIMARY KEY,
  source_code  TEXT,
  has_value    INTEGER NOT NULL CHECK (has_value IN (0, 1)),
  description  TEXT NOT NULL
);

CREATE TABLE ref_diploma (
  diploma_code       TEXT PRIMARY KEY,
  diploma_label_fr   TEXT NOT NULL,
  rncp_level         INTEGER CHECK (rncp_level BETWEEN 3 AND 7),
  level_equivalent   TEXT,
  max_training_years INTEGER CHECK (max_training_years > 0),
  is_aggregate       INTEGER NOT NULL DEFAULT 0 CHECK (is_aggregate IN (0, 1))
);

CREATE TABLE ref_geography (
  geo_code  TEXT PRIMARY KEY,
  geo_name  TEXT NOT NULL UNIQUE,
  geo_level TEXT NOT NULL CHECK (geo_level IN ('region_metro', 'region_drom', 'aggregate_metro',
                                               'aggregate_drom', 'aggregate_france'))
);

-- Rows of the long series: diplomas, former diplomas, specialties, level
-- totals and the overall total. A row that is a current diploma points to
-- ref_diploma.
CREATE TABLE ref_series_row (
  series_code  TEXT PRIMARY KEY,
  row_type     TEXT NOT NULL CHECK (row_type IN ('diploma', 'specialty', 'level', 'total')),
  diploma_code TEXT REFERENCES ref_diploma (diploma_code)
);

CREATE TABLE ref_series_break (
  break_id    TEXT PRIMARY KEY,
  description TEXT NOT NULL
);

-- ------------------------------------------------------------- real data
CREATE TABLE pub_national (
  source_sheet        TEXT NOT NULL,
  source_cell         TEXT NOT NULL,
  diploma_code        TEXT NOT NULL REFERENCES ref_diploma (diploma_code),
  block               TEXT NOT NULL,
  item                TEXT NOT NULL,
  sex                 TEXT NOT NULL CHECK (sex IN ('T', 'F', 'M')),
  population          TEXT NOT NULL,
  training_year       TEXT NOT NULL,
  geo_code            TEXT NOT NULL REFERENCES ref_geography (geo_code),
  geo_label_raw       TEXT,
  measure_type        TEXT NOT NULL CHECK (measure_type IN ('count', 'rate_pct')),
  value_raw           TEXT,
  value               REAL,
  value_status        TEXT NOT NULL REFERENCES ref_value_status (value_status),
  value_reconstructed REAL,
  reconstruction_id   TEXT,
  qc_flags            TEXT,
  row_label           TEXT,
  col_label           TEXT,
  table_source        TEXT,
  PRIMARY KEY (source_sheet, source_cell),
  UNIQUE (diploma_code, block, item, sex, population, training_year, geo_code),
  CHECK ((value_status = 'observed') = (value IS NOT NULL)),
  CHECK (measure_type <> 'count' OR value IS NULL OR value >= 0),
  CHECK ((value_reconstructed IS NULL) = (reconstruction_id IS NULL))
);

CREATE TABLE pub_regional (
  source_sheet  TEXT NOT NULL,
  source_cell   TEXT NOT NULL,
  diploma_code  TEXT NOT NULL REFERENCES ref_diploma (diploma_code),
  item          TEXT NOT NULL,
  sex           TEXT NOT NULL CHECK (sex IN ('T', 'F', 'M')),
  training_year TEXT NOT NULL,
  geo_code      TEXT NOT NULL REFERENCES ref_geography (geo_code),
  geo_label_raw TEXT,
  measure_type  TEXT NOT NULL CHECK (measure_type IN ('count', 'rate_pct', 'share_female_pct')),
  value_raw     TEXT,
  value         REAL,
  value_status  TEXT NOT NULL REFERENCES ref_value_status (value_status),
  qc_flags      TEXT,
  col_label     TEXT,
  table_title   TEXT,
  table_source  TEXT,
  PRIMARY KEY (source_sheet, source_cell),
  UNIQUE (diploma_code, item, sex, training_year, geo_code),
  CHECK ((value_status = 'observed') = (value IS NOT NULL)),
  CHECK (measure_type <> 'count' OR value IS NULL OR value >= 0)
);

CREATE TABLE pub_series (
  source_sheet  TEXT NOT NULL,
  source_cell   TEXT NOT NULL,
  measure       TEXT NOT NULL,
  unit          TEXT NOT NULL CHECK (unit IN ('count', 'percent')),
  row_type      TEXT NOT NULL CHECK (row_type IN ('diploma', 'specialty', 'level', 'total')),
  level         INTEGER,
  diploma_code  TEXT NOT NULL REFERENCES ref_series_row (series_code),
  label_raw     TEXT,
  label         TEXT,
  note_calls    TEXT,
  year          INTEGER NOT NULL CHECK (year BETWEEN 1967 AND 2030),
  year_note     TEXT,
  value_raw     TEXT,
  value         REAL,
  value_status  TEXT NOT NULL REFERENCES ref_value_status (value_status),
  creation_date TEXT,
  break_flags   TEXT,
  PRIMARY KEY (source_sheet, source_cell),
  CHECK ((value_status = 'observed') = (value IS NOT NULL))
);
-- A diploma can appear in two level blocks (reclassification): the natural
-- key includes the level; IFNULL makes the total row (no level) unique too.
CREATE UNIQUE INDEX ux_pub_series_key ON pub_series (measure, IFNULL(level, -1), diploma_code, year);

-- Results computed in R from the real data (kept to compare with SQL).
CREATE TABLE pub_indicator_r (
  indicator    TEXT NOT NULL,
  dimension    TEXT NOT NULL CHECK (dimension IN ('diploma', 'region')),
  grp          TEXT NOT NULL,
  category     TEXT NOT NULL DEFAULT '',
  value        REAL,
  unit         TEXT NOT NULL,
  numerator    REAL,
  denominator  REAL,
  source_cells TEXT,
  computation  TEXT NOT NULL CHECK (computation IN ('extracted', 'recomputed')),
  note         TEXT,
  PRIMARY KEY (indicator, dimension, grp, category)
);

CREATE TABLE pub_series_annual_r (
  measure                  TEXT NOT NULL,
  year                     INTEGER NOT NULL,
  total                    REAL NOT NULL,
  dpf_mjpm                 REAL NOT NULL,
  total_excl_dpf_mjpm      REAL NOT NULL,
  change_pct_total         REAL,
  change_pct_excl_dpf_mjpm REAL,
  PRIMARY KEY (measure, year)
);

CREATE TABLE pub_drees_reproduction (
  figure_id          TEXT PRIMARY KEY,
  name               TEXT NOT NULL,
  computation        TEXT NOT NULL,
  computed_value     REAL,
  official_value     REAL NOT NULL,
  unit               TEXT NOT NULL,
  difference         REAL,
  rounding_tolerance REAL,
  status             TEXT NOT NULL CHECK (status IN ('reproduced', 'not reproduced', 'not computable',
                                                     'consistent with lower bound')),
  url                TEXT NOT NULL
);

CREATE TABLE pub_qc_results (
  qc_id          INTEGER PRIMARY KEY,
  rule_id        TEXT NOT NULL,
  source_sheet   TEXT,
  scope          TEXT,
  cells          TEXT,
  observed       REAL,
  expected       REAL,
  difference     REAL,
  status         TEXT NOT NULL,
  classification TEXT,
  comment        TEXT
);

-- --------------------------------------------------------- synthetic data
CREATE TABLE sim_population (
  unit_id                  TEXT PRIMARY KEY CHECK (unit_id LIKE 'SYN-U%'),
  establishment_id         TEXT NOT NULL CHECK (establishment_id LIKE 'SYN-E%'),
  region                   TEXT NOT NULL REFERENCES ref_geography (geo_code),
  diploma_code             TEXT NOT NULL REFERENCES ref_diploma (diploma_code),
  legal_status             TEXT NOT NULL CHECK (legal_status IN ('public', 'private_nonprofit',
                                                                 'private_other', 'undefined')),
  size_class               TEXT NOT NULL,
  capacity_year1           INTEGER NOT NULL,
  enrolled_prev            INTEGER NOT NULL CHECK (enrolled_prev >= 0),
  enrolled_prev_mid        INTEGER NOT NULL CHECK (enrolled_prev_mid >= 0),
  enrolled_prev_low        INTEGER NOT NULL CHECK (enrolled_prev_low >= 0),
  enrolled                 INTEGER NOT NULL CHECK (enrolled >= 0),
  enrolled_year1           INTEGER NOT NULL,
  women                    INTEGER NOT NULL,
  interruptions_definitive INTEGER NOT NULL,
  candidates               INTEGER NOT NULL,
  graduates                INTEGER NOT NULL,
  is_private               INTEGER NOT NULL CHECK (is_private IN (0, 1)),
  high_interruption        INTEGER NOT NULL CHECK (high_interruption IN (0, 1)),
  synthetic                INTEGER NOT NULL CHECK (synthetic = 1),
  UNIQUE (establishment_id, diploma_code),
  CHECK (enrolled_year1 BETWEEN 0 AND enrolled),
  CHECK (women BETWEEN 0 AND enrolled),
  CHECK (interruptions_definitive BETWEEN 0 AND enrolled),
  CHECK (candidates BETWEEN 0 AND enrolled),
  CHECK (graduates BETWEEN 0 AND candidates),
  CHECK (capacity_year1 >= enrolled_year1)
);

CREATE TABLE sim_mc_summary (
  scenario              TEXT NOT NULL,
  mechanism             TEXT NOT NULL CHECK (mechanism IN ('none', 'MCAR', 'MAR', 'MNAR')),
  nonresponse_rate      REAL NOT NULL CHECK (nonresponse_rate BETWEEN 0 AND 1),
  method                TEXT NOT NULL,
  family                TEXT NOT NULL,
  target                TEXT NOT NULL,
  truth                 REAL NOT NULL,
  n_replicates          INTEGER NOT NULL,
  n_success             INTEGER NOT NULL,
  n_failed              INTEGER NOT NULL,
  mean_estimate         REAL,
  bias                  REAL,
  relative_bias_pct     REAL,
  empirical_variance    REAL,
  rmse                  REAL,
  relative_rmse_pct     REAL,
  mc_se_bias            REAL,
  variance_ratio        REAL,
  coverage              REAL CHECK (coverage IS NULL OR coverage BETWEEN 0 AND 1),
  mc_se_coverage        REAL,
  n_with_variance       INTEGER NOT NULL,
  run                   TEXT NOT NULL,
  PRIMARY KEY (scenario, method, target),
  CHECK (n_success + n_failed = n_replicates),
  CHECK (n_with_variance <= n_success)
);

CREATE TABLE sim_imputation_summary (
  scenario                TEXT NOT NULL,
  mechanism               TEXT NOT NULL CHECK (mechanism IN ('MCAR', 'MAR', 'MNAR')),
  nonresponse_rate        REAL NOT NULL,
  method                  TEXT NOT NULL,
  target                  TEXT NOT NULL,
  truth                   REAL NOT NULL,
  n_replicates            INTEGER NOT NULL,
  n_success               INTEGER NOT NULL,
  n_failed                INTEGER NOT NULL,
  relative_bias_pct       REAL,
  relative_rmse_pct       REAL,
  mc_se_bias              REAL,
  variance_ratio          REAL,
  coverage                REAL,
  mc_se_coverage          REAL,
  coverage_naive_variance REAL,
  run                     TEXT NOT NULL,
  PRIMARY KEY (scenario, method, target)
);

CREATE TABLE sim_weights_summary (
  scenario               TEXT NOT NULL,
  method                 TEXT NOT NULL,
  n_runs                 INTEGER NOT NULL,
  n_failed               INTEGER NOT NULL,
  mean_n_respondents     REAL,
  min_weight             REAL,
  max_weight             REAL,
  mean_cv                REAL,
  mean_n_eff             REAL,
  mean_deff_kish         REAL CHECK (mean_deff_kish IS NULL OR mean_deff_kish >= 1),
  total_negative_weights INTEGER,
  mean_extreme_weights   REAL,
  min_factor             REAL,
  max_factor             REAL,
  run                    TEXT NOT NULL,
  PRIMARY KEY (scenario, method)
);

CREATE TABLE sim_calibration_diagnostics (
  scenario                          TEXT NOT NULL,
  method                            TEXT NOT NULL,
  n_runs                            INTEGER NOT NULL,
  n_failed                          INTEGER NOT NULL,
  share_converged                   REAL,
  max_margin_rel_residual           REAL,
  replicate_margin_failures         INTEGER,
  n_runs_without_variance           INTEGER,
  max_replicate_margin_rel_residual REAL,
  g_min                             REAL,
  g_max                             REAL,
  total_negative_weights            INTEGER,
  run                               TEXT NOT NULL,
  PRIMARY KEY (scenario, method)
);

CREATE TABLE sim_regional_comparison (
  scenario               TEXT NOT NULL,
  method                 TEXT NOT NULL,
  region_group           TEXT NOT NULL,
  administrative_regions TEXT NOT NULL,
  truth                  REAL NOT NULL,
  n_replicates           INTEGER NOT NULL,
  n_success              INTEGER NOT NULL,
  relative_bias_pct      REAL,
  relative_rmse_pct      REAL,
  coverage               REAL,
  run                    TEXT NOT NULL,
  PRIMARY KEY (scenario, method, region_group)
);

-- ------------------------------------------------------------------ indexes
CREATE INDEX ix_pub_national_item ON pub_national (item, diploma_code, sex, training_year);
CREATE INDEX ix_pub_national_status ON pub_national (value_status);
CREATE INDEX ix_pub_regional_item ON pub_regional (item, geo_code, diploma_code);
CREATE INDEX ix_pub_series_measure ON pub_series (measure, diploma_code, year);
CREATE INDEX ix_sim_population_strata ON sim_population (diploma_code, region);
CREATE INDEX ix_sim_mc_target ON sim_mc_summary (target, mechanism, nonresponse_rate);

-- ------------------------------------------------------------------- views
CREATE VIEW v_pub_national_observed AS
SELECT n.*, d.diploma_label_fr, d.rncp_level
FROM pub_national AS n
JOIN ref_diploma AS d ON d.diploma_code = n.diploma_code
WHERE n.value_status = 'observed';
