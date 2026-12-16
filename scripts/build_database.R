# Phase 8 - build the SQLite database, run the SQL indicators and integrity
# checks, compare SQL with R and check that the build is idempotent.
# Usage: Rscript scripts/build_database.R
#   SPSO_DB_NO_SIM=1  build without the sim_* tables (e.g. CI fast mode, where
#                     only FAST simulation outputs exist and are refused).
# Exits with status 1 if any check fails.

source(file.path("R", "paths.R"))
setwd(find_project_root())
source(file.path("R", "io.R"))
load_project_functions()

with_sim <- Sys.getenv("SPSO_DB_NO_SIM") != "1"
db <- proj_path("results", "database", "observatory.sqlite")
out_dir <- proj_path("results", "database")

build_database(db, with_simulation = with_sim)
con <- db_connect(db)
h1 <- db_content_hash(con)
counts <- data.frame(table = sort(DBI::dbListTables(con)))
counts$n_rows <- vapply(counts$table, function(t)
  DBI::dbGetQuery(con, paste0("SELECT COUNT(*) AS n FROM ", t))$n, numeric(1))
qc <- db_quality_checks(con)
ind <- db_indicator_queries(con)
cmp <- compare_sql_r(con, ind)
DBI::dbDisconnect(con)

# Idempotence: rebuild in place (schema drops everything) and in a fresh file.
build_database(db, with_simulation = with_sim)
con <- db_connect(db); h2 <- db_content_hash(con); DBI::dbDisconnect(con)
tmp <- tempfile(fileext = ".sqlite")
build_database(tmp, with_simulation = with_sim)
con <- db_connect(tmp); h3 <- db_content_hash(con); DBI::dbDisconnect(con)
unlink(tmp)
idem <- data.frame(check = c("rebuild_in_place", "fresh_file"),
                   identical_content = c(h1 == h2, h1 == h3), content_hash = c(h2, h3))

write_csv_utf8(counts, file.path(out_dir, "table_row_counts.csv"))
write_csv_utf8(qc, file.path(out_dir, "sql_quality_checks.csv"))
write_csv_utf8(cmp, file.path(out_dir, "sql_vs_r_comparison.csv"))
write_csv_utf8(idem, file.path(out_dir, "idempotence.csv"))
for (n in names(ind)) write_csv_utf8(ind[[n]], file.path(out_dir, paste0("sql_", n, ".csv")))

print(counts, row.names = FALSE)
print(qc[, c("check", "n_violations", "status")], row.names = FALSE)
print(cmp, row.names = FALSE)
print(idem[, 1:2], row.names = FALSE)

ok <- all(qc$status == "pass") && all(cmp$status == "pass") && all(idem$identical_content)
cat(if (ok) "DATABASE OK\n" else "DATABASE CHECKS FAILED\n")
if (!ok) quit(status = 1)
