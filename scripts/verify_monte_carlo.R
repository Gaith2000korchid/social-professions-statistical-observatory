# Integrity checks of the Monte Carlo of phases 6-7, read from the
# replicate-level file mc_nonresponse_replicates.rds (not versioned: 23 MB).
#   definitive run: results/metrics/ -> results/tables/
#   SPSO_FAST=1:    results/fast/metrics/ -> results/fast/tables/
# Outputs:
#   mc_integrity_checks.csv            one row per check
#   regional_zero_respondent_cases.csv region-group estimates equal to 0 (no
#       respondent in the group): such an estimate is algorithmic, not
#       evidence of zero enrolment, and its interval [0, 0] is not valid.
# The expected keys (scenarios x methods x targets) are built from the code
# definitions, not from the combinations present in the file, so a missing
# scenario, method or target is detected.
# Usage: Rscript scripts/verify_monte_carlo.R   (exit status 1 if a check fails)

source(file.path("R", "paths.R"))
setwd(find_project_root())
source(file.path("R", "io.R"))
load_project_functions()

FAST <- identical(Sys.getenv("SPSO_FAST"), "1")
base <- if (FAST) proj_path("results", "fast") else proj_path("results")
mdir <- file.path(base, "metrics"); tdir <- file.path(base, "tables")
expected <- if (FAST) list(R = 20L, B = 20L, M = 5L, n = 300L, fast = TRUE) else
  list(R = 500L, B = 50L, M = 10L, n = 300L, fast = FALSE)
label_prefix <- if (FAST) "FAST" else "definitive"

st <- readRDS(file.path(mdir, "mc_nonresponse_replicates.rds"))
est <- st$estimates; imp <- st$imputation; s <- st$settings
chk <- list()
add <- function(check, value, expected, pass, note = "")
  chk[[length(chk) + 1]] <<- data.frame(check = check, value = paste(as.character(value), collapse = " "),
                                        expected = paste(as.character(expected), collapse = " "),
                                        status = if (isTRUE(pass)) "pass" else "fail", note = note)

for (k in names(expected)) add(paste("settings", k), s[[k]], expected[[k]], identical(s[[k]], expected[[k]]))
run_lab <- if (is.null(st$run)) "(missing)" else st$run
add("run label", run_lab, paste0(label_prefix, " ..."), startsWith(run_lab, label_prefix),
    if (is.null(st$finished)) "" else st$finished)
add("replicate-level errors", if (is.null(st$errors)) 0 else nrow(st$errors), 0, is.null(st$errors) || nrow(st$errors) == 0)

# Expected keys from the code definitions.
scen <- as.vector(outer(c("MCAR", "MAR", "MNAR"), c(0.1, 0.25, 0.4), paste, sep = "_"))
targets <- c(target_definitions()$target, paste0("enrolled_rg_", region_group_order()))
methods <- c(nr_methods(), cal_methods())
exp_keys <- c(as.vector(outer(outer(seq_len(s$R), scen, paste), methods, paste)), paste(seq_len(s$R), "FULL_RESPONSE", "full_response"))
exp_keys <- as.vector(outer(exp_keys, targets, paste))
key <- paste(est$replicate, est$scenario, est$method, est$target)
add("unit/calibration keys expected", length(exp_keys), "", TRUE,
    sprintf("%d replicates x (%d scenarios x %d methods + full response) x %d targets", s$R, length(scen), length(methods), length(targets)))
add("expected keys missing", sum(!exp_keys %in% key), 0, all(exp_keys %in% key))
add("unexpected keys", sum(!key %in% exp_keys), 0, all(key %in% exp_keys))
add("duplicated keys", sum(duplicated(key)), 0, !any(duplicated(key)))
add("estimate rows (ok / failed)", paste(sum(est$status == "ok"), sum(est$status != "ok"), sep = " / "), "",
    TRUE, "failed rows are kept with their message")

iexp <- as.vector(outer(outer(outer(seq_len(s$R), scen, paste), IMPUTATION_METHODS, paste), imputation_targets(), paste))
ik <- paste(imp$replicate, imp$scenario, imp$method, imp$target)
add("imputation expected keys missing", sum(!iexp %in% ik), 0, all(iexp %in% ik),
    sprintf("%d methods: %s", length(IMPUTATION_METHODS), paste(IMPUTATION_METHODS, collapse = ", ")))
add("imputation unexpected or duplicated keys", sum(!ik %in% iexp) + sum(duplicated(ik)), 0,
    all(ik %in% iexp) && !any(duplicated(ik)))

# Rows shared by the two summary files must be identical before deduplication.
a <- read_csv_utf8(file.path(mdir, "monte_carlo_nonresponse.csv"))
b <- read_csv_utf8(file.path(mdir, "monte_carlo_calibration.csv"))
kk <- c("scenario", "method", "target")
vc <- setdiff(intersect(names(a), names(b)), c("family", "note"))
m <- merge(a[, vc], b[, vc], by = kk)
same_chr <- function(x, y) (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)  # files read as text
diff_cols <- vapply(setdiff(vc, kk), function(c) sum(!same_chr(m[[paste0(c, ".x")]], m[[paste0(c, ".y")]])), integer(1))
add("summary rows shared by both files", nrow(m), "", TRUE, paste(names(table(m$method)), table(m$method), sep = ": ", collapse = "; "))
add("differing values in shared summary rows", sum(diff_cols), 0, sum(diff_cols) == 0)
add("summary run labels", paste(unique(c(a$run, b$run)), collapse = " | "), run_lab,
    identical(unique(c(a$run, b$run)), run_lab))

# Raking has variances; logit failures are counted, never hidden.
ok <- est$status == "ok" & est$target == "total_enrolled"
for (mm in c("raking", "logit", "linear")) {
  x <- est[ok & est$method == mm, ]
  nv <- sum(is.finite(x$se) & x$se > 0)
  add(paste("runs with variance:", mm), nv, paste("of", sum(est$target == "total_enrolled" & est$method == mm)),
      if (mm == "logit") TRUE else nv > 0.95 * nrow(x),
      if (mm == "logit") "bounded calibration: runs where a replicate cannot be calibrated have no variance" else "")
}
lf <- est[est$method == "logit" & est$target == "total_enrolled", ]
tf <- table(lf$scenario[lf$status != "ok"])
add("logit failed runs (point calibration)", sum(lf$status != "ok"), "", TRUE,
    paste(names(tf), tf, sep = ": ", collapse = "; "))

# Region groups without respondents.
rg <- paste0("enrolled_rg_", region_group_order())
z <- est[est$target %in% rg & est$status == "ok" & !is.na(est$estimate) & est$estimate == 0, ]
z$region_group <- sub("^enrolled_rg_", "", z$target)
zc <- unique(z[, c("replicate", "scenario", "region_group")])
add("region-group estimates equal to 0 (rows)", nrow(z), "", TRUE,
    paste(nrow(zc), "replicate x scenario cases; groups:", paste(unique(zc$region_group), collapse = ", ")))
add("region-group zero estimates with se = 0 (interval [0, 0])", sum(z$se == 0, na.rm = TRUE), "", TRUE,
    "not valid intervals; counted as non-coverage; see regional_zero_respondent_cases.csv")

out <- do.call(rbind, chk)
write_csv_utf8(out, file.path(tdir, "mc_integrity_checks.csv"))
write_csv_utf8(z[order(z$scenario, z$replicate, z$method), c("replicate", "scenario", "method", "region_group", "estimate", "se", "status")],
               file.path(tdir, "regional_zero_respondent_cases.csv"))
print(out[, c("check", "value", "expected", "status")], row.names = FALSE)
if (any(out$status != "pass")) { cat("MONTE CARLO CHECKS FAILED\n"); quit(status = 1) }
cat("MONTE CARLO CHECKS OK\n")
