# Conditional reconstructions and anomaly flags.
#
# Published values (`value`) are never overwritten and are the default input
# of every analysis. A separate column `value_reconstructed` is filled ONLY
# for cells where a value can be reconstructed under an explicit, documented
# assumption; it is empty everywhere else. Using it is always an explicit,
# opt-in choice (see `pick_value()`), and any result that uses it must say so.
#
# Reconstructions are NOT official corrections: they have not been confirmed
# by DREES. Suppressed cells ("s.") are never reconstructed or imputed.

# R01 - Sex breakdown of Parcoursup applicants for DEEJE.
# Observed: DEEJE!D73 = 0 (women), DEEJE!E73 = 0 (men), DEEJE!F73 > 0 (total),
# so F + M != T.
# Assumption (additivity): the TOTAL sheet is the exact sum of the 15 diploma
# sheets for this item, and the published TOTAL and other-diploma values are
# correct. Under this assumption, DEEJE women (men) = TOTAL women (men) - sum of
# the other diplomas. The reconstruction is kept only if the two derived values
# add up exactly to the published DEEJE total (a necessary, not sufficient,
# consistency condition: it does not prove the assumption).
reconstruct_r01_parcoursup_deeje <- function(nat) {
  it <- "parcoursup_applicants"
  pa <- nat[nat$item == it, ]
  dj <- pa[pa$diploma_code == "DEEJE", ]
  get <- function(df, s) df$value[df$sex == s]
  if (nrow(dj) != 3 || !all(dj$value_status == "observed")) return(NULL)
  if (!(get(dj, "F") == 0 && get(dj, "M") == 0 && get(dj, "T") > 0)) return(NULL)

  derive <- function(s) {
    tot <- pa[pa$diploma_code == "ALL" & pa$sex == s, ]
    oth <- pa[!pa$diploma_code %in% c("ALL", "DEEJE") & pa$sex == s, ]
    if (tot$value_status != "observed" || !all(oth$value_status == "observed")) return(NA)
    tot$value - sum(oth$value)
  }
  f <- derive("F"); m <- derive("M")
  if (is.na(f) || is.na(m) || f < 0 || m < 0 || f + m != get(dj, "T")) return(NULL)

  data.frame(
    reconstruction_id = "R01",
    source_sheet = "DEEJE",
    source_cell = dj$source_cell[match(c("F", "M"), dj$sex)],
    item = it, sex = c("F", "M"),
    value_published = c(0, 0),
    value_reconstructed = c(f, m),
    status = "conditional reconstruction - not confirmed by DREES",
    assumption = paste(
      "Additivity: TOTAL = sum of the 15 diploma sheets for this item, and the",
      "published TOTAL and other-diploma values are correct."),
    justification = paste0(
      "Published F + M = 0 while T = ", get(dj, "T"), " (rule N01 fails). ",
      "TOTAL minus the other diplomas gives F = ", f, ", M = ", m,
      "; F + M = ", f + m, " equals the published DEEJE total (consistency ",
      "condition satisfied, assumption not proven)."),
    stringsAsFactors = FALSE
  )
}

empty_reconstruction_log <- function() {
  data.frame(reconstruction_id = character(), source_sheet = character(),
             source_cell = character(), item = character(), sex = character(),
             value_published = numeric(), value_reconstructed = numeric(),
             status = character(), assumption = character(),
             justification = character(), stringsAsFactors = FALSE)
}

apply_reconstructions <- function(nat) {
  log <- reconstruct_r01_parcoursup_deeje(nat)
  if (is.null(log)) log <- empty_reconstruction_log()
  nat$value_reconstructed <- NA_real_
  nat$reconstruction_id <- NA_character_
  for (i in seq_len(nrow(log))) {
    j <- which(nat$source_sheet == log$source_sheet[i] & nat$source_cell == log$source_cell[i])
    # Guard: never reconstruct a suppressed / unavailable cell.
    stopifnot(length(j) == 1, nat$value_status[j] == "observed")
    nat$value_reconstructed[j] <- log$value_reconstructed[i]
    nat$reconstruction_id[j] <- log$reconstruction_id[i]
  }
  attr(nat, "reconstructions") <- log
  nat
}

#' Value to use in an analysis. Published values by default; reconstructed
#' values only when explicitly requested, and only where they exist.
pick_value <- function(df, use_reconstructed = FALSE) {
  if (!use_reconstructed || !"value_reconstructed" %in% names(df)) return(df$value)
  ifelse(is.na(df$value_reconstructed), df$value, df$value_reconstructed)
}

# Attach the ids of failed/flagged rules to the records whose cells they cite.
attach_qc_flags <- function(df, qc) {
  bad <- qc[qc$status %in% c("fail", "flag"), ]
  tokens <- regmatches(bad$cells, gregexpr("[^;=]+![A-Z]+[0-9]+", bad$cells))
  link <- data.frame(ref = unlist(tokens),
                     rule_id = rep(bad$rule_id, lengths(tokens)),
                     stringsAsFactors = FALSE)
  link <- unique(link)
  flags <- tapply(link$rule_id, link$ref, function(x) paste(sort(unique(x)), collapse = ";"))
  df$qc_flags <- unname(flags[paste0(df$source_sheet, "!", df$source_cell)])
  df
}
