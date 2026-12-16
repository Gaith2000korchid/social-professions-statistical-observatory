# Phase 6 - Correction of unit non-response by reweighting.
#
# All methods use ONLY information available for respondents and
# non-respondents alike (frame variables + design weights + response
# indicator). True propensities are used only by the "oracle" estimator,
# which is labelled as such and is not a method applicable in practice.
#
# Weight chain: w_nr_i = w_design_i * a_i for respondents, 0 otherwise.
#   design   : a_i = 1 (respondents keep their design weight; totals are
#              biased downwards by the response rate - shown for reference)
#   classes  : a_i = sum_{c} w_design / sum_{c, R=1} w_design in response class c
#              (weighting-class adjustment), classes = size class x DROM,
#              collapsed when a class has fewer than `min_resp` respondents
#   logistic : a_i = 1 / max(p_hat_i, floor), p_hat from a design-weighted
#              logistic regression of R on frame variables
#   pscore   : weighting-class adjustment within quintiles of p_hat
#   oracle   : a_i = 1 / p_true_i (evaluation benchmark only)
# Every function takes an n x K weight matrix (column 1 = full-sample design
# weights, other columns = bootstrap replicates) and re-runs the adjustment on
# each column, so replicate variances include the estimation of the response
# model.

diploma_family <- function(code) {
  ifelse(code %in% c("DEAES", "DEAF", "DETISF", "DEME"), "F1_level3_4",
  ifelse(code %in% c("DEES", "DEEJE", "DEETS", "DECESF", "DEASS"), "F2_level6", "F3_other"))
}

#' Collapse groups that have fewer than `min_resp` respondents with positive
#' weight: a deficient group is merged with its neighbour in `level_order`
#' (the neighbour with fewer respondents first). Returns the new grouping and
#' a log of the merges. Fails if fewer than `min_resp` respondents in total.
collapse_groups <- function(group, resp_ok, min_resp = 3L, level_order = sort(unique(group))) {
  group <- as.character(group)
  lv <- level_order[level_order %in% group]
  map <- stats::setNames(lv, lv)
  log <- character()
  if (sum(resp_ok) < min_resp) stop("Fewer than ", min_resp, " respondents in total: no adjustment possible", call. = FALSE)
  repeat {
    cur <- unique(map[lv])
    cnt <- tabulate(match(map[group][resp_ok], cur), nbins = length(cur)); names(cnt) <- cur
    if (all(cnt >= min_resp) || length(cur) == 1) break
    bad <- cur[which(cnt < min_resp)[1]]
    pos <- match(bad, cur)
    nb <- c(if (pos > 1) cur[pos - 1], if (pos < length(cur)) cur[pos + 1])
    tgt <- nb[which.min(cnt[nb])]
    newlab <- paste(tgt, bad, sep = "+")
    map[map %in% c(bad, tgt)] <- newlab
    log <- c(log, paste0(bad, " -> ", tgt))
  }
  list(group = unname(map[group]), log = log, n_groups = length(unique(map)))
}

#' Weighting-class adjustment on one weight vector.
class_adjust_vec <- function(w, r, cls, min_resp = 3L, level_order = NULL) {
  ok <- r == 1L & w > 0
  lo <- if (is.null(level_order)) sort(unique(cls)) else level_order
  cg <- collapse_groups(cls, ok, min_resp, lo)
  num <- tapply(w, cg$group, sum); den <- tapply(w * (r == 1L), cg$group, sum)
  a <- (num / den)[cg$group]
  if (any(!is.finite(a[r == 1L & w > 0]))) stop("Response class without respondent weight", call. = FALSE)
  out <- ifelse(r == 1L, w * a, 0); out[is.na(out)] <- 0
  list(w = unname(out), n_collapsed = length(cg$log), n_classes = cg$n_groups, log = paste(cg$log, collapse = "; "))
}

response_classes <- function(obs) {
  paste0(ifelse(obs$drom == 1L, "DROM", "METRO"), ".", obs$size_class)
}
response_class_order <- function() {
  as.vector(t(outer(c("METRO", "DROM"), c("S1_le20", "S2_21_60", "S3_61_150", "S4_gt150"), paste, sep = ".")))
}

#' Design-weighted logistic response model on frame variables.
fit_response_model <- function(obs, w) {
  d <- data.frame(r = obs$responded, lsize = log1p(obs$enrolled_prev), drom = obs$drom,
                  fam = diploma_family(obs$diploma_code))
  ww <- w / mean(w[w > 0])
  warn <- character()
  fit <- withCallingHandlers(
    stats::glm(r ~ lsize + drom + fam, family = stats::quasibinomial(), data = d, weights = ww,
               control = stats::glm.control(maxit = 50)),
    warning = function(cond) { warn <<- c(warn, conditionMessage(cond)); invokeRestart("muffleWarning") })
  p <- stats::fitted(fit)
  # Units with zero weight still need a prediction.
  p_all <- stats::predict(fit, newdata = d, type = "response")
  list(p = unname(p_all), converged = isTRUE(fit$converged),
       separation = any(p_all < 1e-6 | p_all > 1 - 1e-6) || length(warn) > 0,
       warnings = paste(unique(warn), collapse = "; "), coef = stats::coef(fit))
}

#' Unit non-response adjustment for every column of Wd.
#' @return list(W = n x K adjusted weights (0 for non-respondents),
#'              info = per-column diagnostics, p_hat = column-1 propensities)
nr_adjust <- function(obs, Wd, method = c("design", "classes", "logistic", "pscore", "oracle"),
                      p_oracle = NULL, floor = 0.05, min_resp = 3L) {
  method <- match.arg(method)
  Wd <- as.matrix(Wd); r <- obs$responded
  K <- ncol(Wd); W <- matrix(0, nrow(Wd), K)
  info <- data.frame(column = seq_len(K), status = "ok", converged = NA, separation = NA,
                     n_floor = NA_integer_, n_collapsed = NA_integer_, n_classes = NA_integer_,
                     message = "", stringsAsFactors = FALSE)
  p1 <- NULL
  for (k in seq_len(K)) {
    w <- Wd[, k]
    res <- tryCatch({
      switch(method,
        design = { W[, k] <- ifelse(r == 1L, w, 0) },
        classes = {
          a <- class_adjust_vec(w, r, response_classes(obs), min_resp, response_class_order())
          W[, k] <- a$w; info$n_collapsed[k] <- a$n_collapsed; info$n_classes[k] <- a$n_classes
          info$message[k] <- a$log
        },
        logistic = , pscore = {
          m <- fit_response_model(obs, w)
          info$converged[k] <- m$converged; info$separation[k] <- m$separation
          if (!m$converged) stop("logistic response model did not converge")
          if (k == 1) p1 <- m$p
          if (method == "logistic") {
            info$n_floor[k] <- sum(r == 1L & w > 0 & m$p < floor)
            W[, k] <- ifelse(r == 1L, w / pmax(m$p, floor), 0)
          } else {
            q <- stats::quantile(m$p[w > 0], seq(0, 1, 0.2), names = FALSE)
            cls <- paste0("Q", findInterval(m$p, unique(q), rightmost.closed = TRUE, all.inside = TRUE))
            a <- class_adjust_vec(w, r, cls, min_resp, sort(unique(cls)))
            W[, k] <- a$w; info$n_collapsed[k] <- a$n_collapsed; info$n_classes[k] <- a$n_classes
          }
          if (nchar(m$warnings)) info$message[k] <- m$warnings
        },
        oracle = {
          if (is.null(p_oracle)) stop("oracle needs the true propensities (evaluation only)")
          W[, k] <- ifelse(r == 1L, w / p_oracle, 0)
        })
      "ok"
    }, error = function(e) conditionMessage(e))
    if (!identical(res, "ok")) { info$status[k] <- "failed"; info$message[k] <- res; W[, k] <- NA }
  }
  if (any(W < 0, na.rm = TRUE)) stop("Negative non-response adjusted weight", call. = FALSE)
  list(W = W, info = info, p_hat = p1)
}
