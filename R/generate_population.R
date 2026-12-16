# Phase 5 - Fully SYNTHETIC population of training units (establishment x
# programme) for methodological experiments on sampling and estimation.
#
# NOTHING in this population describes a real school. Identifiers are
# artificial ("SYN-E0001"), establishments are invented groupings, and all unit
# values are random draws. Only published aggregate margins of the DREES 2024
# survey are used as targets (see population_parameters()):
#   - number of programmes per region x diploma ('Reg formation', all observed);
#   - enrolment per region x diploma (all observed) -> exact cell totals;
#   - national legal-status counts per diploma -> exact counts per diploma;
#   - national rates per diploma (year-1 share, share of women, definitive
#     interruptions / enrolment, candidates / enrolment, success rate) ->
#     expected values of random draws;
#   - change in enrolment 2023-2024 per diploma (long series) -> auxiliary
#     variable "last year's enrolment".
# Suppressed national cells ("s.") are never used nor reconstructed: for the
# diploma concerned the all-diploma rate is used as a modelling choice.

#' Run `expr` with a fixed, documented RNG and restore the caller's RNG state.
with_seed <- function(seed, expr) {
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = globalenv())
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
  on.exit({
    RNGkind(old_kind[1], old_kind[2], old_kind[3])
    if (had_seed) assign(".Random.seed", old_seed, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
  })
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  expr
}

#' Integer rounding that preserves the total (largest remainder method).
round_preserve_sum <- function(x, total = round(sum(x))) {
  if (!length(x)) return(integer())
  f <- floor(x)
  k <- total - sum(f)
  if (k > 0) {
    idx <- order(x - f, decreasing = TRUE)[seq_len(k)]
    f[idx] <- f[idx] + 1
  }
  as.integer(f)
}

#' Published margins used as targets (from the processed public tables).
population_parameters <- function(nat, reg, series) {
  dips <- diploma_order()
  geo <- geo_reference()
  regs <- geo$geo_code[!startsWith(geo$geo_code, "AGG_")]
  cell <- function(it) {
    r <- reg[reg$item == it & reg$sex == "T" & reg$training_year == "ALL" &
               reg$geo_code %in% regs & reg$diploma_code %in% dips, ]
    stopifnot(all(r$value_status == "observed"))
    r[, c("geo_code", "diploma_code", "value")]
  }
  prog <- cell("programmes_total"); names(prog)[3] <- "n_programmes"
  enr <- cell("enrolled"); names(enr)[3] <- "enrolled"
  cells <- merge(prog, enr, by = c("geo_code", "diploma_code"))
  cells <- cells[cells$n_programmes > 0, ]

  nv <- function(it, sex = "T", ty = "ALL") nat_vec(nat, it, c("ALL", dips), sex = sex, training_year = ty)
  rate <- function(num, den) {
    ok <- num$status == "observed" & den$status == "observed"
    r <- num$value / den$value
    pooled <- r[1]
    data.frame(diploma_code = dips, rate = ifelse(ok[-1], r[-1], pooled),
               source = ifelse(ok[-1], "diploma rate", "all-diploma rate (diploma cell suppressed, not used)"),
               stringsAsFactors = FALSE)
  }
  enr_n <- nv("enrolled")
  rates <- list(
    year1_share = rate(nv("enrolled", ty = "1"), enr_n),
    women_share = rate(nv("enrolled", sex = "F"), enr_n),
    definitive_interruption_propensity = rate(nv("interruptions_definitive"), enr_n),
    candidate_share = rate(nv("candidates_exam_standard"), enr_n),
    success_rate = rate(nv("graduates_standard"), nv("candidates_exam_standard")))

  status <- do.call(rbind, lapply(c("public", "private_nonprofit", "private_other", "undefined"), function(s) {
    x <- nat_vec(nat, paste0("programmes_", s), dips)
    data.frame(diploma_code = dips, legal_status = s, n = x$value, stringsAsFactors = FALSE)
  }))

  sbd <- series_by_diploma(series)
  tr <- do.call(rbind, lapply(dips, function(d) {
    ch <- series_change(sbd, "enrolled_total", d, 2023, 2024)
    data.frame(diploma_code = d, growth_2023_2024 = if (is.na(ch$value)) 0 else ch$value / 100)
  }))

  list(cells = cells, rates = rates, status = status, trend = tr,
       design = list(programmes_per_establishment = 2.5, size_cv = 0.6,
                     aux_noise_sd = 0.12, aux_noise_sd_mid = 0.38, aux_noise_sd_low = 1.00,
                     unit_rate_dispersion = 30,
                     capacity_margin = c(1.0, 1.3)))
}

#' Generate the synthetic population. One row per establishment x programme.
#'
#' version = "v1" (phase 5, unchanged): legal status is drawn per programme
#'   (random permutation of the published counts within each diploma), after
#'   establishments were formed, so one establishment can mix statuses.
#' version = "v2" (lot C): legal status is first drawn per programme exactly as
#'   in v1 (same published national counts per diploma), then establishments
#'   are formed WITHIN each region x status group. Every establishment therefore
#'   has a single legal status while the published margins (programmes and
#'   enrolment per region x diploma, status counts per diploma) remain exact.
#'   The price is a larger number of establishments (status groups cannot be
#'   pooled). v2 also adds two weaker auxiliaries of last year's enrolment
#'   (`enrolled_prev_mid`, `enrolled_prev_low`) for sensitivity analyses.
generate_population <- function(params, seed = 20261216, version = c("v1", "v2")) {
  version <- match.arg(version)
  if (version == "v2") return(generate_population_v2(params, seed))
  with_seed(seed, {
    cells <- params$cells; dz <- params$design
    # 1. Synthetic establishments per region and assignment of programmes:
    #    an establishment offers at most one programme of a given diploma.
    units <- list(); est_counter <- 0L
    for (g in sort(unique(cells$geo_code))) {
      cg <- cells[cells$geo_code == g, ]
      n_est <- max(max(cg$n_programmes), ceiling(sum(cg$n_programmes) / dz$programmes_per_establishment))
      est_ids <- sprintf("SYN-E%04d", est_counter + seq_len(n_est)); est_counter <- est_counter + n_est
      attract <- stats::rgamma(n_est, shape = 1.5)        # some establishments offer many programmes
      for (k in seq_len(nrow(cg))) {
        pick <- sample.int(n_est, cg$n_programmes[k], prob = attract)
        units[[length(units) + 1]] <- data.frame(
          establishment_id = est_ids[pick], region = g, diploma_code = cg$diploma_code[k],
          cell_enrolled = cg$enrolled[k], stringsAsFactors = FALSE)
      }
    }
    pop <- do.call(rbind, units)
    pop <- pop[order(pop$region, pop$establishment_id, pop$diploma_code), ]

    # 2. Current enrolment: cell total split by lognormal size weights,
    #    integer rounding preserving the published region x diploma total.
    sdlog <- sqrt(log(1 + dz$size_cv^2))
    pop$size_weight <- stats::rlnorm(nrow(pop), -sdlog^2 / 2, sdlog)
    key <- paste(pop$region, pop$diploma_code)
    pop$enrolled <- NA_integer_
    for (k in unique(key)) {
      i <- which(key == k)
      tot <- pop$cell_enrolled[i[1]]
      pop$enrolled[i] <- round_preserve_sum(tot * pop$size_weight[i] / sum(pop$size_weight[i]), tot)
    }

    # 3. Legal status: exact national counts per diploma, randomly permuted.
    pop$legal_status <- NA_character_
    for (d in unique(pop$diploma_code)) {
      i <- which(pop$diploma_code == d)
      s <- params$status[params$status$diploma_code == d, ]
      lab <- rep(s$legal_status, s$n)
      stopifnot(length(lab) == length(i))
      pop$legal_status[i] <- lab[sample.int(length(lab))]
    }

    # 4. Auxiliary: last year's enrolment (published diploma trend + noise).
    g <- params$trend$growth_2023_2024[match(pop$diploma_code, params$trend$diploma_code)]
    pop$enrolled_prev <- as.integer(round(pop$enrolled / (1 + g) *
                                            exp(stats::rnorm(nrow(pop), 0, dz$aux_noise_sd))))

    # 5. Variables of interest: binomial draws around published diploma rates,
    #    with unit heterogeneity (beta with precision `unit_rate_dispersion`).
    rate_for <- function(name) params$rates[[name]]$rate[match(pop$diploma_code, params$rates[[name]]$diploma_code)]
    unit_rate <- function(p) {
      p <- pmin(pmax(p, 1e-4), 1 - 1e-4)
      stats::rbeta(length(p), p * dz$unit_rate_dispersion, (1 - p) * dz$unit_rate_dispersion)
    }
    pop$enrolled_year1 <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(rate_for("year1_share")))
    pop$women <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(rate_for("women_share")))
    pop$interruptions_definitive <- stats::rbinom(nrow(pop), pop$enrolled,
                                                  unit_rate(rate_for("definitive_interruption_propensity")))
    pop$candidates <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(pmin(rate_for("candidate_share"), 0.99)))
    pop$graduates <- stats::rbinom(nrow(pop), pop$candidates, unit_rate(rate_for("success_rate")))
    m <- dz$capacity_margin
    pop$capacity_year1 <- as.integer(ceiling(pop$enrolled_year1 * stats::runif(nrow(pop), m[1], m[2])))

    # 6. Identifiers, size class and derived indicators.
    pop$unit_id <- sprintf("SYN-U%04d", seq_len(nrow(pop)))
    pop$size_class <- cut(pop$enrolled_prev, c(-Inf, 20, 60, 150, Inf),
                          labels = c("S1_le20", "S2_21_60", "S3_61_150", "S4_gt150"))
    pop$size_class <- as.character(pop$size_class)
    pop$is_private <- as.integer(pop$legal_status %in% c("private_nonprofit", "private_other"))
    pop$high_interruption <- as.integer(pop$enrolled > 0 &
                                          pop$interruptions_definitive / pmax(pop$enrolled, 1) > 0.10)
    pop$synthetic <- TRUE
    cols <- c("unit_id", "establishment_id", "region", "diploma_code", "legal_status", "size_class",
              "capacity_year1", "enrolled_prev", "enrolled", "enrolled_year1", "women",
              "interruptions_definitive", "candidates", "graduates", "is_private",
              "high_interruption", "synthetic")
    out <- pop[, cols]
    rownames(out) <- NULL
    attr(out, "seed") <- seed
    out
  })
}

#' Population v2: single legal status per establishment + weaker auxiliaries.
generate_population_v2 <- function(params, seed = 20261216) {
  with_seed(seed, {
    cells <- params$cells; dz <- params$design
    sd_mid <- if (is.null(dz$aux_noise_sd_mid)) 0.38 else dz$aux_noise_sd_mid
    sd_low <- if (is.null(dz$aux_noise_sd_low)) 1.00 else dz$aux_noise_sd_low

    # 1. One row per programme, legal status permuted within each diploma
    #    (exact published national counts per diploma).
    pop <- cells[rep(seq_len(nrow(cells)), cells$n_programmes), c("geo_code", "diploma_code", "enrolled")]
    names(pop) <- c("region", "diploma_code", "cell_enrolled")
    pop$legal_status <- NA_character_
    for (d in sort(unique(pop$diploma_code))) {
      i <- which(pop$diploma_code == d)
      s <- params$status[params$status$diploma_code == d, ]
      lab <- rep(s$legal_status, s$n)
      stopifnot(length(lab) == length(i))
      pop$legal_status[i] <- lab[sample.int(length(lab))]
    }

    # 2. Establishments formed within region x legal status; an establishment
    #    offers a diploma at most once (sampling without replacement).
    pop$establishment_id <- NA_character_
    est_counter <- 0L
    grp <- paste(pop$region, pop$legal_status, sep = "|")
    for (gk in sort(unique(grp))) {
      ig <- which(grp == gk)
      tab <- table(pop$diploma_code[ig])
      n_est <- max(max(tab), ceiling(length(ig) / dz$programmes_per_establishment))
      est_ids <- sprintf("SYN-E%04d", est_counter + seq_len(n_est)); est_counter <- est_counter + n_est
      attract <- stats::rgamma(n_est, shape = 1.5)
      for (d in names(tab)) {
        i <- ig[pop$diploma_code[ig] == d]
        pop$establishment_id[i] <- est_ids[sample.int(n_est, length(i), prob = attract)]
      }
    }
    pop <- pop[order(pop$region, pop$establishment_id, pop$diploma_code), ]

    # 3. Current enrolment (as in v1).
    sdlog <- sqrt(log(1 + dz$size_cv^2))
    pop$size_weight <- stats::rlnorm(nrow(pop), -sdlog^2 / 2, sdlog)
    key <- paste(pop$region, pop$diploma_code)
    pop$enrolled <- NA_integer_
    for (k in unique(key)) {
      i <- which(key == k)
      tot <- pop$cell_enrolled[i[1]]
      pop$enrolled[i] <- round_preserve_sum(tot * pop$size_weight[i] / sum(pop$size_weight[i]), tot)
    }

    # 4. Auxiliaries: last year's enrolment with three noise levels. The base
    #    auxiliary uses the v1 noise; `mid` and `low` add independent
    #    mean-one lognormal noise on top of the published diploma trend.
    g <- params$trend$growth_2023_2024[match(pop$diploma_code, params$trend$diploma_code)]
    base <- pop$enrolled / (1 + g)
    noise <- function(s) exp(stats::rnorm(nrow(pop), -s^2 / 2, s))
    pop$enrolled_prev <- as.integer(round(base * exp(stats::rnorm(nrow(pop), 0, dz$aux_noise_sd))))
    pop$enrolled_prev_mid <- as.integer(round(base * noise(sd_mid)))
    pop$enrolled_prev_low <- as.integer(round(base * noise(sd_low)))

    # 5. Variables of interest (as in v1).
    rate_for <- function(name) params$rates[[name]]$rate[match(pop$diploma_code, params$rates[[name]]$diploma_code)]
    unit_rate <- function(p) {
      p <- pmin(pmax(p, 1e-4), 1 - 1e-4)
      stats::rbeta(length(p), p * dz$unit_rate_dispersion, (1 - p) * dz$unit_rate_dispersion)
    }
    pop$enrolled_year1 <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(rate_for("year1_share")))
    pop$women <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(rate_for("women_share")))
    pop$interruptions_definitive <- stats::rbinom(nrow(pop), pop$enrolled,
                                                  unit_rate(rate_for("definitive_interruption_propensity")))
    pop$candidates <- stats::rbinom(nrow(pop), pop$enrolled, unit_rate(pmin(rate_for("candidate_share"), 0.99)))
    pop$graduates <- stats::rbinom(nrow(pop), pop$candidates, unit_rate(rate_for("success_rate")))
    m <- dz$capacity_margin
    pop$capacity_year1 <- as.integer(ceiling(pop$enrolled_year1 * stats::runif(nrow(pop), m[1], m[2])))

    # 6. Identifiers and derived variables.
    pop$unit_id <- sprintf("SYN-U%04d", seq_len(nrow(pop)))
    pop$size_class <- as.character(cut(pop$enrolled_prev, c(-Inf, 20, 60, 150, Inf),
                                       labels = c("S1_le20", "S2_21_60", "S3_61_150", "S4_gt150")))
    pop$is_private <- as.integer(pop$legal_status %in% c("private_nonprofit", "private_other"))
    pop$high_interruption <- as.integer(pop$enrolled > 0 &
                                          pop$interruptions_definitive / pmax(pop$enrolled, 1) > 0.10)
    pop$synthetic <- TRUE
    cols <- c("unit_id", "establishment_id", "region", "diploma_code", "legal_status", "size_class",
              "capacity_year1", "enrolled_prev", "enrolled_prev_mid", "enrolled_prev_low", "enrolled",
              "enrolled_year1", "women", "interruptions_definitive", "candidates", "graduates",
              "is_private", "high_interruption", "synthetic")
    out <- pop[, cols]
    rownames(out) <- NULL
    attr(out, "seed") <- seed
    attr(out, "version") <- "v2"
    out
  })
}

#' Legal-status coherence within establishments (diagnostic, any version).
establishment_status_coherence <- function(pop) {
  k <- tapply(pop$legal_status, pop$establishment_id, function(x) length(unique(x)))
  data.frame(n_establishments = length(k), n_mixed_status = sum(k > 1),
             share_mixed = mean(k > 1), programmes_per_establishment = nrow(pop) / length(k),
             stringsAsFactors = FALSE)
}

#' Correlations between the auxiliaries and the current enrolment.
auxiliary_correlations <- function(pop) {
  aux <- intersect(c("enrolled_prev", "enrolled_prev_mid", "enrolled_prev_low"), names(pop))
  data.frame(auxiliary = aux,
             cor_pearson = vapply(aux, function(a) stats::cor(pop[[a]], pop$enrolled), numeric(1)),
             cor_log = vapply(aux, function(a) stats::cor(log1p(pop[[a]]), log1p(pop$enrolled)), numeric(1)),
             total_aux = vapply(aux, function(a) sum(pop[[a]]), numeric(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

#' Structural checks of the generated population against its targets.
check_population <- function(pop, params) {
  chk <- function(id, ok, detail) data.frame(check = id, status = ifelse(ok, "pass", "fail"),
                                             detail = detail, stringsAsFactors = FALSE)
  agg <- aggregate(cbind(n = 1, enrolled = pop$enrolled) ~ region + diploma_code,
                   data = transform(pop, n = 1), FUN = sum)
  m <- merge(agg, params$cells, by.x = c("region", "diploma_code"), by.y = c("geo_code", "diploma_code"), all = TRUE)
  st <- as.data.frame(table(diploma_code = pop$diploma_code, legal_status = pop$legal_status), stringsAsFactors = FALSE)
  ms <- merge(st, params$status, by = c("diploma_code", "legal_status"), all = TRUE)
  ms$Freq[is.na(ms$Freq)] <- 0
  rbind(
    chk("unique_unit_id", !anyDuplicated(pop$unit_id), paste(nrow(pop), "units")),
    chk("unique_establishment_x_diploma", !anyDuplicated(paste(pop$establishment_id, pop$diploma_code)),
        "an establishment offers a diploma at most once"),
    chk("programme_counts_match", isTRUE(all(m$n == m$n_programmes)), "units per region x diploma = published programmes"),
    chk("enrolment_totals_match", isTRUE(all(m$enrolled.x == m$enrolled.y)), "enrolment per region x diploma = published"),
    chk("legal_status_counts_match", isTRUE(all(ms$Freq == ms$n)), "legal status counts per diploma = published"),
    chk("non_negative_integers", all(vapply(pop[, c("enrolled", "enrolled_prev", "enrolled_year1", "women",
                                                    "interruptions_definitive", "candidates", "graduates")],
                                            function(v) all(v >= 0 & v == round(v)), logical(1))), "counts"),
    chk("logical_bounds", all(pop$enrolled_year1 <= pop$enrolled & pop$women <= pop$enrolled &
                                pop$interruptions_definitive <= pop$enrolled & pop$graduates <= pop$candidates &
                                pop$candidates <= pop$enrolled & pop$capacity_year1 >= pop$enrolled_year1),
        "sub-populations within their parent"),
    chk("synthetic_ids_only", all(grepl("^SYN-U[0-9]{4}$", pop$unit_id) & grepl("^SYN-E[0-9]{4}$", pop$establishment_id)),
        "no real identifier"))
}
