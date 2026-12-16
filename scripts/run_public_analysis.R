# Phase 4 - Analysis of the public DREES data.
# Reads the processed tables of step 03 (never the raw files) and writes:
#   results/tables/  indicators 2024, long-series totals and changes,
#                    reproduction of DREES published figures;
#   results/figures/ PNG figures (base R graphics) + the CSV data of each.
# Usage (from the project root): Rscript scripts/run_public_analysis.R

source("R/paths.R")
source(proj_path("R", "io.R"))
load_project_functions()

p <- load_processed()
nat <- p$nat; reg <- p$reg; series <- p$series
tdir <- proj_path("results", "tables")
dir.create(tdir, recursive = TRUE, showWarnings = FALSE)

# --- Indicators 2024 ------------------------------------------------------------
ind <- compute_indicators_2024(nat, reg)
write_csv_utf8(ind, file.path(tdir, "indicators_2024.csv"))

# --- Long series: annual totals, changes, per-diploma series --------------------
tot <- series_annual_totals(series)
write_csv_utf8(tot, file.path(tdir, "series_annual_totals.csv"))
sbd <- series_by_diploma(series)
write_csv_utf8(sbd, file.path(tdir, "series_by_diploma.csv"))

# Period changes on a constant scope (DPF/MJPM excluded), up to 2024.
periods <- data.frame(from = c(1982, 1990, 2000, 2010, 2019, 2020, 2023),
                      to = c(1990, 2000, 2010, 2019, 2024, 2024, 2024))
pc <- do.call(rbind, lapply(c("enrolled_total", "enrolled_year1", "graduates", "n_trainings"), function(m) {
  t <- tot[tot$measure == m, ]
  a <- t$total_excl_dpf_mjpm[match(periods$from, t$year)]
  b <- t$total_excl_dpf_mjpm[match(periods$to, t$year)]
  data.frame(measure = m, from = periods$from, to = periods$to, value_from = a, value_to = b,
             change_pct = pct_change(a, b),
             annual_avg_pct = 100 * ((b / a)^(1 / (periods$to - periods$from)) - 1),
             scope = "all diplomas excluding DPF and MJPM (constant scope)")
}))
write_csv_utf8(pc, file.path(tdir, "series_period_changes.csv"))

# --- Reproduction of DREES figures ---------------------------------------------
rep <- reproduce_drees(nat, series)
write_csv_utf8(rep, file.path(tdir, "drees_reproduction.csv"))

# --- Figures ---------------------------------------------------------------------
yr_max <- 2024  # analysis horizon (2025 is in the tables, not in the trend figures)
src_sl <- "Source: DREES, enquete Ecoles - series longues 1967-2025. France entiere."
src_24 <- "Source: DREES, enquete Ecoles 2024. France entiere (metropole + DROM)."

# F01 - Total enrolment, with and without DPF/MJPM.
e <- tot[tot$measure == "enrolled_total" & tot$year <= yr_max, ]
d1 <- rbind(data.frame(group = "All diplomas (DPF/MJPM from 2020)", year = e$year, value = e$total),
            data.frame(group = "Constant scope: excluding DPF and MJPM", year = e$year,
                       value = e$total_excl_dpf_mjpm))
save_figure("F01_enrolment_total_1982_2024", d1, function(d) plot_series_lines(
  d, "Students enrolled in social work training, 1982-2024", "Enrolled students",
  paste(src_sl, "No survey in 2001 (line broken). DPF and MJPM enter the scope in 2020."),
  c(1982, yr_max), breaks = list(list(year = 2020, label = "DPF/MJPM in scope")), "topleft"))

# F02 - Enrolment by main diploma (harmonised across the 2021 level change).
main <- c("DEES", "DEAES", "DEAMP", "DEAVS", "DEASS", "DEEJE", "DEME")
d2 <- sbd[sbd$measure == "enrolled_total" & sbd$diploma_code %in% main & sbd$year <= yr_max &
            sbd$value_status == "observed", c("diploma_code", "year", "value")]
d2$group <- diploma_short(d2$diploma_code)
d2 <- d2[, c("group", "diploma_code", "year", "value")]
save_figure("F02_enrolment_main_diplomas_1982_2024", d2, function(d) plot_series_lines(
  d, "Enrolment by main diploma, 1982-2024", "Enrolled students",
  paste(src_sl, "AMP/AVS replaced by AES in 2016. ES, ASS, EJE: level 5 to 6 in 2021 (merged).\nEJE 1991: published total (134) is below year-1 enrolment (990), an anomaly of the source kept as published."),
  c(1982, yr_max), breaks = list(list(year = 2016, label = "AES replaces AMP/AVS")), "topleft"))

# F03 - Graduates (excluding VAE), 1967-2024.
g <- tot[tot$measure == "graduates" & tot$year <= yr_max, ]
d3 <- rbind(data.frame(group = "All diplomas (DPF/MJPM from 2020)", year = g$year, value = g$total),
            data.frame(group = "Constant scope: excluding DPF and MJPM", year = g$year,
                       value = g$total_excl_dpf_mjpm))
save_figure("F03_graduates_1967_2024", d3, function(d) plot_series_lines(
  d, "Graduates (excluding VAE and reduced schooling), 1967-2024", "Graduates",
  paste(src_sl, "Graduates sheet also cites SESI (survey starts in 1982). Diplomas enter at their creation."),
  c(1967, yr_max), breaks = list(list(year = 2020, label = "DPF/MJPM in scope")), "topleft"))

# F04 - Enrolment by diploma in 2024: year 1 vs later years.
dips <- diploma_order()
e_all <- ind[ind$indicator == "enrolled_total" & ind$group %in% dips, ]
e_y1 <- ind[ind$indicator == "enrolled_year1" & ind$group %in% dips, ]
d4 <- data.frame(diploma_code = e_all$group, label = diploma_short(e_all$group),
                 enrolled_total = e_all$value, enrolled_year1 = e_y1$value[match(e_all$group, e_y1$group)])
d4$enrolled_later_years <- d4$enrolled_total - d4$enrolled_year1
save_figure("F04_enrolment_by_diploma_2024", d4, function(d) {
  o <- order(d$enrolled_total)
  par(mar = c(6, 7, 3, 1))
  m <- rbind(d$enrolled_year1[o], d$enrolled_later_years[o])
  barplot(m, names.arg = d$label[o], horiz = TRUE, border = NA, axes = FALSE,
          col = c(fig_palette[["blue"]], fig_palette[["sky"]]), cex.names = 0.7,
          main = "Enrolled students by diploma, 2024", xlim = c(0, 17000))
  axis(1, at = seq(0, 16000, 4000), labels = format(seq(0, 16000, 4000), big.mark = " "), lwd = 0, cex.axis = 0.75)
  legend("bottomright", c("Year 1", "Years 2 and 3"), fill = c(fig_palette[["blue"]], fig_palette[["sky"]]),
         border = NA, bty = "n", cex = 0.7)
  fig_note(paste(src_24, "Total: 57 190 enrolled, of which 28 949 in year 1."))
})

# F05 - Share of women by diploma, 2024.
w <- ind[ind$indicator == "share_women_enrolled", ]
d5 <- data.frame(diploma_code = w$group, label = diploma_short(w$group), share_women = w$value,
                 women = w$numerator, enrolled = w$denominator)
d5f <- d5[d5$diploma_code != "ALL", ]
save_figure("F05_share_women_by_diploma_2024", d5, function(d) plot_hbar(
  d5f$share_women, d5f$label, "Share of women among enrolled students, 2024", "%",
  paste(src_24, "Dashed line: all diplomas."), col = fig_palette[["purple"]],
  ref = list(value = d$share_women[d$diploma_code == "ALL"], label = "All: 82.6 %"), digits = 1, suffix = " %"))

# F06 - Regional distribution of enrolment, 2024.
geo <- geo_reference()
rg <- ind[ind$indicator == "enrolled_by_region", ]
rp <- ind[ind$indicator == "programmes_total_by_region", ]
d6 <- data.frame(geo_code = rg$group, region = geo$geo_name[match(rg$group, geo$geo_code)],
                 enrolled = rg$value, programmes = rp$value[match(rg$group, rp$group)],
                 share_enrolled = ind$value[ind$indicator == "share_enrolled_by_region"][match(rg$group,
                                   ind$group[ind$indicator == "share_enrolled_by_region"])])
save_figure("F06_enrolment_by_region_2024", d6, function(d) plot_hbar(
  d$enrolled, d$region, "Enrolled students by region, 2024", "Enrolled students",
  paste(src_24, "Region of the training establishment."), col = fig_palette[["green"]]),
  height = 1300)

# F07 - Success rate by diploma, 2024.
sr <- ind[ind$indicator == "success_rate", ]
d7 <- data.frame(diploma_code = sr$group, label = diploma_short(sr$group), success_rate = sr$value,
                 graduates = sr$numerator, candidates = sr$denominator, note = sr$note)
d7f <- d7[d7$diploma_code != "ALL" & !is.na(d7$success_rate), ]
save_figure("F07_success_rate_by_diploma_2024", d7, function(d) plot_hbar(
  d7f$success_rate, d7f$label, "Exam success rate by diploma, 2024 (standard route)", "%",
  paste(src_24, "\nGraduates / candidates sitting the exams, excluding VAE and reduced schooling."),
  col = fig_palette[["blue"]], ref = list(value = d$success_rate[d$diploma_code == "ALL"],
                                          label = "All: 88.7 %"), digits = 1, suffix = " %"))

# F08 - Main reason for definitive interruption, 2024.
rr <- ind[ind$indicator == "share_interruption_reason" & ind$group == "ALL", ]
reason_lab <- c(personal = "Personal", transfer_reorientation = "Transfer / reorientation",
                academic = "Academic difficulties", exclusion = "Exclusion",
                internship_workstudy = "Internship / work-study", job_situation_change = "Job situation change",
                financial = "Financial", other = "Other", unknown = "Unknown")
d8 <- data.frame(reason = rr$category, label = unname(reason_lab[rr$category]), share = rr$value,
                 n = rr$numerator, total = rr$denominator)
save_figure("F08_interruption_reasons_2024", d8, function(d) plot_hbar(
  d$share, d$label, "Main reason for definitive interruption, 2024", "% of definitive interruptions",
  paste(src_24, "4 230 definitive interruptions, all diplomas."), col = fig_palette[["orange"]],
  digits = 1, suffix = " %"))

# F09 - Interruption rates 2011-2025, with the 2022 definition break.
ir <- sbd[sbd$measure %in% c("interruption_rate", "interruption_rate_year1") & sbd$diploma_code == "ALL" &
            sbd$value_status == "observed", c("measure", "year", "value")]
ir$group <- ifelse(ir$measure == "interruption_rate", "All students", "Year-1 students")
ir$definition <- ifelse(ir$year >= 2022, "definitive interruptions", "interruptions without announced deferral")
d9 <- ir[, c("group", "measure", "year", "value", "definition")]
save_figure("F09_interruption_rates_2011_2025", d9, function(d) {
  par(mar = c(6, 5, 3, 1.5))
  plot(NA, xlim = c(2011, 2025), ylim = c(0, max(d$value) * 1.15), axes = FALSE, xlab = "",
       ylab = "%", main = "Interruption rates, 2011-2025 (published rates)")
  rect(2021.5, 0, 2025.5, max(d$value) * 1.15, col = "#F3F3F3", border = NA)
  text(2021.6, max(d$value) * 1.12, "From 2022: definitive interruptions only", pos = 4, cex = 0.6,
       col = fig_palette[["grey"]])
  hgrid(pretty(c(0, max(d$value)))); axis(2, lwd = 0, cex.axis = 0.8); axis(1, at = 2011:2025, lwd = 0, cex.axis = 0.65)
  cols <- c(fig_palette[["blue"]], fig_palette[["red"]])
  for (i in 1:2) {
    x <- d[d$group == unique(d$group)[i], ]
    for (per in list(x$year <= 2021, x$year >= 2022)) lines(x$year[per], x$value[per], col = cols[i], lwd = 2)
    points(x$year, x$value, col = cols[i], pch = 16, cex = 0.5)
  }
  legend("bottomleft", unique(d$group), col = cols, lwd = 2, bty = "n", cex = 0.7)
  fig_note(paste(src_sl, "Break in 2022: the two periods are not comparable; lines are not joined."))
})

# F10 - Legal status of programmes by diploma, 2024.
ls_ <- ind[ind$indicator == "share_programmes_by_legal_status", ]
d10 <- data.frame(diploma_code = ls_$group, status = ls_$category, share = ls_$value,
                  n = ls_$numerator, programmes = ls_$denominator)
save_figure("F10_programmes_legal_status_2024", d10, function(d) {
  st <- c("public", "private_nonprofit", "private_other", "undefined")
  g <- c("ALL", diploma_order())
  m <- sapply(g, function(x) d$share[d$diploma_code == x][match(st, d$status[d$diploma_code == x])])
  m[is.na(m)] <- 0
  colnames(m) <- diploma_short(g)
  plot_stacked_share(m[, ncol(m):1], "Programmes by legal status of the establishment, 2024",
                     paste(src_24, "Share of programmes (formations), not of establishments."),
                     c(fig_palette[["blue"]], fig_palette[["green"]], fig_palette[["orange"]], fig_palette[["grey"]]),
                     c("Public", "Private non-profit", "Other private", "Undefined"))
}, height = 1300)

# F11 - Funding of training, 2024 (share of fundings).
fu <- ind[ind$indicator == "share_of_fundings" & ind$group == "ALL", ]
fund_lab <- c(regional_council = "Regional council", departmental_council = "Departmental council",
              pole_emploi = "Pole emploi", opco = "OPCO", employers = "Employers", other_bodies = "Other bodies")
d11 <- data.frame(funder = fu$category, label = unname(fund_lab[fu$category]), share = fu$value,
                  n = fu$numerator, total_fundings = fu$denominator)
save_figure("F11_funding_2024", d11, function(d) plot_hbar(
  d$share, d$label, "Funding of students' training, 2024", "% of fundings",
  paste(src_24, "A student may have several fundings; item non-response exists (anomaly A4)."),
  col = fig_palette[["sky"]], digits = 1, suffix = " %"))

# F12 - Routes to the diploma, 2024.
gs <- ind[ind$indicator == "graduates_standard" & ind$group %in% dips, ]
gr <- ind[ind$indicator == "graduates_reduced_schooling" & ind$group %in% dips, ]
gp <- ind[ind$indicator == "graduates_partial_vae" & ind$group %in% dips, ]
gv <- ind[ind$indicator == "vae_full_validation", ]
d12 <- data.frame(diploma_code = dips, label = diploma_short(dips),
                  standard = gs$value[match(dips, gs$group)],
                  reduced_schooling = gr$value[match(dips, gr$group)],
                  partial_vae = gp$value[match(dips, gp$group)],
                  full_vae = gv$value[match(dips, gv$group)])
save_figure("F12_routes_to_diploma_2024", d12, function(d) {
  m <- t(as.matrix(d[, c("standard", "reduced_schooling", "partial_vae", "full_vae")]))
  m[is.na(m)] <- 0
  o <- order(colSums(m))
  par(mar = c(6, 7, 3, 1))
  barplot(m[, o], names.arg = d$label[o], horiz = TRUE, border = NA, axes = FALSE, cex.names = 0.7,
          col = c(fig_palette[["blue"]], fig_palette[["sky"]], fig_palette[["yellow"]], fig_palette[["orange"]]),
          main = "Diplomas awarded by route, 2024")
  axis(1, lwd = 0, cex.axis = 0.75)
  legend("bottomright", c("Standard route", "Reduced schooling", "Partial VAE (graduates)", "Full VAE"),
         fill = c(fig_palette[["blue"]], fig_palette[["sky"]], fig_palette[["yellow"]], fig_palette[["orange"]]),
         border = NA, bty = "n", cex = 0.65)
  fig_note(paste(src_24, "\nCells 's.' or 'n.d' (CAFDES full VAE) and DPF/MJPM (no VAE table) are drawn as 0; see CSV."))
})

# --- Console summary -------------------------------------------------------------
cat("\nIndicators 2024:", nrow(ind), "rows,", length(unique(ind$indicator)), "indicators\n")
cat("Reproduction of DREES figures:\n")
print(table(rep$computation, rep$status))
print(rep[, c("figure_id", "name", "computed_value", "official_value", "status")], row.names = FALSE)
cat("\nFigures:", length(list.files(proj_path("results", "figures"), pattern = "png$")), "\n")
