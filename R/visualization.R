# Figures in base R graphics (grDevices/graphics).
# ggplot2 cannot be loaded on the development machine (Windows Smart App
# Control blocks the compiled code of vctrs/S7, see docs/environment.md), so
# figures are drawn with base graphics, which need no extra package.
# Every figure is written as PNG together with the exact data it plots (CSV).

fig_palette <- c(blue = "#0072B2", orange = "#E69F00", green = "#009E73",
                 red = "#D55E00", purple = "#CC79A7", sky = "#56B4E9",
                 yellow = "#F0E442", grey = "#7F7F7F", dark = "#333333")

diploma_short <- function(code) {
  map <- c(ALL = "All diplomas", DEAES = "AES", DEAF = "AF", DETISF = "TISF", DEME = "ME",
           DEETS = "ETS", DEES = "ES", DEEJE = "EJE", DECESF = "CESF", DEASS = "ASS",
           DPF = "DPF", MJPM = "MJPM", DEMF = "MF", CAFERUIS = "CAFERUIS",
           CAFDES = "CAFDES", DEIS = "DEIS", DEAMP = "AMP", DEAVS = "AVS (CAFAD)")
  out <- unname(map[code]); out[is.na(out)] <- code[is.na(out)]; out
}

#' Open a PNG device, draw, close, and write the plotted data next to it
#' (write_data = FALSE redraws a figure from its existing CSV without rewriting it).
save_figure <- function(name, data, draw, width = 1800, height = 1100,
                        dir = proj_path("results", "figures"), write_data = TRUE) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  png(file.path(dir, paste0(name, ".png")), width = width, height = height, res = 200)
  op <- par(no.readonly = TRUE)
  on.exit({ par(op); dev.off() }, add = TRUE)
  par(family = "sans", cex.main = 1.05, font.main = 2, las = 1, bty = "n",
      col.axis = fig_palette[["dark"]], col.lab = fig_palette[["dark"]])
  draw(data)
  if (write_data) write_csv_utf8(data, file.path(dir, paste0(name, ".csv")))
  invisible(file.path(dir, paste0(name, ".png")))
}

fig_note <- function(txt, line = 3.6) {
  mtext(txt, side = 1, line = line, adj = 0, cex = 0.62, col = fig_palette[["grey"]])
}

hgrid <- function(at) abline(h = at, col = "#E5E5E5", lwd = 0.8)
vgrid <- function(at) abline(v = at, col = "#E5E5E5", lwd = 0.8)

# --- Time series ---------------------------------------------------------------
plot_series_lines <- function(d, title, ylab, note, year_range, breaks = NULL, legend_pos = "topleft") {
  groups <- unique(d$group)
  cols <- unname(fig_palette[seq_along(groups)])
  par(mar = c(6, 5.2, 3, 1.5))
  yl <- c(0, max(d$value, na.rm = TRUE) * 1.08)
  plot(NA, xlim = year_range, ylim = yl, xlab = "", ylab = "", main = title, axes = FALSE)
  title(ylab = ylab, line = 4)
  at <- pretty(yl); hgrid(at)
  axis(2, at = at, labels = format(at, big.mark = " ", scientific = FALSE), lwd = 0, cex.axis = 0.8)
  axis(1, at = pretty(year_range), lwd = 0, cex.axis = 0.8)
  for (b in breaks) {
    abline(v = b$year, lty = 3, col = fig_palette[["grey"]])
    right <- b$year > year_range[1] + 0.8 * diff(year_range)
    text(b$year, yl[2], b$label, pos = if (right) 2 else 4, cex = 0.6, col = fig_palette[["grey"]])
  }
  for (i in seq_along(groups)) {
    x <- d[d$group == groups[i], ]; x <- x[order(x$year), ]
    # Break the line where consecutive available years are not adjacent
    # (e.g. 2001 not surveyed) or where the series changes block.
    seg <- cumsum(c(1, diff(x$year) > 1))
    for (s in unique(seg)) lines(x$year[seg == s], x$value[seg == s], col = cols[i], lwd = 2)
    points(x$year, x$value, col = cols[i], pch = 16, cex = 0.35)
  }
  legend(legend_pos, legend = groups, col = cols, lwd = 2, bty = "n", cex = 0.7)
  fig_note(note)
}

# --- Bar charts ------------------------------------------------------------------
plot_hbar <- function(values, labels, title, xlab, note, col = fig_palette[["blue"]],
                      ref = NULL, digits = 0, suffix = "") {
  o <- order(values)
  par(mar = c(6, 9, 3, 3.5))
  xl <- c(0, max(values, na.rm = TRUE) * 1.15)
  bp <- barplot(values[o], names.arg = labels[o], horiz = TRUE, col = col, border = NA,
                xlim = xl, main = title, xlab = "", axes = FALSE, cex.names = 0.7)
  title(xlab = xlab, line = 2.2, cex.lab = 0.85)
  at <- pretty(xl); axis(1, at = at, labels = format(at, big.mark = " "), lwd = 0, cex.axis = 0.75)
  if (!is.null(ref)) {
    abline(v = ref$value, lty = 2, col = fig_palette[["red"]])
    text(ref$value, max(bp) + 0.9, ref$label, cex = 0.6, col = fig_palette[["red"]], xpd = TRUE, pos = 2)
  }
  # Value labels: inside the bar end for long bars, outside for short ones.
  lab <- paste0(formatC(values[o], format = "f", digits = digits, big.mark = " "), suffix)
  inside <- !is.na(values[o]) & values[o] > 0.3 * xl[2]
  text(values[o], bp, lab, pos = ifelse(inside, 2, 4), cex = 0.58, xpd = TRUE,
       col = ifelse(inside, "white", fig_palette[["dark"]]))
  fig_note(note)
}

plot_stacked_share <- function(mat, title, note, cols, legend_labels) {
  # mat: rows = categories, columns = groups; columns sum to 100.
  par(mar = c(5, 9, 5, 1))
  barplot(mat, horiz = TRUE, col = cols, border = "white", main = "",
          axes = FALSE, cex.names = 0.7, xlim = c(0, 100))
  title(main = title, line = 3)
  axis(1, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), " %"), lwd = 0, cex.axis = 0.75)
  legend("top", inset = c(0, -0.07), legend = legend_labels, fill = cols, border = NA,
         bty = "n", horiz = TRUE, cex = 0.62, xpd = TRUE)
  fig_note(note, line = 2.6)
}

# --- F20: regional totals, relative RMSE by method ------------------------------
#' Draw F20 from its data (columns region_group, method, relative_rmse_pct).
#' The legend sits in the top margin so that it never covers the bars.
draw_regional_rmse <- function(d) {
  meths <- c("full_response", "naive", "classes", "linear"); rgs <- region_group_order()
  pal <- unname(fig_palette)[1:4]
  v <- as.numeric(d$relative_rmse_pct)
  mat <- sapply(meths, function(m) v[d$method == m][match(rgs, d$region_group[d$method == m])])
  par(mar = c(5, 6, 5, 1))
  barplot(t(mat), beside = TRUE, horiz = TRUE, names.arg = rgs, las = 1, cex.names = 0.65, border = NA,
          col = pal, axes = FALSE, xlim = c(0, max(mat, na.rm = TRUE) * 1.05))
  title(main = "Regional totals of enrolment: relative RMSE (MAR 25 %)", line = 3)
  axis(1, lwd = 0, cex.axis = 0.7); mtext("relative RMSE (%)", side = 1, line = 2.2, cex = 0.7)
  legend("top", inset = c(0, -0.075), legend = meths, fill = pal, border = NA, bty = "n", cex = 0.65,
         horiz = TRUE, xpd = NA)
  fig_note("Region groups defined a priori (>= ~40 programmes). Linear calibration uses region-group margins.", line = 3.4)
}
