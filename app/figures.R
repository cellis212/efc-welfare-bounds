scenario_labels <- c(main = "Main case", max = "Worst case", min = "Best case")
figure_titles <- c(scenarios = "Deadweight loss by scenario", relative = "Relative bounds (Figure 6)", main = "Main case (affine)",
                   max = "Worst case (upper bound)", min = "Best case (lower bound)",
                   sensitivity = "Bounds across band widths")
figure_colors <- c(demand = "#163D45", average = "#A3542D", marginal = "#167468",
                   area = "#A5D7C6", grid = "#E4E9E6")

format_welfare <- function(x) {
  if (x == 0 || (x >= .1 && x < 1e6)) return(formatC(x, format = "f", digits = 2, big.mark = ","))
  format(signif(x, 4), trim = TRUE, scientific = x < .001 || x >= 1e6)
}

scenario_pairs <- function(result) {
  affine <- affine_fit(result[names(efc_market)])
  list(main = affine$min, max = result$max, min = result$min)
}

market_xlim <- function(result, pairs) {
  Q <- result$Qeq
  efficient <- vapply(pairs, function(pair) demand_curve(pair$P_0, pair)$D, numeric(1))
  extent <- max(efficient) - Q
  if (extent <= 0) return(c(0, Q))
  c(max(0, Q - .05 * extent), min(result$N, Q + 1.10 * extent))
}

market_geometry <- function(pair) {
  # Split at the efficient price and every change in slope. At a kink the
  # adjacent pieces share quantity and price but can have different marginal costs.
  cuts <- c(pair$P_N, pair$P_0, pair$t_0, pair$tau, pair$v_s, pair$Peq)
  cuts <- sort(unique(cuts[cuts >= pair$P_N & cuts <= pair$Peq]))
  Map(function(lo, hi) {
    interior <- demand_curve(lo + (hi - lo) / 2, pair)
    curve <- demand_curve(seq(lo, hi, length.out = 501L), pair)
    curve$AC <- pair$Peq + pair$a * (curve$P - pair$Peq)
    curve$MC <- if (pair$kind == "max" && interior$stretch == 1L) {
      0  # The nonnegative marginal-cost constraint binds throughout this piece.
    } else if (pair$kind == "max" && interior$stretch == 3L) {
      curve$P  # The welfare wedge is zero throughout this piece.
    } else {
      curve$AC - pair$a * curve$D / interior$s
    }
    curve$shaded <- lo >= pair$P_0
    curve
  }, head(cuts, -1L), tail(cuts, -1L))
}

market_panel <- function(pair, xlim, colors, label = NULL, show_y = TRUE) {
  plot(NA, xlim = xlim, ylim = c(0, 1.08 * pair$Peq), xlab = "Quantity",
       ylab = if (show_y) "Price" else "", xaxt = "n", yaxt = "n", las = 1)
  xticks <- pretty(xlim, n = 4)
  axis(1, at = xticks[xticks >= par("usr")[1] & xticks <= par("usr")[2]])
  yticks <- axTicks(2)
  abline(h = yticks, col = colors["grid"])
  if (show_y) axis(2, at = yticks, las = 1)
  if (!is.null(label)) {
    mtext(label, side = 3, line = 1.35, adj = 0, font = 2, col = colors["demand"])
    mtext(paste("DWL =", format_welfare(pair$DWL)), side = 3, line = .12, adj = 0, cex = .85, col = "#425453")
  }
  pieces <- market_geometry(pair)
  shaded <- Filter(function(piece) piece$shaded[1L], pieces)
  for (area in shaded) {
    polygon(c(area$D, rev(area$D)), c(area$P, rev(area$MC)), col = colors["area"], border = NA)
  }
  if (length(shaded)) {
    ends <- rbind(head(shaded[[1L]], 1L), tail(shaded[[length(shaded)]], 1L))
    segments(ends$D, ends$MC, ends$D, ends$P, col = colors["marginal"])
  }
  for (piece in pieces) {
    lines(piece$D, piece$AC, lty = 2, lwd = 1.6, col = colors["average"])
    lines(piece$D, piece$MC, lty = 3, lwd = 2.2, col = colors["marginal"])
    lines(piece$D, piece$P, lwd = 2, col = colors["demand"])
  }
  points(pair$Qeq, pair$Peq, pch = 19, col = colors["demand"])
  if (pair$P_0 < pair$Peq) {
    points(demand_curve(pair$P_0, pair)$D, pair$P_0, pch = 21, bg = "white", col = colors["demand"])
  }
}

market_figure <- function(result, view, colors, title) {
  pairs <- scenario_pairs(result)
  xlim <- market_xlim(result, pairs)
  selected <- if (view == "scenarios") names(pairs) else view
  stacked <- length(selected) > 1L && par("din")[2] > par("din")[1]
  panels <- seq_along(selected)
  arrangement <- if (stacked) matrix(c(panels, length(panels) + 1L), ncol = 1L) else
    rbind(panels, rep(length(panels) + 1L, length(panels)))
  legend_height <- if (par("din")[1] < 5) .80 else .55
  layout(arrangement, heights = c(rep(1, nrow(arrangement) - 1L), lcm(2.54 * legend_height)))
  par(oma = c(0, 0, if (title) 2 else 0, 0), mar = c(3, 3.3, 2.9, .6),
      cex = 1, mex = .86, cex.axis = .82, cex.lab = .88, mgp = c(1.95, .55, 0))
  for (id in selected) {
    market_panel(pairs[[id]], xlim, colors, scenario_labels[[id]], show_y = stacked || id == selected[1L])
  }
  par(mar = rep(0, 4))
  plot.new()
  legend("center", c("Demand", "Average cost", "Marginal cost", "Deadweight loss", "Equilibrium", "Efficient allocation"),
         ncol = if (par("din")[1] < 5) 2 else 3, bty = "n", cex = .78,
         lty = c(1, 2, 3, 0, 0, 0), lwd = 2, pch = c(NA, NA, NA, 22, 19, 21),
         col = colors[c("demand", "average", "marginal", "marginal", "demand", "demand")],
         pt.bg = c(NA, NA, NA, colors["area"], NA, "white"), pt.cex = 1.25,
         text.col = "#263D3E", seg.len = 1.5, x.intersp = .6)
  if (title) mtext(sprintf("%s (r = %s)", figure_titles[[view]], format(result$r)),
                   side = 3, outer = TRUE, line = .5, font = 2, col = colors["demand"])
}

sensitivity_figure <- function(result, series, colors) {
  span <- range(c(series$lower, series$upper))
  pad <- if (diff(span) > 0) diff(span) * .16 else max(abs(span), 1) * .1
  xlim <- if (result$r == 0) c(0, .05) else c(0, result$r)
  plot(NA, xlim = xlim, ylim = span + c(-pad * .35, pad), xlab = "Gradient band width (r)",
       ylab = "Deadweight loss", las = 1)
  abline(h = axTicks(2), col = colors["grid"])
  if (nrow(series) > 1L) {
    polygon(c(series$r, rev(series$r)), c(series$lower, rev(series$upper)), col = colors["area"], border = NA)
  }
  abline(h = result$point, lty = 3, lwd = 1.5, col = colors["average"])
  lines(series$r, series$lower, type = "o", pch = 16, cex = .55, lwd = 2, col = colors["marginal"])
  lines(series$r, series$upper, type = "o", pch = 16, cex = .55, lwd = 2, col = colors["demand"])
  legend("topleft", c("Lower", "Upper", "Affine"), horiz = TRUE, bty = "n", lty = c(1, 1, 3),
         lwd = 2, col = colors[c("marginal", "demand", "average")], cex = .80, seg.len = 1.5)
}

relative_guide_labels <- function(guides) {
  key <- character()
  if (length(guides$references)) {
    ref_label <- if (length(guides$references) <= 3L)
      paste("Reference r =", paste(format(guides$references, trim = TRUE, digits = 3), collapse = ", "))
    else "Reference widths"
    key <- ref_label
  }
  if (length(guides$se)) {
    labels <- c(delta = "Cost SE / slope", beta = "Demand SE / |slope|")
    key <- c(key, sprintf("%s = %.3g", labels[names(guides$se)], guides$se))
  }
  key
}

relative_figure <- function(series, guides, colors, title) {
  # Keep the guide labels out of the data region when two vertical lines nearly coincide.
  key <- relative_guide_labels(guides)
  if (length(key)) {
    columns <- if (par("din")[1] < 6.2) 1L else length(key)
    rows <- ceiling(length(key) / columns)
    layout(matrix(1:2, ncol = 1L), heights = c(1, lcm(2.54 * (.12 + .18 * rows))))
  }
  par(mar = c(3.25, 4.4, if (title) 2.5 else .6, .85), mgp = c(2.1, .55, 0), cex.axis = .83)
  limits <- range(c(series$rel_min, series$rel_max, 1))
  if (diff(range(log10(limits))) < .02) limits <- limits * c(.95, 1.05)
  plot(NA, xlim = range(series$r), ylim = limits, log = "y", yaxt = "n",
       xlab = "Gradient band width (r)", ylab = "", las = 1)
  mtext("DWL / affine estimate", side = 2, line = 3.3, cex = .9, col = "#263D3E")
  # The original figure labels powers of ten and the multiples 2 and 5 above one.
  powers <- seq(floor(log10(limits[1])), ceiling(log10(limits[2])))
  ticks <- sort(unique(c(10^powers, 2, 5)))
  ticks <- ticks[ticks >= limits[1] & ticks <= limits[2]]
  if (length(ticks) < 2L || length(ticks) > 8L) ticks <- axTicks(2)
  tick_labels <- vapply(ticks, function(x) format(x, trim = TRUE, digits = 3, scientific = x < .001 || x >= 1e4), character(1))
  axis(2, at = ticks, labels = tick_labels, las = 1)
  abline(h = 1, col = "#82938A", lwd = 1.3)
  if (length(guides$references)) abline(v = guides$references, col = "#88938F", lty = 2)
  if (length(guides$se)) abline(v = guides$se, col = colors["average"], lty = 3, lwd = 1.4)
  lines(series$r, series$rel_max, col = colors["demand"], lwd = 2)
  lines(series$r, series$rel_min, col = colors["marginal"], lwd = 2, lty = 2)
  legend("bottomleft", c("Maximum", "Minimum", "Affine estimate"), lty = c(1, 2, 1),
         lwd = c(2, 2, 1.3), col = c(colors[c("demand", "marginal")], "#82938A"),
         bty = "n", text.col = "#263D3E", cex = .76, seg.len = 1.6)
  if (title) title(main = figure_titles[["relative"]], adj = 0, cex.main = 1.1, col.main = colors["demand"])
  if (length(key)) {
    par(mar = rep(0, 4))
    plot.new()
    has_refs <- length(guides$references) > 0L
    legend("center", key, ncol = columns, lty = c(if (has_refs) 2, rep(3, length(guides$se))),
           col = c(if (has_refs) "#88938F", rep(colors["average"], length(guides$se))),
           lwd = 1.4, bty = "n", text.col = "#263D3E", cex = .73, seg.len = 1.3, x.intersp = .5)
  }
}

draw_figure <- function(result, view, series = NULL, colors = figure_colors, title = FALSE,
                        relative = relative_defaults(result)) {
  stopifnot(view %in% names(figure_titles))
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  par(mar = c(3.5, 4.4, if (title) 2.8 else .5, 1), mgp = c(2.45, .65, 0),
                 bty = "l", tcl = -.25, col.axis = "#425453", col.lab = "#263D3E",
                 fg = "#879792", family = "sans")
  if (view == "relative") {
    if (is.null(series)) series <- relative_sweep(result[names(efc_market)], relative$max_r, result$n_grid)
    relative_figure(series, relative_guides(result, relative, max(series$r)), colors, title)
  } else if (view == "sensitivity") {
    sensitivity_figure(result, series, colors)
    if (title) title(main = sprintf("%s  (r = %s)", figure_titles[[view]], format(result$r)),
                     adj = 0, cex.main = 1.1, col.main = colors["demand"])
  } else {
    market_figure(result, view, colors, title)
  }
}

write_figure_pdf <- function(file, result, view, series = NULL, width = if (view == "scenarios") 10 else 7.5,
                             height = 4.7, colors = figure_colors, relative = relative_defaults(result)) {
  grDevices::pdf(file, width = width, height = height, useDingbats = FALSE, title = figure_titles[[view]])
  on.exit(grDevices::dev.off())
  draw_figure(result, view, series, colors, title = TRUE, relative = relative)
}
