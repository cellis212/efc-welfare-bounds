figure_titles <- c(min = "Lower-bound market curves", max = "Upper-bound market curves",
                   sensitivity = "Bounds across band widths")
figure_colors <- c(demand = "#163D45", average = "#A3542D", marginal = "#167468",
                   area = "#CFE7DE", grid = "#E4E9E6")

market_figure <- function(result, view, colors) {
  pair <- result[[view]]
  P <- result$Peq
  Q <- result$Qeq
  if (Q == result$N) {
    plot(Q, P, pch = 19, col = colors["demand"], xlab = "Quantity", ylab = "Price",
         xlim = c(0, Q), ylim = c(0, 1.15 * P), las = 1)
    legend("topleft", "Full coverage at equilibrium", pch = 19, bty = "n", col = colors["demand"])
    return(invisible(NULL))
  }
  efficient_quantity <- function(p) demand_curve(p$P_0, p)$D
  extent <- max(efficient_quantity(result$min), efficient_quantity(result$max)) - Q
  xlim <- c(Q, min(result$N, Q + 1.12 * extent))
  plot(NA, xlim = xlim, ylim = c(0, 1.18 * P), xlab = "Quantity", ylab = "Price", las = 1)
  abline(h = axTicks(2), col = colors["grid"])

  # Sample both sides of each kink so a jump in marginal cost stays a jump.
  knots <- c(pair$P_0, pair$tau, pair$t_0, pair$v_s)
  prices <- c(seq(pair$P_N, P, length.out = 1001), knots, knots - P * 1e-12, knots + P * 1e-12)
  curve <- demand_curve(sort(unique(prices[prices >= pair$P_N & prices <= P])), pair)
  curve$AC <- P + pair$a * (curve$P - P)
  curve$MC <- curve$AC - pair$a * curve$D / curve$s
  pieces <- split(curve, curve$stretch)
  for (piece in pieces) {
    area <- piece[piece$P >= pair$P_0, ]
    if (nrow(area) > 1L) {
      polygon(c(area$D, rev(area$D)), c(area$P, rev(area$MC)), col = colors["area"], border = NA)
    }
  }
  for (piece in pieces) lines(piece$D, piece$MC, lty = 3, lwd = 2.2, col = colors["marginal"])
  lines(curve$D, curve$AC, lty = 2, lwd = 2, col = colors["average"])
  lines(curve$D, curve$P, lwd = 2.4, col = colors["demand"])
  points(Q, P, pch = 19, col = colors["demand"])
  points(efficient_quantity(pair), pair$P_0, pch = 21, bg = "white", col = colors["demand"])
  legend("top", c("Demand", "Average cost", "Marginal cost"), horiz = TRUE, bty = "n",
         lty = c(1, 2, 3), lwd = 2, col = colors[c("demand", "average", "marginal")], cex = .80,
         seg.len = 1.5, x.intersp = .6)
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

draw_figure <- function(result, view, series = NULL, colors = figure_colors, title = FALSE) {
  stopifnot(view %in% names(figure_titles))
  old_par <- par(mar = c(3.5, 4.4, if (title) 2.8 else .5, 1), mgp = c(2.45, .65, 0),
                 bty = "l", tcl = -.25, col.axis = "#425453", col.lab = "#263D3E",
                 fg = "#879792", family = "sans")
  on.exit(par(old_par))
  if (view == "sensitivity") {
    sensitivity_figure(result, series, colors)
  } else {
    market_figure(result, view, colors)
  }
  if (title) title(main = sprintf("%s  (r = %s)", figure_titles[[view]], format(result$r)),
                   adj = 0, cex.main = 1.1, col.main = colors["demand"])
}

write_figure_pdf <- function(file, result, view, series = NULL, width = 7.5, height = 4.7, colors = figure_colors) {
  grDevices::pdf(file, width = width, height = height, useDingbats = FALSE, title = figure_titles[[view]])
  on.exit(grDevices::dev.off())
  draw_figure(result, view, series, colors, title = TRUE)
}
