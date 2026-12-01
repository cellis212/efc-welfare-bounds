# robust_bounds.R
#
# Bounds on the deadweight loss over the gradient band of width r: Algorithm 1 of Section 3.4.
# The code is a transcript of the algorithm. It uses the symbols of the text, and the comments give the step labels.
# The integral in F (eq. dwl_repr) is evaluated with the antiderivatives of Appendix A; tau is searched on a grid.
# Base R only.
#
# Functions
#   dwl_point(N, Peq, Qeq, beta, delta)              deadweight loss of the point estimate (linear curves, r = 0)
#   dwl_bounds(N, Peq, Qeq, beta, delta, r)          Algorithm 1 for one value of r: both bounds and both extremal pairs
#   demand_curve(P, pair)                            the demand curve of an extremal pair on a vector of prices
#   plot_pairs(res)                                  the two extremal pairs in the price-quantity plane
#   dwl_range(N, Peq, Qeq, beta, delta)              both bounds for a range of r, relative to the point estimate
#
# Example: Einav, Finkelstein and Cullen (2010), Table III
#   source("robust_bounds.R")
#   res <- dwl_bounds(N = 1, Peq = 463.5, Qeq = 0.617, beta = -0.00070, delta = 0.15524, r = 0.2)
#   plot_pairs(res)
#   tab <- dwl_range(N = 1, Peq = 463.5, Qeq = 0.617, beta = -0.00070, delta = 0.15524, markers = 0.4)
#
# Limitation: because tau lies on a grid, the reported maximum is weakly below and the reported minimum weakly
# above the exact bound. The reported range is slightly too narrow; the error vanishes as n_grid grows.


# ---------------------------------------------------------------------------------------------------------------
# Point estimate: D(P) = Qeq + |beta|(Peq - P), AC(P) = Peq - delta(Peq - P)
# ---------------------------------------------------------------------------------------------------------------
dwl_point <- function(N, Peq, Qeq, beta, delta) {
  P_N <- max(0, Peq - (N - Qeq) / abs(beta))                              # price at which demand reaches N
  P_0 <- max(P_N, Peq - delta * Qeq / ((1 - 2 * delta) * abs(beta)))      # root of the wedge, or P_N
  D_0 <- Qeq + abs(beta) * (Peq - P_0)
  Qeq * (Peq - P_0) + abs(beta) * (Peq - P_0)^2 / 2 - (1 - delta) * (Peq - P_0) * D_0
}


# ---------------------------------------------------------------------------------------------------------------
# Algorithm 1 for one value of r
# ---------------------------------------------------------------------------------------------------------------
dwl_bounds <- function(N, Peq, Qeq, beta, delta, r, n_grid = 10001, print = TRUE) {

  stopifnot(beta < 0, delta > 0, Peq > 0, Qeq > 0, Qeq <= N, n_grid >= 2)
  s_s <- (1 + r) * abs(beta)
  s_f <- (1 - r) * abs(beta)

  # Step 1
  if (!(delta * Qeq < abs(beta) * Peq * (1 - 2 * delta)))
    stop("Step 1: delta*Qeq < |beta|*Peq*(1 - 2*delta) fails; the technique cannot be applied to these estimates.")

  # Step 2
  r_bar <- 1 / (2 * delta) - 1 - Qeq / (2 * abs(beta) * Peq)
  if (!(r > 0 && r <= r_bar && r < 1))
    stop(sprintf("Step 2: r = %g cannot be used; r must satisfy 0 < r <= %.4f and r < 1.", r, r_bar))

  # ------------------------------------------------------------------------------------------------------------
  # Step 3: D^max
  # ------------------------------------------------------------------------------------------------------------
  a  <- (1 + r) * delta
  AC <- function(P) Peq + a * (P - Peq)                                   # AC^max

  # 3(a)
  v_s <- Peq - a * Qeq / ((1 - 2 * a) * s_s)

  # 3(b)
  tau   <- seq(0, Peq, length.out = n_grid)
  D_tau <- t_0 <- D_t0 <- D_0 <- P_N <- rho <- P_0 <- DWL <- rep(NA_real_, n_grid)

  for (i in 1:n_grid) {

    # 3(c)
    if (tau[i] >= v_s) {
      D_tau[i] <- Qeq + s_s * (Peq - tau[i])
    } else {
      D_tau[i] <- (1 - a) / (1 - 2 * a) * Qeq * ((Peq - tau[i]) / (Peq - v_s))^(a / (1 - a))
    }

    # 3(d)
    if (a * D_tau[i] < s_f * (1 - a) * (Peq - tau[i]) || D_tau[i] > N) next

    # 3(e)
    t_0[i] <- tau[i] / 2 + D_tau[i] / (2 * s_f) - (1 - a) * Peq / (2 * a)
    if (t_0[i] < 0)      t_0[i] <- 0
    if (t_0[i] > tau[i]) t_0[i] <- tau[i]

    # 3(f)
    D_t0[i] <- D_tau[i] + s_f * (tau[i] - t_0[i])
    K       <- AC(t_0[i]) * D_t0[i]
    D_0[i]  <- K / ((1 - a) * Peq)
    if (N <= D_t0[i]) {
      P_N[i] <- tau[i] - (N - D_tau[i]) / s_f
    } else if (N < D_0[i]) {
      P_N[i] <- Peq - (Peq - K / N) / a
    } else {
      P_N[i] <- 0
    }
    rho[i] <- ((1 - a) * Peq - a * tau[i] - a / s_f * D_tau[i]) / (1 - 2 * a)
    if (rho[i] <= t_0[i] && D_0[i] <= N) {
      P_0[i] <- 0
    } else if (rho[i] <= t_0[i] && D_0[i] > N) {
      P_0[i] <- P_N[i]
    } else {
      P_0[i] <- max(P_N[i], min(rho[i], tau[i]))
    }

    # 3(g): F(P_0) = integral of D_i over [P_0, Peq] - (AC(P_0) - P_0) * D_i(P_0), with D_i from eq. (Di).
    # P_0 <= tau_i, so the integral is taken stretch by stretch (antiderivatives: Appendix A).
    lo <- max(P_0[i], t_0[i])                                             # lower end of the stretch with slope (1-r)beta
    up <- max(tau[i], v_s)                                                # lower end of the stretch with slope (1+r)beta
    I_mc <- if (P_0[i] < t_0[i]) K / a * log(AC(t_0[i]) / AC(P_0[i])) else 0                        # MC = 0 on [P_0, t_0]
    I_f  <- D_tau[i] * (tau[i] - lo) + s_f * (tau[i] - lo)^2 / 2                                      # [lo, tau]
    I_w  <- if (tau[i] < v_s) (1 - a)^2 / (1 - 2 * a) * Qeq * (Peq - v_s)^(-a / (1 - a)) *
                              ((Peq - tau[i])^(1 / (1 - a)) - (Peq - v_s)^(1 / (1 - a))) else 0     # w = 0 on [tau, v_s]
    I_s  <- Qeq * (Peq - up) + s_s * (Peq - up)^2 / 2                                                 # [up, Peq]
    D_P0 <- if (P_0[i] < t_0[i]) K / AC(P_0[i]) else D_tau[i] + s_f * (tau[i] - P_0[i])
    DWL[i] <- I_mc + I_f + I_w + I_s - (AC(P_0[i]) - P_0[i]) * D_P0
  }

  # 3(h)
  i_star <- which.max(DWL)
  pair_max <- list(kind = "max", DWL = DWL[i_star], tau = tau[i_star], v_s = v_s, t_0 = t_0[i_star],
                   P_N = P_N[i_star], P_0 = P_0[i_star], D_tau = D_tau[i_star], D_t0 = D_t0[i_star],
                   a = a, s_s = s_s, s_f = s_f, Peq = Peq, Qeq = Qeq,
                   grid = data.frame(tau, D_tau, t_0, D_t0, P_N, P_0, DWL))
  pair_max$stretches <- c("MC = 0", "slope (1-r)beta", "w = 0", "slope (1+r)beta")[
    c(pair_max$P_0 < pair_max$t_0, max(pair_max$P_0, pair_max$t_0) < pair_max$tau,
      pair_max$tau < v_s, max(pair_max$tau, v_s) < Peq)]

  # ------------------------------------------------------------------------------------------------------------
  # Step 4: D^min
  # ------------------------------------------------------------------------------------------------------------
  a  <- (1 - r) * delta
  AC <- function(P) Peq + a * (P - Peq)                                   # AC^min

  # 4(a)
  v_f <- Peq - a * Qeq / ((1 - 2 * a) * s_f)

  # 4(b)
  tau   <- seq(0, Peq, length.out = n_grid)
  D_tau <- P_N <- rho <- P_0 <- DWL <- rep(NA_real_, n_grid)

  for (i in 1:n_grid) {

    # 4(c)
    D_tau[i] <- Qeq + s_f * (Peq - tau[i])

    # 4(d)
    if (tau[i] < v_f || D_tau[i] > N) next

    # 4(e)
    rho[i] <- ((1 - a) * Peq - a * tau[i] - a / s_s * D_tau[i]) / (1 - 2 * a)
    if (N < D_tau[i] + s_s * tau[i]) {
      P_N[i] <- tau[i] - (N - D_tau[i]) / s_s
    } else {
      P_N[i] <- 0
    }
    P_0[i] <- max(P_N[i], min(rho[i], tau[i]))

    # 4(f): F(P_0) as in 3(g); P_0 <= tau_i
    I_s  <- D_tau[i] * (tau[i] - P_0[i]) + s_s * (tau[i] - P_0[i])^2 / 2                              # [P_0, tau]
    I_f  <- Qeq * (Peq - tau[i]) + s_f * (Peq - tau[i])^2 / 2                                         # [tau, Peq]
    D_P0 <- D_tau[i] + s_s * (tau[i] - P_0[i])
    DWL[i] <- I_s + I_f - (AC(P_0[i]) - P_0[i]) * D_P0
  }

  # 4(g)
  i_star <- which.min(DWL)
  pair_min <- list(kind = "min", DWL = DWL[i_star], tau = tau[i_star], v_f = v_f,
                   P_N = P_N[i_star], P_0 = P_0[i_star], D_tau = D_tau[i_star],
                   a = a, s_s = s_s, s_f = s_f, Peq = Peq, Qeq = Qeq,
                   grid = data.frame(tau, D_tau, P_N, P_0, DWL))
  pair_min$stretches <- c("slope (1+r)beta", "slope (1-r)beta")[c(pair_min$P_0 < pair_min$tau, pair_min$tau < Peq)]

  res <- list(N = N, Peq = Peq, Qeq = Qeq, beta = beta, delta = delta, r = r, r_bar = r_bar,
              point = dwl_point(N, Peq, Qeq, beta, delta), max = pair_max, min = pair_min)

  if (print) {
    cat(sprintf("r = %g (admissible: r <= %.4f and r < 1); grid of %d values for tau\n", r, r_bar, n_grid))
    cat(sprintf("point estimate  DWL = %.5g\n", res$point))
    cat(sprintf("maximum         DWL = %.5g   tau = %.5g, v_s = %.5g, t_0 = %.5g, P_N = %.5g, P_0 = %.5g\n",
                pair_max$DWL, pair_max$tau, v_s, pair_max$t_0, pair_max$P_N, pair_max$P_0))
    cat(sprintf("                stretches on [P_0, Peq]: %s\n", paste(pair_max$stretches, collapse = "; ")))
    cat(sprintf("minimum         DWL = %.5g   tau = %.5g, v_f = %.5g, P_N = %.5g, P_0 = %.5g\n",
                pair_min$DWL, pair_min$tau, v_f, pair_min$P_N, pair_min$P_0))
    cat(sprintf("                stretches on [P_0, Peq]: %s\n", paste(pair_min$stretches, collapse = "; ")))
  }
  invisible(res)
}


# ---------------------------------------------------------------------------------------------------------------
# Demand curve of an extremal pair (res$max or res$min) on a vector of prices P in [0, Peq].
# Returns quantity D, absolute slope s and the number of the stretch, counted from low to high prices.
# ---------------------------------------------------------------------------------------------------------------
demand_curve <- function(P, pair) {
  a <- pair$a; s_s <- pair$s_s; s_f <- pair$s_f; Peq <- pair$Peq; Qeq <- pair$Qeq; tau <- pair$tau
  AC <- Peq + a * (P - Peq)
  D <- s <- stretch <- rep(NA_real_, length(P))

  if (pair$kind == "max") {                                               # eq. (Di)
    v_s <- pair$v_s; t_0 <- pair$t_0
    k <- P < t_0                                                          # MC = 0
    D[k] <- (Peq + a * (t_0 - Peq)) * pair$D_t0 / AC[k];  s[k] <- a * D[k] / AC[k];  stretch[k] <- 1
    k <- P >= t_0 & P < tau                                               # slope (1-r)beta
    D[k] <- pair$D_tau + s_f * (tau - P[k]);  s[k] <- s_f;  stretch[k] <- 2
    k <- P >= tau & P < v_s                                               # w = 0
    D[k] <- (1 - a) / (1 - 2 * a) * Qeq * ((Peq - P[k]) / (Peq - v_s))^(a / (1 - a))
    s[k] <- a * D[k] / ((1 - a) * (Peq - P[k]));  stretch[k] <- 3
    k <- P >= max(tau, v_s)                                               # slope (1+r)beta
    D[k] <- Qeq + s_s * (Peq - P[k]);  s[k] <- s_s;  stretch[k] <- 4
  } else {                                                                # step 4(f)
    k <- P < tau                                                          # slope (1+r)beta
    D[k] <- pair$D_tau + s_s * (tau - P[k]);  s[k] <- s_s;  stretch[k] <- 1
    k <- P >= tau                                                         # slope (1-r)beta
    D[k] <- Qeq + s_f * (Peq - P[k]);  s[k] <- s_f;  stretch[k] <- 2
  }
  data.frame(P = P, D = D, s = s, stretch = stretch)
}


# ---------------------------------------------------------------------------------------------------------------
# The two extremal pairs in the price-quantity plane, for prices in [P_N, Peq].
# Shaded: the deadweight loss, the area between demand and marginal cost from Qeq to D(P_0).
# Both panels share the quantity axis, which ends just beyond the larger of the two efficient quantities D(P_0).
# AC is linear in price; AC and MC look kinked here because demand is kinked.
# ---------------------------------------------------------------------------------------------------------------
plot_pairs <- function(res, n_price = 2000) {
  Peq <- res$Peq; Qeq <- res$Qeq
  col_D <- "black"; col_AC <- "black"; col_MC <- "black"
  op <- par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 0.8), oma = c(2, 0, 0, 0)); on.exit(par(op))
  
  Q_0  <- max(demand_curve(res$max$P_0, res$max)$D, demand_curve(res$min$P_0, res$min)$D)
  xlim <- c(Qeq, Qeq + 1.1 * (Q_0 - Qeq))
  
  for (pair in list(res$max, res$min)) {
    cv <- demand_curve(seq(pair$P_N, Peq, length.out = n_price), pair)
    AC <- Peq + pair$a * (cv$P - Peq)
    MC <- AC - pair$a * cv$D / cv$s
    
    plot(NA, xlim = xlim, ylim = c(0, Peq), xlab = "Quantity", ylab = "Price", las = 1,
         main = sprintf("%s: DWL = %.4g (r = %g)", if (pair$kind == "max") "Maximum" else "Minimum", pair$DWL, res$r))
    
    k <- cv$P >= pair$P_0                                                 # deadweight loss
    polygon(c(cv$D[k], rev(cv$D[k])), c(cv$P[k], rev(MC[k])), col = "grey88", border = NA)
    
    for (j in unique(cv$stretch)) {                                       # MC jumps where the demand slope jumps
      k <- cv$stretch == j
      lines(cv$D[k], MC[k], col = col_MC, lwd = 2, lty = 4)
    }
    lines(cv$D, AC, col = col_AC, lwd = 2, lty = 2)
    lines(cv$D, cv$P, col = col_D, lwd = 2)
    points(Qeq, Peq, pch = 16)
    points(demand_curve(pair$P_0, pair)$D, pair$P_0, pch = 1)
  }
  
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)      # one legend below both panels
  plot(NA, xlim = 0:1, ylim = 0:1, axes = FALSE, xlab = "", ylab = "")
  legend("bottom", horiz = TRUE, bty = "n", cex = 0.9, text.width = 0.1, lwd = 2, lty = c(1, 2, 4), col = c(col_D, col_AC, col_MC),
         legend = c("Demand", "AC", "MC"))
}


# ---------------------------------------------------------------------------------------------------------------
# Both bounds for a range of r, from 0 (point estimate) up to min{r_bar, 1 - eps} or up to r_max if that is lower.
# Graph: bounds relative to the deadweight loss of the point estimate, logarithmic vertical axis.
# markers: optional values of r at which a vertical line is drawn. Returns the table of values (invisibly).
# ---------------------------------------------------------------------------------------------------------------
dwl_range <- function(N, Peq, Qeq, beta, delta, r_max = NULL, n_r = 100, eps = 0.01, n_grid = 10001,
                      markers = NULL, plot = TRUE) {

  if (!(delta * Qeq < abs(beta) * Peq * (1 - 2 * delta)))                 # Step 1
    stop("Step 1: delta*Qeq < |beta|*Peq*(1 - 2*delta) fails; the technique cannot be applied to these estimates.")
  r_bar <- 1 / (2 * delta) - 1 - Qeq / (2 * abs(beta) * Peq)              # Step 2
  r_top <- min(r_bar, 1 - eps, r_max)

  out <- data.frame(r = seq(0, r_top, length.out = n_r + 1), DWL_min = NA_real_, DWL_max = NA_real_)
  out$DWL_min[1] <- out$DWL_max[1] <- dwl_point(N, Peq, Qeq, beta, delta)
  for (j in 2:nrow(out)) {
    res <- dwl_bounds(N, Peq, Qeq, beta, delta, out$r[j], n_grid = n_grid, print = FALSE)
    out$DWL_min[j] <- res$min$DWL
    out$DWL_max[j] <- res$max$DWL
  }
  out$rel_min <- out$DWL_min / out$DWL_min[1]
  out$rel_max <- out$DWL_max / out$DWL_max[1]

  if (plot) {
    if (any(out$rel_min <= 0)) warning("The minimum is zero for some r; these values are not shown on the logarithmic axis.")
    y <- c(out$rel_min[out$rel_min > 0], out$rel_max)
    op <- par(mar = c(4.2, 5.5, 1, 1)); on.exit(par(op))
    plot(out$r, out$rel_max, type = "l", lwd = 2, col = "black", log = "y", ylim = range(y), yaxt = "n", xlab = "r", ylab = "")
    ticks <- c(1, 2, 5) * 10^rep(-8:3, each = 3)
    axis(2, at = ticks, labels = format(ticks, scientific = FALSE, drop0trailing = TRUE, trim = TRUE), las = 1, cex.axis = 0.8)
    title(ylab = "Relative deadweight loss", line = 4.3)
    lines(out$r[out$rel_min > 0], out$rel_min[out$rel_min > 0], lwd = 2, col = "black", lty = 2)
    abline(h = 1, col = "grey60")
    for (m in markers) {
      if (m < 0 || m > r_top) {
        warning(sprintf("Marker r = %g lies outside the range [0, %.4f] and is not drawn.", m, r_top))
      } else {
        abline(v = m, lty = 3)
      }
    }
    legend("bottomleft", bty = "n", lwd = 2, lty = c(1, 2), col = c("black", "black"), legend = c("Maximum", "Minimum"))
  }
  invisible(out)
}
