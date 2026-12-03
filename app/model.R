# Rounded estimates from Einav, Finkelstein, and Cullen (2010), Table III.
efc_market <- list(N = 1, Peq = 463.5, Qeq = 0.617, beta = -0.00070, delta = 0.15524)

is_efc_market <- function(market) {
  all(vapply(names(efc_market), function(id) isTRUE(market[[id]] == efc_market[[id]]), logical(1)))
}

admissible_band <- function(market) {
  complete <- vapply(market, function(x) is.numeric(x) && length(x) == 1L && is.finite(x), logical(1))
  if (!all(complete)) stop("Enter a finite number for every market input.")
  with(market, {
    if (N <= 0 || Peq <= 0 || Qeq <= 0) stop("Market size, equilibrium price, and equilibrium quantity must all be positive.")
    if (Qeq > N) stop("Equilibrium quantity cannot exceed market size. Use the same units for both.")
    if (beta >= 0) stop("The demand slope must be negative. Enter the change in quantity per unit increase in price.")
    if (delta <= 0) stop("The average-cost slope must be positive. Enter the change in average cost per unit increase in price.")
    if (!(delta * Qeq < abs(beta) * Peq * (1 - 2 * delta))) {
      stop("These estimates fail the equilibrium restriction. The method requires delta × Qeq < |beta| × Peq × (1 − 2 × delta).")
    }
    1 / (2 * delta) - 1 - Qeq / (2 * abs(beta) * Peq)
  })
}

band_description <- function(limit) {
  if (limit >= 1) return("Any r from 0 up to, but excluding, 1.")
  paste0("0 through ", format(limit, digits = 12, trim = TRUE), " (inclusive, endpoint rounded).")
}

affine_fit <- function(market) {
  with(market, {
    slope <- abs(beta)
    P_N <- max(0, Peq - (N - Qeq) / slope)
    P_0 <- max(P_N, Peq - delta * Qeq / ((1 - 2 * delta) * slope))
    point <- dwl_point(N, Peq, Qeq, beta, delta)
    # Equal slopes on either side of tau give the same straight demand curve.
    pair <- list(kind = "min", DWL = point, a = delta, Peq = Peq, Qeq = Qeq,
                 P_N = P_N, P_0 = P_0, tau = Peq, D_tau = Qeq, s_s = slope, s_f = slope)
    c(market, list(r = 0, point = point, min = pair, max = pair))
  })
}

estimate_bounds <- function(market, r, n_grid = 10001L) {
  limit <- admissible_band(market)
  if (!is.numeric(r) || length(r) != 1L || !is.finite(r)) stop("Enter a finite gradient band width.")
  if (r < 0 || r >= 1 || r > limit) {
    stop("Choose a supported gradient band. ", band_description(limit))
  }
  result <- if (r == 0) affine_fit(market) else
    do.call(dwl_bounds, c(market, list(r = r, n_grid = n_grid, print = FALSE)))
  values <- c(result$min$DWL, result$point, result$max$DWL)
  if (length(values) != 3L || any(!is.finite(values)) || any(values < 0) || is.unsorted(values)) {
    stop("The numerical grid could not resolve ordered, nonnegative bounds for these estimates. Check their units and try a different band width.")
  }
  result$r_bar <- limit
  result$n_grid <- n_grid
  result
}

band_sensitivity <- function(result, intervals = 10L) {
  endpoint <- function(r, fit) c(r = r, lower = fit$min$DWL, upper = fit$max$DWL)
  if (result$r == 0) return(as.data.frame(as.list(endpoint(0, result))))
  market <- result[names(efc_market)]
  radii <- seq(0, result$r, length.out = intervals + 1L)
  estimates <- lapply(head(radii, -1L), function(r) endpoint(r, estimate_bounds(market, r, result$n_grid)))
  as.data.frame(do.call(rbind, c(estimates, list(endpoint(result$r, result)))))
}

# Figure 6 uses Table III's standard errors and the widths from Figures 4 and 5.
relative_defaults <- function(market) {
  example <- is_efc_market(market)
  list(max_r = .9, references = if (example) c(.2, .45) else numeric(),
       se = if (example) c(beta = .00032, delta = .06388) else c(beta = NA_real_, delta = NA_real_))
}

relative_endpoint <- function(market, max_r) {
  if (length(max_r) != 1L || !is.finite(max_r) || max_r <= 0 || max_r >= 1)
    stop("Choose a maximum plotted r greater than zero and below one.")
  min(max_r, admissible_band(market))
}

relative_sweep <- function(market, max_r, n_grid = 10001L, intervals = 100L) {
  top <- relative_endpoint(market, max_r)
  if (do.call(dwl_point, market) <= 0)
    stop("Relative bounds are undefined because the affine deadweight loss is zero. Choose an absolute-loss figure for this market.")
  # Use the same range solver, switching-price grid and zero-width anchor as the paper.
  tab <- tryCatch(do.call(dwl_range, c(market, list(r_max = top, eps = 0, n_r = intervals,
                                                    n_grid = n_grid, plot = FALSE))),
                  error = function(e) stop("The solver could not resolve the full range. Reduce the maximum plotted r.", call. = FALSE))
  values <- c(tab$rel_min, tab$rel_max)
  if (any(!is.finite(values)) || any(values <= 0) || any(tab$rel_min > tab$rel_max))
    stop("The log scale requires positive, finite bounds at every width. Reduce the maximum plotted r.")
  tolerance <- sqrt(.Machine$double.eps)
  if (any(tab$rel_min > 1 + tolerance) || any(tab$rel_max < 1 - tolerance))
    stop("The numerical grid could not resolve bounds around the affine estimate throughout this range.")
  tab[c("r", "rel_min", "rel_max")]
}

relative_guides <- function(market, settings, top) {
  refs <- settings$references
  if (any(!is.finite(refs)) || any(refs < 0 | refs >= 1))
    stop("Enter reference widths from zero up to, but excluding, one, separated by commas.")
  se <- settings$se
  if (any(!is.na(se) & (!is.finite(se) | se < 0)))
    stop("A standard error must be nonnegative and finite. Leave it blank to omit its line.")
  ratios <- se[c("delta", "beta")] / abs(c(delta = market$delta, beta = market$beta))
  list(references = sort(unique(refs[refs <= top])),
       se = ratios[is.finite(ratios) & ratios <= top])
}
