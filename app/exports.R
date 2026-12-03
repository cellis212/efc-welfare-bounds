# Keep the editable settings together at the top of a standalone base-R script.
figure_script <- function(result, view, relative = relative_defaults(result)) {
  number <- function(x) {
    if (is.na(x)) return("NA_real_")
    short <- sprintf("%.15g", x)
    if (as.numeric(short) == x) short else sprintf("%.17g", x)
  }
  market <- result[names(efc_market)]
  settings <- paste0(names(market), " = ", vapply(market, number, character(1)))
  colors <- paste0(names(figure_colors), ' = "', unname(figure_colors), '"')
  refs <- if (length(relative$references)) paste0("c(", paste(vapply(relative$references, number, character(1)), collapse = ", "), ")") else "numeric(0)"
  sources <- c("engine/robust_bounds.R", "model.R", "figures.R")
  c("# Welfare loss bounds | Jaspersen and Ellis",
    "# Edit these values and run the file with Rscript, or source it in R.",
    paste0("market <- list(", paste(settings, collapse = ", "), ")"),
    paste0("r <- ", number(result$r)), paste0("n_grid <- ", result$n_grid, "L"),
    paste0('view <- "', view, '"  # ', paste(shQuote(names(figure_titles)), collapse = ", ")),
    "# Figure 6 settings. Use numeric(0) for no reference widths and NA_real_ for an omitted standard error.",
    paste0("relative <- list(max_r = ", number(relative$max_r), ", references = ", refs, ","),
    paste0("                 se = c(beta = ", number(relative$se[["beta"]]), ", delta = ", number(relative$se[["delta"]]), "))"),
    'pdf_file <- paste0("welfare-bounds-", view, ".pdf")',
    if (view == "scenarios") "width <- 10" else "width <- 7.5", "height <- 4.7",
    paste0("colors <- c(", paste(colors, collapse = ", "), ")"), "",
    unlist(lapply(sources, function(path) c(paste("# ----", basename(path), "----"), readLines(path, encoding = "UTF-8"), "")), use.names = FALSE),
    "# ---- Calculate and print ----", "result <- estimate_bounds(market, r, n_grid)",
    "print(c(lower = result$min$DWL, affine = result$point, upper = result$max$DWL))",
    'series <- switch(view, relative = relative_sweep(market, relative$max_r, n_grid),',
    '                 sensitivity = band_sensitivity(result), NULL)',
    "write_figure_pdf(pdf_file, result, view, series, width, height, colors, relative)",
    'message("Wrote ", normalizePath(pdf_file))', "")
}
