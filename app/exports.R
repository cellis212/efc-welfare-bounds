# Keep the editable settings together at the top of a standalone base-R script.
figure_script <- function(result, view) {
  number <- function(x) {
    short <- sprintf("%.15g", x)
    if (as.numeric(short) == x) short else sprintf("%.17g", x)
  }
  market <- result[names(efc_market)]
  settings <- paste0(names(market), " = ", vapply(market, number, character(1)))
  colors <- paste0(names(figure_colors), ' = "', unname(figure_colors), '"')
  sources <- c("engine/robust_bounds.R", "model.R", "figures.R")
  c("# Welfare loss bounds | Jaspersen and Ellis",
    "# Edit these values and run the file with Rscript, or source it in R.",
    paste0("market <- list(", paste(settings, collapse = ", "), ")"),
    paste0("r <- ", number(result$r)), paste0("n_grid <- ", result$n_grid, "L"),
    paste0('view <- "', view, '"  # ', paste(shQuote(names(figure_titles)), collapse = ", ")),
    'pdf_file <- paste0("welfare-bounds-", view, ".pdf")',
    if (view == "scenarios") "width <- 10" else "width <- 7.5", "height <- 4.7",
    paste0("colors <- c(", paste(colors, collapse = ", "), ")"), "",
    unlist(lapply(sources, function(path) c(paste("# ----", basename(path), "----"), readLines(path, encoding = "UTF-8"), "")), use.names = FALSE),
    "# ---- Calculate and print ----", "result <- estimate_bounds(market, r, n_grid)",
    "print(c(lower = result$min$DWL, affine = result$point, upper = result$max$DWL))",
    'series <- if (view == "sensitivity") band_sensitivity(result) else NULL',
    "write_figure_pdf(pdf_file, result, view, series, width, height, colors)",
    'message("Wrote ", normalizePath(pdf_file))', "")
}
