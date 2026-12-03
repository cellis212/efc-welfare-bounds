# Run from the repository root with Rscript --vanilla tests/check.R.
setwd("app")
source("app.R")

values <- function(f) unname(c(f$min$DWL, f$point, f$max$DWL))
expect_error <- function(expr, message) {
  error <- tryCatch({ force(expr); NULL }, error = conditionMessage)
  stopifnot(is.character(error), grepl(message, error, fixed = TRUE))
}

f20 <- estimate_bounds(efc_market, .2)
f45 <- estimate_bounds(efc_market, .45)
stopifnot(identical(round(values(f20), 2), c(4.62, 9.50, 19.33)),
          identical(round(values(f45), 2), c(1.64, 9.50, 39.22)))
zero <- estimate_bounds(efc_market, 0)
full <- estimate_bounds(modifyList(efc_market, list(Qeq = 1)), .2)
stopifnot(all(values(zero) == f20$point), all(values(full) == 0))

# Integrate the actual polygon heights against quantity, including both sides
# of marginal-cost jumps and any positive wedge at full market capacity.
shaded_area <- function(pair) {
  pieces <- Filter(function(piece) piece$shaded[1L], market_geometry(pair))
  sum(vapply(pieces, function(piece) {
    wedge <- piece$P - piece$MC
    sum(-diff(piece$D) * (head(wedge, -1L) + tail(wedge, -1L)) / 2)
  }, numeric(1)))
}
capped <- estimate_bounds(modifyList(efc_market, list(N = .65)), .45)
for (f in list(f20, f45, estimate_bounds(efc_market, .9), zero, full, capped)) {
  pairs <- scenario_pairs(f)
  targets <- c(main = f$point, max = f$max$DWL, min = f$min$DWL)
  stopifnot(identical(vapply(pairs, function(pair) pair$DWL, numeric(1)), targets),
            all(abs(vapply(pairs, shaded_area, numeric(1)) - targets) <= 3e-7 * pmax(targets, 1e-8)))
}
series <- band_sensitivity(f20)
stopifnot(all(diff(series$lower) <= 0), all(diff(series$upper) >= 0),
          identical(tail(series$upper, 1L), f20$max$DWL), identical(series$r[1], 0))

limited <- list(N = 1, Peq = 100, Qeq = .5, beta = -.01, delta = .3)
limit <- admissible_band(limited)
stopifnot(limit < 1, all(is.finite(values(estimate_bounds(limited, limit)))))

# The published Figure 6 uses 100 intervals plus the affine anchor. Compare its
# midpoint and endpoint directly with the dollar-valued bounds at the same r.
settings <- relative_defaults(efc_market)
paper_curve <- relative_sweep(efc_market, settings$max_r)
f90 <- estimate_bounds(efc_market, .9)
stopifnot(nrow(paper_curve) == 101L, identical(paper_curve$r, seq(0, .9, length.out = 101L)),
          all(paper_curve[1L, -1L] == 1),
          isTRUE(all.equal(unname(unlist(paper_curve[51L, -1L])), values(f45)[c(1, 3)] / f45$point)),
          isTRUE(all.equal(unname(unlist(paper_curve[101L, -1L])), values(f90)[c(1, 3)] / f90$point)),
          all(diff(paper_curve$rel_min) <= 0), all(diff(paper_curve$rel_max) >= 0))
guides <- relative_guides(efc_market, settings, .9)
stopifnot(identical(guides$references, c(.2, .45)),
          isTRUE(all.equal(guides$se, c(delta = .06388 / .15524, beta = .00032 / .00070))),
          length(relative_guides(efc_market, settings, .1)$se) == 0L)
custom <- relative_defaults(limited)
stopifnot(length(custom$references) == 0L, all(is.na(custom$se)),
          tail(relative_sweep(limited, .9, intervals = 4L)$r, 1) == limit)
custom$se["delta"] <- .03
stopifnot(isTRUE(all.equal(relative_guides(limited, custom, limit)$se, c(delta = .1))))
expect_error(relative_sweep(full[names(efc_market)], .9), "affine deadweight loss is zero")
expect_error(relative_sweep(efc_market, 1), "greater than zero and below one")
expect_error(relative_guides(efc_market, modifyList(settings, list(references = NA_real_)), .9), "reference widths")
expect_error(relative_guides(efc_market, modifyList(settings, list(se = c(beta = -.01, delta = NA_real_))), .9), "standard error")
expect_error(estimate_bounds(limited, limit + 1e-5), "supported gradient band")
expect_error(estimate_bounds(efc_market, 1), "supported gradient band")
expect_error(estimate_bounds(efc_market, -.1), "supported gradient band")
expect_error(estimate_bounds(efc_market, NA_real_), "finite gradient band")
expect_error(estimate_bounds(modifyList(limited, list(beta = 0)), .1), "negative")
expect_error(estimate_bounds(modifyList(limited, list(delta = 0)), .1), "positive")
expect_error(estimate_bounds(modifyList(limited, list(Peq = Inf)), .1), "finite")
expect_error(estimate_bounds(modifyList(limited, list(Qeq = 1.1)), .1), "exceed")
expect_error(estimate_bounds(list(N = 1, Peq = 1, Qeq = .5, beta = -.25, delta = .25), 0), "equilibrium restriction")

testServer(server, {
  do.call(session$setInputs, c(efc_market, list(r = .2, view = "scenarios")))
  stopifnot(output$has_bounds == "valid", grepl("USD per eligible", output$summary$html),
            grepl("worst and best", output$caption, fixed = TRUE),
            any(startsWith(readLines(output$figure_code), 'view <- "scenarios"')),
            identical(readBin(output$figure_pdf, "raw", 5L), charToRaw("%PDF-")))
  session$setInputs(Qeq = 2)
  stopifnot(output$has_bounds == "invalid", grepl("cannot exceed", output$summary$html))
  session$setInputs(Qeq = .6, r = .45, view = "sensitivity")
  stopifnot(output$has_bounds == "valid", grepl("Price × quantity", output$summary$html),
            any(startsWith(readLines(output$figure_code), 'view <- "sensitivity"')))
  session$setInputs(view = "relative", range_max = .3, reference_r = "0.1, 0.25", se_beta = .00014, se_delta = NA_real_)
  stopifnot(output$figure_ready == "yes", grepl("up to r = 0.3", output$caption, fixed = TRUE),
            any(grepl("references = c(0.1, 0.25)", readLines(output$figure_code), fixed = TRUE)))
  session$setInputs(r = 1)
  stopifnot(output$has_bounds == "invalid", output$figure_ready == "yes",
            identical(readBin(output$figure_pdf, "raw", 5L), charToRaw("%PDF-")))
  session$setInputs(range_max = 1)
  stopifnot(output$figure_ready == "no", grepl("maximum plotted r", relative_state()$error))
  session$setInputs(Qeq = 1, range_max = .9)
  stopifnot(output$figure_ready == "no", grepl("affine deadweight loss is zero", relative_state()$error))
})

# The exported file must also work in an empty directory with only base R.
app_dir <- getwd()
for (view in names(figure_titles)) {
  working <- tempfile()
  dir.create(working)
  code <- figure_script(f45, view)
  setwd(working)
  writeLines(code, "figure.R", useBytes = TRUE)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "figure.R"), stdout = "stdout", stderr = "stderr")
  if (status != 0) stop(paste(readLines("stderr"), collapse = "\n"))
  pdf_file <- paste0("welfare-bounds-", view, ".pdf")
  stopifnot(identical(readBin(pdf_file, "raw", 5L), charToRaw("%PDF-")),
            any(grepl("39.216", readLines("stdout"), fixed = TRUE)))
  setwd(app_dir)
}
for (f in list(zero, full)) {
  for (view in names(figure_titles)) {
    if (view == "relative" && f$point == 0) next
    path <- tempfile()
    series <- switch(view, relative = paper_curve, sensitivity = band_sensitivity(f), NULL)
    write_figure_pdf(path, f, view, series)
    stopifnot(identical(readBin(path, "raw", 5L), charToRaw("%PDF-")))
  }
}
message("Checked reference bounds, shaded areas, Figure 6 ratios and guides, eligibility, Shiny outputs and standalone PDF reproduction.")
