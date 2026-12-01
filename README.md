# Welfare loss bounds

An R Shiny calculator for *Functional Form Robustness in Akerlovian Selection Markets* by Johannes G. Jaspersen and Cameron M. Ellis. It computes the range of deadweight loss compatible with demand and average-cost slopes around an observed break-even equilibrium. [Open the calculator](https://cellis212.github.io/efc-welfare-bounds/)

## Try the insurance example

The calculator opens with the rounded Alcoa family-coverage estimates from Table III of Einav, Finkelstein, and Cullen (2010). At a gradient band width of `0.20`, the affine estimate is **$9.50** per eligible employee-year and the bounds are **$4.62 to $19.33**. Changing the width to `0.45` widens the interval to **$1.64 to $39.22**. The original article reports $9.55 using its underlying estimates. [Published article](https://doi.org/10.1162/qjec.2010.125.3.877)

## Use your estimates

| Input | Definition |
| --- | --- |
| `N` | Market size. Use 1 for quantities measured as shares. |
| `Peq` | Positive price at the observed equilibrium where average cost equals price. |
| `Qeq` | Positive equilibrium quantity, in the same units as `N`, up to and including `N`. |
| `beta` | Negative demand slope, measured as the change in quantity per unit increase in price. |
| `delta` | Positive average-cost slope, measured as the change in average cost per unit increase in price. |
| `r` | Relative slope deviation. At `r = 0.20`, admissible slope magnitudes lie between 80% and 120% of their estimated magnitudes. |

Both slopes must be evaluated at the same equilibrium. Algorithm 1 requires `delta * Qeq < abs(beta) * Peq * (1 - 2 * delta)`. For eligible estimates, the app accepts positive `r < 1` up to and including `1 / (2 * delta) - 1 - Qeq / (2 * abs(beta) * Peq)`. Enter `r = 0` to see the affine benchmark. The bounds measure functional-form sensitivity, conditional on the inputs. Welfare is in price times quantity units.

## Print or edit a figure

The default figure compares the **main case** (affine estimate), **worst case** (upper bound), and **best case** (lower bound) on the same price and quantity axes. Each panel shades the deadweight loss between demand and marginal cost from the observed quantity to the efficient quantity. In the insurance example the affine case gives the usual DWL triangle. The bound cases follow their own curves, including any kinks. You can also select any single scenario or show how the bounds change across band widths.

**Print figure** opens your browser’s print dialog for the selected chart. **Download PDF** saves a vector PDF. **Download R code** saves a self-contained script with the current inputs, solver, and plot. Edit the settings at the top to change the estimates, colors, figure type, grid size, or PDF dimensions. Run it with base R, for example `Rscript welfare-bounds-scenarios.R`.

The default solver evaluates 10,001 candidate switching prices. A finite grid can leave the reported minimum slightly above and maximum slightly below the exact extrema. Increase `n_grid` in the downloaded script to check numerical precision. In the sensitivity figure, the dots are calculated bounds at the displayed widths. The lines interpolate between them.

## Run locally

From the repository root, run the following in R.

```r
install.packages("shiny")
shiny::runApp("app")
```

The public version runs R in the browser through Shinylive. The initial visit downloads the R runtime. Subsequent input changes are calculated on the device. [Shinylive documentation](https://posit-dev.github.io/r-shinylive/)
