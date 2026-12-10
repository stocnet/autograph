# Plotting goodness-of-fit results

These plot methods plot goodness of fit objects created using
[`RSiena::sienaGOF()`](https://rdrr.io/pkg/RSiena/man/test_gof.html),
`MoNAn::monanGOF()`, or the 'ergm' package's gof() function. Internally,
the GOF object is translated into a common class (`ag_gof`), which has
its own plot method to ensure a consistent look and feel. It is not
expected that users will create `ag_gof` class objects themselves.

The plot shows a violin plot of the distribution of statistics from the
simulations, with a boxplot inside the violin to show the interquartile
range, and dashed lines that join the edges of a band holding 95% of the
simulations, from the 2.5th to the 97.5th percentile (see `perc`), as in
RSiena. The boxplot also shows outliers as crosses. The observed
statistics are shown as points and connected by a line. The observed
statistics are also labelled with their value. If a p-value is available
(as in the case of
[`RSiena::sienaGOF()`](https://rdrr.io/pkg/RSiena/man/test_gof.html)),
it is shown beneath the x-axis.

## Usage

``` r
# S3 method for class 'ag_gof'
plot(x, perc = 0.05, ylab = "Statistic", ...)

# S3 method for class 'gof.stats.monan'
plot(x, cumulative = FALSE, ...)

# S3 method for class 'sienaGOF'
plot(
  x,
  cumulative = FALSE,
  center = FALSE,
  scale = FALSE,
  perc = 0.05,
  period = 1,
  ...
)

# S3 method for class 'gof.ergm'
plot(
  x,
  cumulative = FALSE,
  statistic = c("degree", "odegree", "idegree", "b1degree", "b2degree", "espartners",
    "dspartners", "distance"),
  ...
)
```

## Arguments

- x:

  An object of class "sienaGOF", "gof.stats.monan", or "gof.ergm".

- perc:

  The share of simulations outside the dashed band, half on each side.
  By default 0.05, which gives a band from the 2.5th to the 97.5th
  percentile, as in RSiena.

- ylab:

  The label of the y axis. By default "Statistic".

- ...:

  Other parameters to be passed to the plotting function, for example
  `main = "Title"` for a different title than the default.

- cumulative:

  Logical, indicating whether the statistics should be plotted
  cumulatively (default FALSE). This is typically treated in
  `sienaGOF()` for `{RSiena}`, but treated within the plotting function
  for `{MoNAn}` and 'ergm'. For RSiena, choose a cumulative statistic in
  [`RSiena::sienaGOF()`](https://rdrr.io/pkg/RSiena/man/test_gof.html)
  instead: this argument is ignored.

- center:

  Logical, whether to subtract the median of the simulations from each
  statistic, as in RSiena. By default FALSE.

- scale:

  Logical, whether to divide each statistic by the range of the
  simulations and the observation, as in RSiena. By default FALSE. This
  makes little sense without `center = TRUE`.

- period:

  For a goodness of fit object made with `join = FALSE`, the period to
  plot. By default 1. It is ignored when the periods are joined.

- statistic:

  Character, indicating which statistic to plot. Since 'ergm' package
  GOFs include goodness of fit on multiple statistics, the user must
  specify which statistic to plot. Options are `"deg"` (degree
  distribution), `"espart"` (edgewise shared partners), and `"dist"`
  (geodesic distance). The default is `"deg"`.

## Value

A violin plot showing the distribution of statistics from the
simulations and a line joining points showing the observed statistics.

## Details

Since these plots methods are in `{autograph}`, the plots are
automatically themed according to the current theme set using
[`stocnet_theme()`](https://stocnet.github.io/autograph/reference/theme_set.md).
The function uses the highlight colour defined in the current theme to
highlight the observed statistics. The function also uses the base
colour defined in the current theme to draw the violin and box plots.

It is however completely customisable. While a title is automatically
generated so that the graph is informative, this can be customised by
specifying the `main` argument in the plotting function, or added after
the fact using `{ggplot2}` functions such as
[`ggtitle()`](https://ggplot2.tidyverse.org/reference/labs.html) or
[`labs()`](https://ggplot2.tidyverse.org/reference/labs.html).

The user can choose whether to plot the statistics cumulatively or not.
This is typically handled within
[`RSiena::sienaGOF()`](https://rdrr.io/pkg/RSiena/man/test_gof.html),
but for `MoNAn::monanGOF()` and the 'ergm' package's gof() function the
cumulative option is handled here. The default is to plot the
non-cumulative statistics. This is because the non-cumulative statistics
are often more interpretable, and the cumulative statistics can be
obtained by setting `cumulative = TRUE`.

The function also checks whether any of the statistics have zero
variance across the simulations, and if so, these statistics are not
plotted, with a message to the user indicating which statistics were
omitted.

Note that these methods overwrite any plot methods for these classes
that may be provided by the original packages. You may receive such a
warning in the console when loading the package. Please load
`{autograph}` after these other packages to ensure the plotting methods
included in this package are used, or specify the package when calling
the plotting method directly, e.g.,
`autograph:::plot.sienaGOF(res_siena_gof)`.

## References

Hintze, J. L. and Nelson, R. D. 1998. "Violin plots: A box plot-density
trace synergism". *The American Statistician*, 52:181–184.
[doi:10.1080/00031305.1998.10480559](https://doi.org/10.1080/00031305.1998.10480559)

## See also

Other MoNAn:
[`plot_convergence`](https://stocnet.github.io/autograph/reference/plot_convergence.md)

Other RSiena:
[`plot_interp`](https://stocnet.github.io/autograph/reference/plot_interp.md)

Other ergm:
[`plot_convergence`](https://stocnet.github.io/autograph/reference/plot_convergence.md)

## Examples

``` r
plot(monan_gof)

plot(siena_gof)

plot(siena_gof, center = TRUE, scale = TRUE)

plot(ergm_gof, statistic = "espart")
```
