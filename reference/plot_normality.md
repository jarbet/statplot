# Plot the distribution of variables on the raw and log scales

For each variable checked by
[`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md),
draw a histogram with a fitted normal density and a normal Q-Q plot, on
the raw scale (top row) and the log scale (bottom row). Next to each
row, a text panel shows n, skewness, excess kurtosis, the Kim (2013)
rule that applies to that sample size, and the result: "Exceeds
thresholds" (red) or "Within thresholds" (green). If a scale could not
be evaluated (e.g. the log scale of a variable with negative values),
its row shows the reason instead.

## Usage

``` r
plot_normality(x, vars = NULL, bins = 30)
```

## Arguments

- x:

  A `statplot_normality` object from
  [`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md).

- vars:

  character. Variables to plot. Default `NULL` plots all variables in
  `x` (with a message if there are more than 20).

- bins:

  integer(1). Number of histogram bins. Default 30.

## Value

A named list of patchwork objects, one per variable.

## Details

The plots are returned as a named list, so many variables can be shown
one per tab with
[`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md)
instead of in one huge figure. Draw each plot about 9 x 6 inches.

## See also

[`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md),
[`plot_normality_summary()`](https://github.com/jarbet/statplot/reference/plot_normality_summary.md)

## Examples

``` r
ggplot2::theme_set(theme_bw2())
set.seed(1)
d <- data.frame(normal = rnorm(100), lognormal = rlnorm(100),
                change = rnorm(100))
res <- check_normality(d)
plots <- plot_normality(res)
plots$lognormal

plots$change # log scale skipped: negative values


# In a Quarto chunk with `#| results: asis`, one tab per variable:
# quarto_html_tabset_list(plots, tabset_div = TRUE)
```
