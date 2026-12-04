# Overview of Kim (2013) normality screening across many variables

Summarize the results of
[`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md)
for all variables: how many are within Kim's thresholds on each scale,
how skewness and excess kurtosis change from the raw to the log scale,
and which variables are the most extreme.

## Usage

``` r
plot_normality_summary(x, top_n = 10)
```

## Arguments

- x:

  A `statplot_normality` object from
  [`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md).

- top_n:

  integer(1). Maximum number of variables shown in each of the four
  panels of `top_variables`. Default 10.

## Value

A list of plots:

- change_bar:

  Bar chart of the number of variables in each category ("Within on
  both", "Within log only", "Within raw only", "Exceeds on both", "Not
  evaluable").

- boxplots:

  Violin plots with boxplots and one point per variable for skewness and
  excess kurtosis on the raw and log scales, with Kim's thresholds as
  dashed lines.

- top_variables:

  A 2 x 2 grid: skewness (top row) and excess kurtosis (bottom row);
  variables whose value is closer to 0 on the log scale (left, green
  arrows) and further from 0 (right, red arrows). Each panel shows up to
  `top_n` variables with the largest change in absolute value,
  \\\|\|raw\| - \|log\|\|\\: the left panels show the variables that
  moved furthest toward 0, the right panels those that moved furthest
  away from 0. Dashed lines show Kim's thresholds for each variable's n.
  An arrow goes from the raw value (open circle) to the log value.
  Panels in a row share the x-axis. Pass the names to
  [`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md)
  to look at the variables.

## Details

**Categories** (`change_bar`). "Within log only" means the raw scale
exceeds the thresholds and the log scale is within them; "Within raw
only" is the reverse. This is only a change in classification, not proof
that one scale is better (see
[`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md)).
Variables where either scale is not evaluable (e.g. negative values,
constant, n \< 4) are counted as "Not evaluable".

**Kim's thresholds in the plots** (`boxplots`, `top_variables`). Kim's
rules depend on sample size. For n \<= 300 the rule \\\|z\| \> t\\ is
the same as \\\|statistic\| \> t \cdot SE\\, so each variable has a
cutoff on the skewness and excess kurtosis scale that depends only on
its n (columns `skewness_cutoff` and `kurtosis_cutoff` of
`x$comparison`). For n \> 300 the cutoffs are 2 and 4. Note the jump at
n = 300: the z-based cutoff for skewness is about 0.46 at n = 300 and
the absolute cutoff 2 at n = 301, so Kim's large-sample rule is much
more lenient. In `top_variables` each variable's own cutoffs are drawn
as short dashed lines on its row (they join into one dashed line when
the variables have the same n). In `boxplots` all variables share one
panel, so the dashed lines use the cutoffs for the median n; when n
differs between variables (e.g. because of missing values) the caption
gives the range of n.

Skewness and excess kurtosis axes use a pseudo-log scale (linear between
-1 and 1, logarithmic beyond), so that a few extreme values don't squash
the rest. `boxplots` and `top_variables` only include variables that are
evaluable on both scales, so the raw and log scales contain the same
variables.

## See also

[`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md),
[`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md)

## Examples

``` r
ggplot2::theme_set(theme_bw2())
set.seed(1)
d <- as.data.frame(cbind(
  matrix(rnorm(100 * 20, mean = 10), ncol = 20),
  matrix(rlnorm(100 * 20), ncol = 20),
  matrix(rexp(100 * 20), ncol = 20),
  matrix(rlnorm(100 * 10, sdlog = 2), ncol = 10),
  matrix(rpois(100 * 10, lambda = 0.5), ncol = 10)
))
res <- check_normality(d)
p <- plot_normality_summary(res)
p$change_bar

p$boxplots

p$top_variables
```
