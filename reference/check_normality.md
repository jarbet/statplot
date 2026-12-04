# Screen numeric variables for non-normality with Kim's (2013) skewness and kurtosis rules

For each numeric variable, compute skewness and excess kurtosis on the
raw scale and on a log scale, and compare them with the
sample-size-dependent thresholds of Kim (2013). Use
[`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md)
to plot single variables and
[`plot_normality_summary()`](https://github.com/jarbet/statplot/reference/plot_normality_summary.md)
for an overview of all variables.

## Usage

``` r
check_normality(
  data,
  vars = NULL,
  log_base = 2,
  pseudocount = "half_min",
  negative_action = c("skip", "shift")
)
```

## Arguments

- data:

  A data frame.

- vars:

  character. Names of the numeric columns to check. Default `NULL` uses
  all numeric columns.

- log_base:

  numeric(1). Base of the logarithm, greater than 1 (a base below 1
  would reverse the sign of skewness). Default 2.

- pseudocount:

  `"half_min"` (default) to add half of each variable's smallest
  positive value (after any shift) before taking logs, or a numeric(1)
  \>= 0 to add the same constant to every variable (e.g. 1 for counts).
  See the *Log transformation* section.

- negative_action:

  character(1). What to do with the log scale of variables that contain
  negative values: `"skip"` (default) or `"shift"`.

## Value

An object of class `statplot_normality`: a list with

- results:

  A tibble with one row per variable and scale (`"raw"`, `"log"`): `n`
  (non-missing values), `n_missing`, `n_zero` and `n_negative` (counted
  on the raw values), `mean`, `median`, `sd`, `min`, `max`, `skewness`
  (\\G_1\\), `excess_kurtosis` (\\G_2\\), `se_skewness`, `se_kurtosis`,
  `z_skewness`, `z_kurtosis`, `size_category` (`"small"`, `"medium"`,
  `"large"`), `criterion` (`"z-score"` or `"absolute value"`),
  `skewness_threshold`, `kurtosis_threshold`, `skewness_cutoff`,
  `kurtosis_cutoff` (the thresholds on the skewness and excess kurtosis
  scale, see *Decision rules*), `skewness_ratio`, `kurtosis_ratio`,
  `skewness_flag`, `kurtosis_flag`, `kim_flag` (`TRUE` if either is
  exceeded, `NA` if not evaluable), `kim_class`
  (`"Within Kim thresholds"`, `"Exceeds Kim thresholds"`,
  `"Not evaluable"`), `log_base`, `pseudocount` and `shift` (`NA` on the
  raw scale or when the log scale was skipped), and `status` (`"ok"` or
  the reason a scale was not evaluable).

- comparison:

  A tibble with one row per variable comparing the raw and log scales
  (`_raw` and `_log` columns), the variable's `skewness_cutoff` and
  `kurtosis_cutoff`, plus `change`: `"Within on both"`,
  `"Within log only"` (the raw scale exceeds the thresholds and the log
  scale is within them), `"Within raw only"`, `"Exceeds on both"`, or
  `"Not evaluable"` (either scale not evaluable).

- values:

  A tibble (`variable`, `scale`, `value`) with the non-missing values of
  each evaluated scale, used for plotting.

- settings:

  A list with the arguments used.

## Estimators

For a variable with \\n\\ non-missing values and central moments \\m_k =
\frac{1}{n}\sum (x_i - \bar{x})^k\\:

- Skewness \\G_1 = g_1 \sqrt{n(n-1)}/(n-2)\\, with \\g_1 = m_3 /
  m_2^{3/2}\\.

- Excess kurtosis \\G_2 = \frac{(n-1)}{(n-2)(n-3)}\left\[(n+1) g_2 +
  6\right\]\\, with \\g_2 = m_4 / m_2^2 - 3\\. Excess kurtosis is 0 for
  a normal distribution; "proper" kurtosis is excess kurtosis + 3.

- \\SE\_{skew} = \sqrt{6n(n-1) / ((n-2)(n+1)(n+3))}\\

- \\SE\_{kurt} = 2\\ SE\_{skew} \sqrt{(n^2-1) / ((n-3)(n+5))}\\

- \\z\_{skew} = G_1 / SE\_{skew}\\ and \\z\_{kurt} = G_2 / SE\_{kurt}\\.

These are the estimators used by SPSS (and by Kim, whose Table 1 comes
from SPSS), SAS, and `e1071::skewness(type = 2)` /
`e1071::kurtosis(type = 2)`. The formulas reproduce the standard errors
in Kim's Table 1. Other software (e.g. `moments`, or `type = 1`/`3` in
e1071) uses slightly different estimators, so values can differ in small
samples.

## Decision rules

Kim (2013) recommends, based on the number of non-missing values \\n\\:

|  |  |  |  |
|----|----|----|----|
| Sample size | Kim's wording | Used here | Exceeds if |
| small | n \< 50 | 4 \<= n \< 50 | \|z_skew\| \> 1.96 or \|z_kurt\| \> 1.96 |
| medium | 50 \< n \< 300 | 50 \<= n \<= 300 | \|z_skew\| \> 3.29 or \|z_kurt\| \> 3.29 |
| large | n \> 300 | n \> 300 | \|skewness\| \> 2 or \|excess kurtosis\| \> 4 |

Kim does not say where n = 50 and n = 300 belong; this function puts
both in the medium group. For large samples Kim uses proper kurtosis \>
7, which is excess kurtosis \> 4. Fewer than 4 values, constant values,
or infinite values give `"Not evaluable"` (the statistics are `NA`),
because skewness, kurtosis and their standard errors can't be computed.

`skewness_ratio` and `kurtosis_ratio` divide the statistic that the rule
uses (\\\|z\|\\ for n \<= 300, the absolute skewness or excess kurtosis
for n \> 300) by its threshold. A ratio above 1 means the threshold is
exceeded. Ratios show how far a variable is from Kim's decision
threshold, not how non-normal it is: for n \<= 300 the z-score grows
with \\\sqrt{n}\\, so the same skewness gives a larger ratio in a larger
sample, and the rule switches to absolute cut-offs above n = 300.
Comparing the raw and log ratios of the same variable is fine (same n).
To compare how non-normal variables with different n are, use `skewness`
and `excess_kurtosis`.

`skewness_cutoff` and `kurtosis_cutoff` give each rule as a cutoff on
the skewness and excess kurtosis scale: the rule is exceeded when
\\\|G_1\|\\ \> `skewness_cutoff` or \\\|G_2\|\\ \> `kurtosis_cutoff`.
For n \<= 300, \\\|z\| \> t\\ is the same as \\\|G\| \> t \cdot SE\\, so
the cutoff is the threshold times the standard error, which depends only
on n (e.g. for n = 100, skewness 0.79 and excess kurtosis 1.57). For n
\> 300 the cutoffs are 2 and 4. Variables with the same n share the same
cutoffs.

## Interpretation

Kim's rules are heuristic screening criteria, not formal tests:

- Being within the thresholds does not show that a variable is normally
  distributed. Small samples have little power to detect non-normality,
  and skewness and kurtosis are unstable in small samples.

- The rules are applied to each variable separately, with no correction
  for multiple variables. A variable is flagged if either skewness or
  kurtosis exceeds its threshold. In simulations of normally distributed
  variables (4000 per sample size), 5-7% were flagged for n \< 50 and
  0.5-1.5% for 50 \<= n \<= 300, depending on n. With many variables,
  some "Exceeds" results are expected by chance alone.

- The large-sample cutoffs are rules of thumb and only detect
  substantial asymmetry or heavy tails, not every departure from
  normality.

- \\n\\ is the number of non-missing values of each variable. With
  correlated observations (e.g. repeated measures of the same person),
  there is less information than \\n\\ suggests and the thresholds are
  not calibrated.

- Many methods don't need normally distributed variables. For example,
  linear regression assumes normal residuals, not normal predictors or
  outcomes. A variable that exceeds the thresholds does not by itself
  need to be transformed.

- A variable that moves from "Exceeds" on the raw scale to "Within" on
  the log scale does not prove that the log scale is better. Compare the
  actual skewness (symmetry) and excess kurtosis (tails), look at the
  plots from
  [`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md),
  and consider which scale makes sense for the analysis.

## Log transformation

The log scale is `log(x + shift + pseudocount, base = log_base)`, where
`shift` is 0 unless `negative_action = "shift"` and the variable has
negative values. The input data are never changed.

- Variables with negative values: by default
  (`negative_action = "skip"`) the log scale is not computed and its
  `status` explains why. With `negative_action = "shift"`,
  `shift = -min(x)` moves the smallest value to 0 before adding the
  pseudocount. Shifting changes the shape of the transformed
  distribution depending on where the minimum is, so use it only when
  that makes sense for the variable. The shift depends on the sample's
  minimum, so the same variable gets a different transformation in
  different datasets or subsets; when the transformation must be the
  same everywhere, add a fixed constant to the data yourself before
  calling `check_normality()`.

- Pseudocount: by default (`pseudocount = "half_min"`) each variable
  gets half of its own smallest positive value (after any shift).
  Because this changes with the variable's scale, log-scale skewness and
  kurtosis are the same whatever the units (e.g. ug/L, mg/L or g/L),
  which matters when variables in different units are screened together.
  A fixed pseudocount such as 1 does not have this property: for values
  around 1000 it changes almost nothing, while for values around 0.001
  the log scale becomes nearly linear (log(x + 1) is about x / log(base)
  for small x), so the log transform appears not to help. Drawbacks of
  `"half_min"`: it depends on the sample's smallest positive value (one
  very small value, e.g. near a detection limit, makes it small), so it
  can differ between datasets; and with many zeros, the zeros form a
  separate low cluster that can give negative skewness on the log scale.
  Use `pseudocount = 1` for counts (the usual `log2(x + 1)`), or
  `pseudocount = 0` for a plain log of strictly positive variables
  (variables containing zeros are then skipped on the log scale).

Skewness and kurtosis on the log scale don't depend on `log_base`, since
changing the base only multiplies the values by a constant.

## References

Kim HY (2013). Statistical notes for clinical researchers: assessing
normal distribution (2) using skewness and kurtosis. *Restorative
Dentistry & Endodontics*, 38(1), 52-54.
[doi:10.5395/rde.2013.38.1.52](https://doi.org/10.5395/rde.2013.38.1.52)

## Examples

``` r
set.seed(1)
d <- data.frame(
  normal = rnorm(200, mean = 50, sd = 10),
  lognormal = rlnorm(200),
  counts = rpois(200, lambda = 2),
  change = rnorm(200)
)
res <- check_normality(d)
res
#> <statplot_normality> Kim (2013) skewness/kurtosis screening
#> 4 variable(s); log scale: log(x + half of smallest positive value, base = 2), negative values: skip
#> 
#>                         
#>                          raw log
#>   Within Kim thresholds    2   2
#>   Exceeds Kim thresholds   2   1
#>   Not evaluable            0   1
#> 
#> Raw vs log:
#> 
#>  Within on both Within log only Within raw only Exceeds on both   Not evaluable 
#>               1               1               0               1               1 
#> 
#> Kim's rules are screening heuristics: being within the thresholds does not show normality.
#> See $results (one row per variable and scale) and $comparison (raw vs log), or plot_normality() / plot_normality_summary().
res$comparison
#> # A tibble: 4 × 22
#>   variable      n n_missing skewness_raw skewness_log excess_kurtosis_raw
#>   <chr>     <int>     <int>        <dbl>        <dbl>               <dbl>
#> 1 normal      200         0       0.198        -0.191              -0.190
#> 2 lognormal   200         0       3.22         -0.161              15.6  
#> 3 counts      200         0       0.883        -0.579               1.03 
#> 4 change      200         0      -0.0527       NA                  -0.147
#> # ℹ 16 more variables: excess_kurtosis_log <dbl>, skewness_ratio_raw <dbl>,
#> #   skewness_ratio_log <dbl>, kurtosis_ratio_raw <dbl>,
#> #   kurtosis_ratio_log <dbl>, skewness_cutoff <dbl>, kurtosis_cutoff <dbl>,
#> #   skewness_flag_raw <lgl>, skewness_flag_log <lgl>, kurtosis_flag_raw <lgl>,
#> #   kurtosis_flag_log <lgl>, kim_class_raw <chr>, kim_class_log <chr>,
#> #   change <fct>, status_raw <chr>, status_log <chr>

# log2(x + 1) for counts, natural log
check_normality(d, vars = "counts", pseudocount = 1,
                log_base = exp(1))$results
#> # A tibble: 2 × 33
#>   variable scale     n n_missing n_zero n_negative  mean median    sd   min
#>   <chr>    <chr> <int>     <int>  <int>      <int> <dbl>  <dbl> <dbl> <dbl>
#> 1 counts   raw     200         0     35          0 2.02    2    1.61      0
#> 2 counts   log     200         0     35          0 0.954   1.10 0.569     0
#> # ℹ 23 more variables: max <dbl>, skewness <dbl>, excess_kurtosis <dbl>,
#> #   se_skewness <dbl>, se_kurtosis <dbl>, z_skewness <dbl>, z_kurtosis <dbl>,
#> #   size_category <chr>, criterion <chr>, skewness_threshold <dbl>,
#> #   kurtosis_threshold <dbl>, skewness_cutoff <dbl>, kurtosis_cutoff <dbl>,
#> #   skewness_ratio <dbl>, kurtosis_ratio <dbl>, skewness_flag <lgl>,
#> #   kurtosis_flag <lgl>, kim_flag <lgl>, kim_class <chr>, log_base <dbl>,
#> #   pseudocount <dbl>, shift <dbl>, status <chr>

# Shift variables with negative values to 0 before taking logs
check_normality(d, vars = "change", negative_action = "shift")$results
#> # A tibble: 2 × 33
#>   variable scale     n n_missing n_zero n_negative   mean median    sd   min
#>   <chr>    <chr> <int>     <int>  <int>      <int>  <dbl>  <dbl> <dbl> <dbl>
#> 1 change   raw     200         0      0        109 -0.122 -0.152 1.03  -2.94
#> 2 change   log     200         0      0        109  1.49   1.58  0.626 -2.28
#> # ℹ 23 more variables: max <dbl>, skewness <dbl>, excess_kurtosis <dbl>,
#> #   se_skewness <dbl>, se_kurtosis <dbl>, z_skewness <dbl>, z_kurtosis <dbl>,
#> #   size_category <chr>, criterion <chr>, skewness_threshold <dbl>,
#> #   kurtosis_threshold <dbl>, skewness_cutoff <dbl>, kurtosis_cutoff <dbl>,
#> #   skewness_ratio <dbl>, kurtosis_ratio <dbl>, skewness_flag <lgl>,
#> #   kurtosis_flag <lgl>, kim_flag <lgl>, kim_class <chr>, log_base <dbl>,
#> #   pseudocount <dbl>, shift <dbl>, status <chr>
```
