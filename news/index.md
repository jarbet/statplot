# Changelog

## statplot (development version)

### Added

- New
  [`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md),
  [`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md)
  and
  [`plot_normality_summary()`](https://github.com/jarbet/statplot/reference/plot_normality_summary.md)
  screen numeric variables for non-normality with the skewness and
  kurtosis rules of Kim (2013, *Restor Dent Endod*,
  <doi:10.5395/rde.2013.38.1.52>), on both the raw scale and a log scale
  (`log(x + pseudocount, base = log_base)`, default base 2).
  - [`check_normality()`](https://github.com/jarbet/statplot/reference/check_normality.md)
    computes skewness and excess kurtosis (the SPSS estimators that Kim
    uses), their standard errors and z-scores, and applies Kim’s rules
    for the sample size: \|z\| \> 1.96 for n \< 50, \|z\| \> 3.29 for 50
    \<= n \<= 300, and \|skewness\| \> 2 or \|excess kurtosis\| \> 4 for
    n \> 300. Kim leaves n = 50 and n = 300 undefined; both are put in
    the middle group here.
  - It returns a long results table (one row per variable and scale), a
    raw-vs-log comparison table, and a print method that summarizes the
    counts.
  - Variables are labelled “Within Kim thresholds”, “Exceeds Kim
    thresholds” or “Not evaluable” (n \< 4, constant, all missing or
    infinite values), never “normal”.
  - Variables with negative values are not log-transformed unless you
    set `negative_action = "shift"`, and the shift is reported. The
    default `pseudocount = "half_min"` adds half of each variable’s
    smallest positive value, so log-scale skewness, excess kurtosis and
    screening results are unchanged by unit conversions (e.g. mg/L to
    ug/L) (useful when screening variables on very different scales).
    `pseudocount = 1` gives the usual `log2(x + 1)` for counts, and
    `pseudocount = 0` a plain log.
  - [`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md)
    returns a named list with one plot per variable (histogram and
    normal Q-Q plot on both scales, with the statistics), ready for
    [`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md).
  - [`plot_normality_summary()`](https://github.com/jarbet/statplot/reference/plot_normality_summary.md)
    compares all variables at once and returns a list of plots: a bar
    chart of how many variables are within the thresholds on both
    scales, only one scale, or neither (`change_bar`); violin plots with
    boxplots of skewness and excess kurtosis on both scales, with Kim’s
    thresholds as dashed lines (`boxplots`); and a 2 x 2 grid of the
    variables whose skewness or kurtosis changed most, toward 0 or away
    from it, after the log transformation (`top_variables`), to look at
    with
    [`plot_normality()`](https://github.com/jarbet/statplot/reference/plot_normality.md).
  - The results include `skewness_cutoff` and `kurtosis_cutoff`: Kim’s
    rules expressed on the skewness and excess kurtosis scale (for n \<=
    300, the z threshold times the standard error), used for the
    threshold lines in the plots.
  - e1071 is added to Suggests (used only in tests to check the
    estimators).

## statplot 0.10.0 - 2026-12-04

### Added

- New
  [`table_basic_interactive()`](https://github.com/jarbet/statplot/reference/table_basic_interactive.md):
  interactive counterpart of
  [`table_basic()`](https://github.com/jarbet/statplot/reference/table_basic.md)
  for HTML output. Shows a data frame as a searchable, paged DT table
  with a filter box above each column and no row-number column, using
  column labels as headers where available. `filter`, `options` (merged
  with the defaults) and `...` (passed to
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html),
  e.g. `caption`, `class`, `extensions`) allow further customization.
  Adds DT to Imports.

- [`table1viz()`](https://github.com/jarbet/statplot/reference/table1viz.md)
  gains a `type` argument for per-variable continuous or categorical
  overrides. Unspecified variables keep automatic detection; explicit
  categorical overrides show both levels of binary variables.

- New
  [`tab_panel()`](https://github.com/jarbet/statplot/reference/tab_panel.md)
  puts Markdown text (e.g. a bullet list or a note) in a tab made by
  [`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md),
  alone or together with plots, tables or a nested tabset:
  e.g. `list(Linear = tab_panel("- Linear scale\n- n = 32", p1))`. Items
  are shown in order; text is written as Markdown and other objects are
  printed.

- [`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md)
  supports nested lists, so one call can make nested tabsets (tabs
  within a tab). An element that is a plain list (class exactly
  `"list"`) becomes an inner tabset in its own `::: {.panel-tabset}`
  div, with tab headings one level deeper;
  e.g. `list("Part 1" = list(Linear = p1, Log = p1_log), "Part 2" = list(Linear = p2, Log = p2_log))`
  gives outer tabs “Part 1” and “Part 2”, each with “Linear” and “Log”
  tabs. Lists can mix plots and nested lists and nest more than two
  levels deep. ggplot objects, data frames, gt and flextable tables and
  htmlwidgets are printed as before. Nested lists must be named (`title`
  only applies to the top level), `NULL` elements are skipped at every
  level, and nesting that would need a heading level above 6 is an
  error. Unlike before, a plain list element is now shown as tabs
  instead of being printed.

- [`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md)
  now warns when it is knitted in a chunk whose label starts with
  `fig-`. Quarto treats such a chunk as one cross-referenced figure,
  moves all plots below the tabset and leaves every tab empty; renaming
  the label without the `fig-` prefix fixes it.

### Fixed

- [`quarto_html_tabset_list()`](https://github.com/jarbet/statplot/reference/quarto_html_tabset_list.md)
  can now make Quarto tabsets reliably. Quarto only creates tabs from
  headings inside a `::: {.panel-tabset}` fenced div. The R Markdown
  style heading attribute (`## Title {.panel-tabset}`) creates no tabs
  in Quarto (checked with Quarto 1.9), and the function always wrote
  `##` headings, which can’t sit below a `##` section. New arguments:
  `heading_level` (1-6, default 2) sets the level of the tab headings;
  `tabset_div = TRUE` wraps the tabs in a `::: {.panel-tabset}` div;
  `tabset_title` also writes a heading of level `heading_level - 1`
  above the tabset
  (e.g. `quarto_html_tabset_list(plots, heading_level = 3, tabset_title = "Distributions")`).
  Existing calls write the same Markdown as before, so they still work
  inside a `::: {.panel-tabset}` div written in the document. Arguments
  are now validated: unnamed lists without `title`, missing, empty or
  multi-line titles, and `title` of the wrong length give clear errors.
  Empty or all-`NULL` lists write nothing. A warning is given when the
  function is knitted in a chunk without `results: asis`, since no tabs
  can be made there.

- [`table1viz()`](https://github.com/jarbet/statplot/reference/table1viz.md):
  grouped tables (`name_groupvar` set) now show variable labels stored
  as plain `"label"` attributes, as ungrouped tables already did.
  Before, the step that drops rows with a missing group used base `[`,
  which removed these attributes from data-frame columns, so the raw
  variable names were shown. Tibbles and `haven_labelled` columns were
  not affected, and neither were grouped tables using
  `missing_group = "show"` when some group values were missing.

### Changed

- `table1viz`: continuous variables now show median (MAD) and min; max
  by default, instead of mean (SD) and min; max. MAD is the median
  absolute deviation, `median(abs(x - median(x)))`, without the 1.4826
  scaling factor that [`stats::mad()`](https://rdrr.io/r/stats/mad.html)
  uses. A table note defines MAD whenever it is shown, and `"{MAD}"` can
  be used in your own `statistic` strings. To get mean (SD) back, pass
  `statistic = list(gtsummary::all_continuous() ~ c("{mean} ({sd})", "{min}; {max}"), gtsummary::all_categorical() ~ "{n} ({p}%)")`.

- `table1viz`: categorical variables with missing values now show counts
  as `n / N (%)`, where N is the number of non-missing values in the
  column (the percentage’s denominator). Before, only `n (%)` was shown,
  and N could not be read from the table. The new `show_denominator`
  argument controls this: `"ifmissing"` (default), `"always"` or `"no"`.
  It only changes variables that use the default `"{n} ({p}%)"`
  statistic. “N missing” rows likewise show `n / N (%)`, with N the
  total number of observations in the column (e.g. `30 / 200 (15%)`),
  unless `show_denominator = "no"`. The table note now reads “Category
  percentages are n / N, where N excludes missing values.”, and a new
  note says that hatched (striped) bars show % missing.

## statplot 0.9.0 - 2026-11-17

### Added

- `table1viz`: new function for a “visual Table 1” (inspired by Furmaga
  et al. 2026, *J Clin Epidemiol*). It summarizes a cohort, optionally
  by group, like
  [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md)/[`table_overall_and_group()`](https://github.com/jarbet/statplot/reference/table_overall_and_group.md),
  and adds inline SVG graphics. Continuous variables get a violin with
  an inner boxplot (default), a boxplot, or a density sparkline, drawn
  on an x-axis shared across groups. Categorical and binary variables
  get percentage bars next to each `n (%)`. With
  `plot_layout = "combined"` (default), all groups are drawn together in
  one “Distribution” column; `"columns"` puts a graphic in each group’s
  column instead. Bars use the same column-percentage denominators as
  gtsummary (missing values are excluded from category percentages, and
  the “N missing” row is out of all observations); table notes say when
  denominators differ or when rows with a missing group were excluded.
  Violins are trimmed to each group’s own range (like
  [`ggplot2::geom_violin()`](https://ggplot2.tidyverse.org/reference/geom_violin.html)),
  so they never extend past a group’s minimum or maximum; density
  sparklines keep their full tails. Returns a `gt::gt_tbl`, so `gt` (\>=
  0.10.0) is now a dependency. Column headers are left-aligned by
  default (`header_align = "center"` to center them). A vertical line to
  the right of the Overall column sets it apart from the group columns
  (`overall_divider = FALSE` to remove it). A thicker line above each
  variable shows where a new variable starts (`variable_divider = FALSE`
  to remove it); the thin lines between rows within a variable are left
  out (`row_lines = TRUE` to draw them in gt output). Continuous
  variables show mean (SD) and min; max by default (the graphic already
  shows the median and quartiles; “;” separates min and max since
  numbers use commas for thousands). A median (Q1, Q3) row can be added
  through `statistic` (recommended for skewed variables) and keeps
  gtsummary’s “Median (Q1, Q3)” label. `digits = NULL` by default, so
  gtsummary picks the decimals for each continuous variable from its
  spread (small-scale variables are not rounded to 0.0). Date/time
  columns (`Date`, `POSIXt`, `difftime`) give a clear error asking to
  convert them to numbers. `bar_axis = TRUE` adds a small 0-100% x-axis
  under the last percentage bar of each variable, with ticks set by
  `bar_axis_breaks` (default 0%, 50%, 100%; names become labels; labels
  that would overlap in narrow bars are hidden, ticks are kept).
  [`table1viz()`](https://github.com/jarbet/statplot/reference/table1viz.md)
  no longer changes the session’s gtsummary theme: it applies its own
  theme for the call only (so a theme the caller has set, e.g. percent
  formatting, can’t change the table’s numbers) and then restores the
  caller’s theme. New `output` argument (`"auto"`, `"gt"`,
  `"flextable"`): by default, knitting to Word (e.g. Quarto
  `format: docx`) returns a flextable that becomes a native, editable
  Word table, with the graphics drawn as Word vector shapes in the cells
  (no image files or post-render step needed); plots in the combined
  layout sit in merged cells spanning their rows. The flextable path
  needs the suggested flextable and xml2 packages.

- `plot_subgroup_forest`: new function for a table-style subgroup forest
  plot, like those in journal articles: one stacked plot with aligned
  text columns (Subgroup \| Group \| Events / N \| forest \| Estimate
  (95% CI) \| P for interaction), a bold heading row per subgroup
  variable, and alternating background bands per subgroup level.
  Supports several groups (e.g. cohorts or studies, one row each per
  level, with a dash where a group has no estimate) or a single group
  (no Group column); the Events / N (or N) and P for interaction columns
  are optional. Also supports any estimate (`null_value`, e.g. `0` for
  differences), a log scale (`log_scale`), custom column headers
  (`labels`; the defaults are neutral, e.g. “Estimate (95% CI)”), a
  reference-level label (`ref_col`, `ref_label`), and any installed font
  (`font_family`; non-PDF fonts are measured with the suggested
  systemfonts package). A CI running past user-set `x_limits` is drawn
  with an arrow at the cut end rather than a cap, and an estimate beyond
  the limits is not drawn, so the figure never shows a bound or estimate
  it doesn’t have. Events / N stay visible for a level with no estimate
  (e.g. 0 / 45). Column widths are measured from the text in inches, so
  draw the plot at the size given by the new
  [`subgroup_forest_size()`](https://github.com/jarbet/statplot/reference/subgroup_forest_size.md)
  (e.g. as Quarto `fig-width`/`fig-height` via `!expr`).

- `plot_survival_curves`: new `weights` argument to produce weighted
  survival curves (e.g. inverse probability of treatment weighting,
  IPTW). Accepts either the name of a numeric column in `data` or a
  numeric vector of length `nrow(data)`; weights must be strictly
  positive (matching the requirements of the underlying
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)/[`survival::survfit.formula()`](https://rdrr.io/pkg/survival/man/survfit.formula.html)
  calls). When supplied, the Cox model used for the HR/p-value
  annotation is fit with `robust = TRUE` (sandwich variance), and for
  `group_var` with more than 2 levels the omnibus p-value is a robust
  Wald test from a weighted Cox model rather than a log-rank test, since
  [`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html)
  does not support weights.

- `plot_survival_curves`: new `risktable_counts` argument (default
  `"both"`) controls how the risk table displays counts when `weights`
  is supplied: `"weighted"` shows the rounded weighted (“effective”)
  counts with row labels suffixed `": Weighted"`
  (e.g. `"At Risk: Weighted"`), `"unweighted"` shows the raw unweighted
  subject counts with unsuffixed labels, and `"both"` shows each cell as
  `"weighted (unweighted)"` with row labels suffixed
  `": Weighted (Raw)"`.

- `plot_survival_curves`: new `id` argument, the name of a subject
  identifier column in `data`. It is required when `weights` is supplied
  and `surv_obj` is a counting-process `Surv(time1, time2, event)`
  object (e.g. left-truncated data), so the robust sandwich variance
  used for the weighted Cox model annotation knows which rows belong to
  the same subject; without it, a subject contributing more than one
  `(time1, time2]` interval (e.g. time-varying covariates) would be
  silently treated as multiple independent subjects, producing an
  anti-conservative HR/p-value. It is optional for a plain
  right-censored `Surv(time, event)` object, where each row is always
  its own independent subject.

### Changed

- `plot_confidence_intervals`: `vline_xintercept = NULL` now draws no
  reference line.

- Fewer dependencies: BoutrosLab.plotting.general, effectsize,
  rcompanion, poolr, forcats, labelled, tidyr, tibble and broom are no
  longer required, and asht moved from Imports to Suggests. This removes
  about 50 packages from a fresh install. The effect sizes are now
  computed by statplot itself and checked in the tests against
  `effectsize` on hundreds of random datasets:

  - `plot_2_categorical_vars`: bias-corrected Cramér’s V matches
    `effectsize::cramers_v(adjust = TRUE)`. Its 95% CI is found by exact
    root-finding rather than `effectsize`’s
    [`optim()`](https://rdrr.io/r/stats/optim.html) search, so CI limits
    can differ slightly (usually \< 0.001). In rare cases where
    [`optim()`](https://rdrr.io/r/stats/optim.html) failed to converge,
    the old upper limit was wrong (e.g. equal to the estimate) and is
    now correct. Empty rows/columns (e.g. unused factor levels) are
    dropped instead of causing an error.
  - `plot_numeric_by_3plusgroups`: rank epsilon-squared is unchanged
    (`H / (n - 1)`). Its bootstrap CI uses the same within-group
    resampling as before but different random draws, so CI limits change
    slightly.
  - `plot_numeric_by_3plusgroups`: the p-value in the subtitle is
    formatted with
    [`format_pvalue()`](https://github.com/jarbet/statplot/reference/format_pvalue.md),
    like the other plots (e.g. `p= 0.034`; `p= 0.0012` now shows as
    `0.001`).
  - `plot_numeric_by_2groups`: the returned `wilcox` results are now a
    plain data.frame for both `effect_size` options (before,
    `"median_difference"` gave a tibble and `"c_index"` a data.frame).
    Columns and values are unchanged.
  - `plot_numeric_by_2groups`: `effect_size = "c_index"` now needs the
    suggested asht package (you are prompted to install it if missing).
  - `plot_heatmap`: a `row_var`/`col_var` combination with more than one
    distinct `value_var` now gives a clear error.

- `plot_1_categorical_var`: add option to include category labels as
  text inside bar segments (TRUE by default)

- `theme_bw2`/`theme_classic2`: new `markdown` argument (default
  `TRUE`). By default, the plot title, subtitle, caption, axis titles,
  and legend title are now rendered with
  [`ggtext::element_markdown()`](https://wilkelab.org/ggtext/reference/element_markdown.html)
  instead of
  [`ggplot2::element_text()`](https://ggplot2.tidyverse.org/reference/element.html),
  so these labels can contain markdown/HTML,
  e.g. `labs(x = "log<sub>2</sub> FC", title = "*Volcano plot*")`. Axis
  tick labels and legend text are left as plain text (they are often
  populated from data values), but can still be switched to markdown
  manually via `theme(axis.text.x = ggtext::element_markdown())`. Use
  `"<br>"` instead of `"\n"` for line breaks in labels that go through
  these markdown elements. Set `markdown = FALSE` to restore the
  previous plain-text behavior. All of `statplot`’s own plotting
  functions that bold these elements internally were updated to use
  [`ggtext::element_markdown()`](https://wilkelab.org/ggtext/reference/element_markdown.html)
  to remain compatible with the new default;
  [`plot_upset()`](https://github.com/jarbet/statplot/reference/plot_upset.md)
  (with `backend = "UpSetR"`, the default) additionally isolates its
  call to [`UpSetR::upset()`](https://rdrr.io/pkg/UpSetR/man/upset.html)
  from the global theme, since UpSetR’s own internal theme overrides are
  incompatible with a globally set `element_markdown()` theme (e.g. via
  `ggplot2::theme_set(theme_bw2())`).

- `plot_dotmap`/`plot_pathways`: since
  [`ggtext::element_markdown()`](https://wilkelab.org/ggtext/reference/element_markdown.html)
  cannot render a plotmath
  [`expression()`](https://rdrr.io/r/base/expression.html) (it would
  print literally instead of being parsed as plotmath), these functions
  now fall back to a plain-text `legend.title` for the whole plot
  whenever a plotmath
  [`expression()`](https://rdrr.io/r/base/expression.html) is used for a
  legend title (`legend_pvalue_title`/`legend_dotsize_title` in
  `plot_dotmap`; `legend_color_title` in `plot_pathways`), including
  their own
  [`expression()`](https://rdrr.io/r/base/expression.html)-based
  defaults. This is handled by a new internal helper,
  [`plain_legend_title_theme()`](https://github.com/jarbet/statplot/reference/plain_legend_title_theme.md).
  In `plot_pathways`, this also converts any `"<br>"` in
  `legend_pathway_size_title` to `"\n"` so its line break still renders
  as plain text in that case.

- `plot_covariate_heatmap`: fixed the merged legend title
  (`merge_legends = TRUE`, when two or more covariates share an
  identical color mapping) so the combined covariate names still appear
  on separate lines. Unlike `plot_dotmap`/`plot_pathways`, this function
  never sets `legend.title` itself, so whether it is markdown (e.g. via
  `ggplot2::theme_set(theme_bw2())`) or plain text (no
  [`theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html),
  or `theme_bw2(markdown = FALSE)`) depends entirely on whichever
  default theme is active when the plot is drawn; the line-break
  character used to join the covariate names (`"<br>"` for markdown,
  `"\n"` for plain text) is now chosen to match.

  **Potentially breaking:** in ggplot2 \>= 4.0, further overriding one
  of these markdown elements with
  [`ggplot2::element_text()`](https://ggplot2.tidyverse.org/reference/element.html)
  (e.g. `theme_bw2() + theme(axis.text.x = element_text(angle = 45))` —
  note `axis.text.x` is not one of the markdown elements, so this
  example is unaffected; but
  `theme(plot.title = element_text(size = 14))` is) now errors (“Only
  elements of the same class can be merged”). Use
  [`ggtext::element_markdown()`](https://wilkelab.org/ggtext/reference/element_markdown.html)
  for such overrides instead, or set `markdown = FALSE`.

### Removed

- `plot_effectsize_01_intervals()` and `plot_bars()` have been removed.
  Use
  [`plot_confidence_intervals()`](https://github.com/jarbet/statplot/reference/plot_confidence_intervals.md)
  instead of `plot_effectsize_01_intervals()`; to sort rows by estimate
  and fix the x-axis to 0-1 as before:

  ``` r

  d$effect <- reorder(d$effect, d$estimate)
  plot_confidence_intervals(
      d,
      effect_size = "estimate",
      ci_low = "lower",
      ci_high = "upper",
      id = "effect",
      vline_xintercept = NULL
  ) +
      ggplot2::scale_x_continuous(limits = c(0, 1))
  ```

  Use
  [`ggplot2::geom_col()`](https://ggplot2.tidyverse.org/reference/geom_bar.html)
  instead of `plot_bars()`.

### Fixed

- `plot_numeric_by_3plusgroups`: `n_boot` is now used for the
  epsilon-squared bootstrap CI (it was ignored before, so 200 resamples
  were always used; the default is 1000).

- `plot_numeric_by_3plusgroups`: `show_effect_size = FALSE` no longer
  errors; the returned `stats` has `NA` effect sizes.

- `plot_survival_curves`: fixed the log-rank p-value degrees of freedom
  for `group_var` with more than 2 levels. Previously computed as
  `length(sd$n) - 1`, which is only correct when every group has at
  least one expected event; now uses
  [`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html)’s
  own `pvalue`, which correctly handles groups with zero expected
  events.

- `plot_survival_curves`: fixed an error (“one of cluster or id is
  needed”) when `weights` was supplied together with a left-truncated /
  counting-process `Surv(time1, time2, event)` object. This now requires
  the new `id` argument (a subject identifier column), which is passed
  through to the weighted
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
  calls used for the HR/p-value annotation so the robust sandwich
  variance correctly clusters by subject rather than assuming every row
  is independent.

## statplot 0.8.0 - 2026-07-16

### Added

- `plot_1_categorical_var`: visualize the distribution of a single
  categorical variable as a 100% stacked bar. It includes options for
  text labels inside the bars (counts, percentages, or both).

- `data(hallmark_pathway_categories)` has 2 new columns that give more
  human-readable labels that can be used for plots or in-text reference

- `plot_numeric_by_2groups`: new `facet_cols` parameter enables faceting
  by additional variables. When supplied, a separate Wilcoxon test is
  computed within each unique combination of facet columns, with
  annotations automatically retained for use with
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  or
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).

- `plot_numeric_by_2groups`: new `effect_size` parameter (default
  `"median_difference"`) allows selection between Hodges-Lehmann median
  difference estimate or concordance probability (`"c_index"`) via
  [`asht::wmwTest()`](https://rdrr.io/pkg/asht/man/wmwTest.html).

- `plot_numeric_by_2groups`: new annotation parameters
  `text_effectsize_vjust`, `text_n_vjust`, and `text_effectsize_prefix`
  to customize in-plot text positioning and labeling.

- `format_pvalue`: complete redesign with new parameters for flexible
  p-value formatting:

  - `p_text` (default `"p"`) and `p_symbol` (default `"= "`) for custom
    prefix/operator formatting
  - `truncate_pvalue` (default `FALSE`) to display p \< 0.001 as
    `"p<0.001"` or use scientific notation
  - `html` (default `TRUE`) to format scientific notation with HTML
    `<sup>` tags for use in markdown/Quarto or with
    [`ggtext::geom_richtext()`](https://wilkelab.org/ggtext/reference/geom_richtext.html)
  - `format` parameter supporting `"text"` (default) or `"plotmath"` for
    use with `ggplot2::geom_text(parse = TRUE)`

- `plot_barplot_by_group`: new `use_format_pvalue` parameter (default
  `TRUE`) controls p-value formatting in bracket labels — when `TRUE`,
  p-values are formatted using
  [`format_pvalue()`](https://github.com/jarbet/statplot/reference/format_pvalue.md);
  when `FALSE`, uses simple formatting.

- `plot_barplot_by_group`: new `y_expand_top` parameter (default `0.1`)
  controls the fraction of y-axis range to add above bracket text to
  prevent clipping at the top of the plot.

### Changed

- features in **`format_pvalue:`**

  - **Whitespace control**: An option was added to handle
    whitespace/formatting for HTML p-values more flexibly.

- features in `table_overall, table_overall_and_group`:

  - **`binary_01_only_show1`**: A new parameter in
    [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md)
    that, when `TRUE` (default), only displays the summary for the “1”
    or “Yes” value of binary variables.

  - **`missing`**: Added to both
    [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md)
    and
    [`table_overall_and_group()`](https://github.com/jarbet/statplot/reference/table_overall_and_group.md)
    to control how missing data is displayed (options: `"ifany"`,
    `"no"`, or `"always"`).

  - **`statistic`**: Now a required argument in
    [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md)
    allowing for customizable summary statistics.

  - **`stats_col_label`**: Added to
    [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md)
    with input validation to customize the header of the summary column.

  - **`digits`**: Now explicitly exposed as a parameter in
    [`table_overall()`](https://github.com/jarbet/statplot/reference/table_overall.md).

- features in **`plot_survival_curves:`**

  - **`line_size`**: A new parameter allows for controlling the
    thickness of the survival curve lines.

  - **`confidence_bands`**: Added a parameter to toggle the display of
    confidence bands (default is `TRUE`).

- `plot_numeric_by_2groups`: **Breaking change** — removed `title`
  parameter. Plots no longer include a default title; use
  `+ ggplot2::ggtitle()` to customize.

- `plot_numeric_by_2groups`: statistics are now displayed as in-plot
  annotations (top and bottom) rather than in the plot subtitle, with
  HTML-formatted text via
  [`ggtext::geom_richtext()`](https://wilkelab.org/ggtext/reference/geom_richtext.html)
  for more flexible rendering including superscripts and line breaks.

- `plot_numeric_by_2groups`: new `alpha` parameter (default `0.7`)
  controls fill transparency for violin and boxplot geoms.

- `plot_numeric_by_2groups`: default `digits` parameter now depends on
  `effect_size` — 1 for median difference, 2 for C-index.

- `plot_numeric_by_2groups`: new `facet_pvalue` parameter (default
  `"both"`) controls whether faceted plots display p-values, q-values
  (FDR-adjusted), or both; q-values are automatically computed when
  faceting is used.

- `format_pvalue`: **Breaking change** — removed `p_symbol` and
  `include_p_symbol` parameters (now use `p_text`, `p_symbol`,
  `truncate_pvalue`, `html`, and `format`). The function now supports
  HTML/plotmath output formats and scientific notation with flexible
  customization.

- `plot_barplot_by_group`: changed default `bracket_text_gap` from
  `0.05` to `0.01` for tighter text spacing.

- `plot_barplot_by_group`: bracket labels now use
  [`ggtext::geom_richtext()`](https://wilkelab.org/ggtext/reference/geom_richtext.html)
  instead of
  [`ggplot2::geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  to support HTML-formatted labels with rich text features (e.g.,
  superscripts, HTML line breaks).

- `plot_survival_curves`: replaced `BoutrosLab.plotting.general`
  annotation formatting with
  [`format_pvalue()`](https://github.com/jarbet/statplot/reference/format_pvalue.md)
  and now places p-value/hazard-ratio labels with
  [`ggtext::geom_richtext()`](https://wilkelab.org/ggtext/reference/geom_richtext.html).

## statplot 0.7.0 - 2026-05-04

### Added

- `patchwork_rowtitle`: new function to create row titles for patchwork
  compositions. Produces a ggplot object with centered text in a
  customizable box, suitable for use as either an entire row spanning
  all columns or as a narrow left-side column. Supports customization of
  text position/size (`x`, `y`, `size`, `hjust`, `vjust`), background
  styling (`fill`, `color`, `linewidth`), and plot margins
  (`margin_top`, `margin_right`, `margin_bottom`, `margin_left`).

- `quarto_note`: new function to render colored reviewer or collaborator
  notes in Quarto documents. Produces colored text in HTML, colored
  LaTeX in PDF, and custom paragraph styles in Word documents. Supports
  customizable text color and Word style names.

### Changed

- `theme_bw2` and `theme_classic2`: refactored to use an internal
  [`theme_base()`](https://github.com/jarbet/statplot/reference/theme_base.md)
  helper function that consolidates common bold styling (titles, axis
  labels, legend titles, and plot tags). Both themes now apply
  [`theme_base()`](https://github.com/jarbet/statplot/reference/theme_base.md)
  consistently, reducing code duplication.

- `plot_pvalue_barplot`: new `exponentiate_labels` argument (default
  `FALSE`) allows formatting x-axis labels with exponential notation and
  superscripts (e.g., 1, 10^-1, 10^-2, 10^-3, \<10^-x) when
  `mlog10_transform_pvalue = TRUE`. Uses R expressions via
  [`bquote()`](https://rdrr.io/r/base/bquote.html) for proper rendering
  of mathematical notation in plots. When `exponentiate_labels = TRUE`
  without `mlog10_transform_pvalue = TRUE`, a warning is issued.

- `plot_barplot_by_group`: major refactoring for more flexible faceting
  support:

  - **Breaking changes**: removed `group_col` parameter (no longer
    auto-facets by group); removed `show_text_groups` parameter; removed
    `strip_position` parameter
  - **New parameter**: `facet_cols` (optional character vector) supports
    multi-level faceting via user-supplied column names; when supplied,
    significance brackets are computed per unique combination of those
    columns
  - **API changes**: `condition_col`, `mean_col`, `error_col`, and
    `p_col` are now required arguments (previously had defaults)
  - **Faceting approach**: users now explicitly add
    `+ ggplot2::facet_wrap()` or `+ ggplot2::facet_grid()` after the
    function call; bracket annotations facet automatically via retained
    grouping columns
  - **Updated examples**: demonstrate single-panel, single-faceting,
    multi-faceting, and custom label workflows

- `plot_heatmap`: added `row_title_gp` and `column_title_gp` parameters
  to allow customization of row and column split label styling. Both
  parameters accept [`grid::gpar()`](https://rdrr.io/r/grid/gpar.html)
  objects and default to `grid::gpar(fontface = "bold")` for bold split
  labels.

- `plot_heatmap`: added `annotation_legend_param` to customize
  annotation legend titles and appearance for row and column covariates,
  including support for overriding auto-generated titles when
  `merge_legends = TRUE`.

### Fixed

- `plot_heatmap`: fixed factor covariate legend rendering when a factor
  covariate exists only on one side (column-only or row-only).
  Previously, combining a `NULL` value with a factor vector via
  `c(NULL, factor_vector)` would drop factor attributes and convert the
  result to integer codes (`"1"`, `"2"`, `"3"`), which then appeared in
  the legend and color mapping instead of proper factor labels. Now
  converts each side (row and column) to character independently before
  combining, preserving factor label names in all cases.

- `plot_confidence_intervals`: fixed y-axis alignment when displaying
  grouped data with a p-value barplot. Previously, the y-axis limits of
  the confidence interval plot were calculated based on the dodged
  `y_pos` values, causing misalignment with the p-value plot’s fixed
  limits. Now uses fixed y-axis limits that match the p-value panel,
  ensuring perfect alignment of tick marks regardless of dodging.

## statplot 0.6.0 - 2026-04-15

### Added

- `table_basic`: new function for creating clean, formatted tables using
  tinytable. Supports column-level rounding control via named lists or
  vectors, optional comma formatting for large numbers, and configurable
  handling of missing values. By default uses bold header rows and can
  respect column `label` attributes.

### Changed

- `plot_pvalue_barplot`: expanded examples to demonstrate 6 use cases
  including default p/q-value overlay, basic transformation with vline,
  raw p-value scale, fill mapping by group, custom significance
  thresholds, and custom q-values.

- `plot_pvalue_barplot`: default `-log10(p)` x-axis breaks now use
  meaningful p-value ticks (`1, 0.1, 0.01, 0.001`) instead of
  equally-spaced integer breaks; the smallest p-value tick is labeled
  with a `"<"` prefix (e.g., `"<0.001"`) to indicate that values below
  this threshold are represented, and the label is determined by the
  largest break on the -log10 scale (not hard-coded to `0.001`) for
  robust support of custom breaks.

- `plot_pathways`: default `color_low`, `color_mid`, and `color_high`
  changed from `NULL` to `"blue"`, `"white"`, and `"red"`, respectively,
  providing a sensible default diverging color palette without requiring
  explicit user specification.

- `plot_pathways`, `plot_dotmap`: new `legend_position` argument
  (default `"right"`) allows users to control the legend position via
  `ggplot2::theme(legend.position = ...)`. Common values include
  `"right"`, `"left"`, `"top"`, `"bottom"`, or `"none"` to hide the
  legend.

- `combine_pvalues`: now allows p-values equal to 1 (previously
  rejected); validation changed from `p > 0 & p < 1` to
  `p > 0 & p <= 1`.

- `plot_confidence_intervals`: refactor — replace the monolithic `style`
  parameter with independent arguments for visual encoding and layout:
  `color_col`, `color_values`, `shape_col`, and `point_shapes` (for
  shape-based grouping), plus separator and reference-line controls
  (`show_separators`, `sep_linetype`, `sep_linewidth`, `sep_color`,
  `vline_xintercept`, `vline_linetype`, `vline_color`) and
  `dodge_width`. This makes styling explicit and composable and
  simplifies legend handling.

- `plot_confidence_intervals`: ensure `shape_col` is coerced to a factor
  with a stable, sorted level ordering; validate `point_shapes` length
  against the number of shape levels and provide clearer legend
  overrides when `color_col` and/or `shape_col` are used.

- `plot_2_categorical_vars`: added `inside_bar_text_bold` argument to
  allow inside-bar labels to be drawn in bold when requested;
  documentation and examples updated to demonstrate `yvar_text_colors`
  combined with the new bold-text option.

- `plot_2_categorical_vars`: updated examples

- All roxygen2 examples for plot functions now begin with
  `ggplot2::theme_set(theme_bw2())` to apply the package theme
  consistently across all example code blocks.

### Fixed

- `plot_pvalue_barplot`: fixed legend linetype to remove unwanted line
  rendering for fill-mapped bars by applying
  `override.aes = list(linetype = 0)` to the fill legend so legend keys
  display as solid/filled swatches.

- `plot_covariate_heatmap`: removed whitespace padding between covariate
  bars and plot borders by applying `expand = ggplot2::expansion(0)` to
  both applicable scales in vertical and horizontal layouts.

## statplot 0.5.0 - 2026-04-10

### Added

- `theme_bw2` and `theme_classic2`: commonly used themes

- `plot_confidence_intervals`: added `pvalue_plot_margin` argument to
  parameterize the p-value panel plot margin (points), default
  `c(5.5, 12, 5.5, 0)`. This prevents x-axis labels on the appended
  p-value barplot from being clipped when the panel is composed to the
  right using `patchwork`.

- `hallmark_pathway_categories`: new internal dataset mapping Hallmark
  pathway names (the `term` column, with the `HALLMARK_` prefix removed)
  to biological process categories as defined in Table 1 of Liberzon et
  al. (2015). The dataset includes a runtime validation step against the
  bundled `hallmark_t2g` data to ensure pathway names align with MSigDB.

- `plot_covariate_heatmap`: new function to draw vertical covariate
  strips (one strip per covariate). Supports categorical covariates
  (named color vectors) only.

- `plot_barplot_by_group`: new two-condition bar plot function for
  comparing a numeric outcome across groups. Supports
  `error_direction = c("both", "up")`, configurable `bar_width`,
  `bar_gap`, and `bar_padding`, optional facet layout via
  `facet`/`strip_position`, and custom bracket labels via `label_col`.

- `plot_pathways`: new `pathway_cats` and `pathway_cat_colors` arguments
  let users fill pathway nodes by biological process category. The
  accompanying `legend_pathway_fill_title` and
  `legend_pathway_fill_dot_size` arguments customise the category fill
  legend, while the gene effect-size colour scale remains independent.

### Changed

- `plot_dot_whiskers` has been renamed to `plot_confidence_intervals`.
  The function signature and behavior have been significantly enhanced:

  - **Parameter renames for clarity**: `x` → `effect_size`, `xmin` →
    `ci_low`, `xmax` → `ci_high`, `label_col` → `id`
  - **New parameters**:
    - `effect_size`, `ci_low`, `ci_high`, and `id` are now required
      arguments (previously optional with defaults)
    - `color_col`: optional column for coloring segments and points (can
      be group-based or id-based)
    - `color_values`: optional named character vector for custom colors
    - `combine_pvalue_method`: method for combining p-values when
      `group_col` is supplied (default `"fisher"`)
  - **Enhanced p-value panel logic**: When `group_col` is specified,
    p-values are now automatically combined across groups for each `id`
    using the specified method, eliminating the need for pre-computed
    combined p-values. When `group_col` is `NULL`, individual p-values
    are displayed directly.
  - **Improved styling**: Supports shape-based and color-based group
    distinction, with flexible color and shape customization options

- `plot_barplot_by_group`: changed `bracket_offset` default from `0.08`
  to `1.0` and updated the parameter documentation to clarify that it is
  now an absolute distance in data units (formerly a fraction of the y
  range).

- `plot_dotmap`: added a short example demonstrating `only_show_top_sig`
  (shows top N rows in the combined p-value barplot) and updated the
  `combine_pvalue_method` parameter documentation to reference
  `combine_pvalues` for method details.

- `combine_pvalues`: default `methods` changed from `'all'` to `'CMC'`;
  documentation and tests updated to reflect the new default.

- `plot_dotmap`: the default `combine_pvalue_method` is now `"fisher"`
  (was previously `"CMC"` when not supplied via
  [`match.arg()`](https://rdrr.io/r/base/match.arg.html)); documentation
  and examples updated to reflect the new default choice.

- `plot_pvalue_barplot`: improved legend behaviour — when a vertical
  significance line legend is requested
  (`vline = TRUE, vline_legend = TRUE`) the colour scale now stores an
  explicit named `values` vector so code and tests can programmatically
  find the named alpha entry; also the fill legend uses `override.aes`
  to remove line linetype in legend keys when showing p/q bars so legend
  keys render as solid/filled swatches.

- `plot_pvalue_barplot`: added `vline_legend` to optionally include or
  suppress the vertical significance line legend key.

- `plot_pathways`: default `legend_pathway_size_title` changed to
  `"Num. genes\n in pathway"` and default `legend_color_title` changed
  to `"Gene effect size"`.

### Fixed

- `plot_dotmap`:
  [`combine_pvalues()`](https://github.com/jarbet/statplot/reference/combine_pvalues.md)
  is now called with `methods = combine_pvalue_method` instead of
  subsetting the result by name. Previously,
  [`combine_pvalues()`](https://github.com/jarbet/statplot/reference/combine_pvalues.md)
  defaulted to computing only `"CMC"`, so requesting any other method
  (e.g. `"fisher"`) returned `NA`, causing the combined p-value barplot
  to draw no bars.

## statplot 0.4.0 - 2026-03-26

### Added

- `plot_data_avail_by_group`: tile plot showing availability (0/1) of
  data types across groups, with a black border, no whitespace padding,
  and optional bold axis labels.
- `plot_pathways`: new `legend_fixed_dot_size` argument (numeric vector)
  fixes the size-legend breaks and limits to user-supplied gene-count
  values so that multiple plots composed with `patchwork` share an
  identical visual size scale. Values outside the specified range are
  squished to the nearest extreme rather than dropped.

### Changed

- `plot_pathways`: the `fold_change` argument has been renamed to
  `effect_size`. Code using `fold_change = ...` must be updated.
- `plot_pathways`: default `effect_size_threshold` changed from `1.5` to
  `0` (show all genes by default).
- `plot_pathways`: out-of-bounds gene values are now squished (via
  [`scales::squish`](https://scales.r-lib.org/reference/oob.html))
  rather than censored to `NA` for all color scale paths (diverging,
  sequential, and in-place `colorkey_limits`), and for the size scale
  when `legend_fixed_dot_size` is set. This prevents genes outside
  `colorkey_limits` from rendering as grey.
- `plot_heatmap`: when `anno_colors` is supplied for a categorical
  covariate, all user-specified color levels now always appear in the
  annotation legend—including levels absent from the current data
  (e.g. when plotting a subset). To show only levels present in the
  data, omit the unwanted levels from the `anno_colors` named vector.
- `plot_heatmap`: added a new `merge_legends` argument (default
  `FALSE`). When `TRUE` the function:
  - deduplicates annotation legends whose color mappings are
    semantically equivalent (named vectors are compared after sorting by
    name;
    [`circlize::colorRamp2`](https://rdrr.io/pkg/circlize/man/colorRamp2.html)
    functions are compared by their breakpoints and colours), combining
    their titles (e.g. `"pvalue\nqvalue"`) and suppressing redundant
    legends;
  - forwards the flag to
    `ComplexHeatmap::draw(..., merge_legends = TRUE)` so heatmap and
    annotation legends are packed together. Unit tests covering the
    deduplication and semantic comparison behaviour were added.

### Fixed

- `plot_dotmap`: `custom_qvalues` passed via `...` now correctly drives
  the q-value bars in the combined p-value barplot. Previously the
  argument was stripped before being forwarded to
  [`plot_pvalue_barplot()`](https://github.com/jarbet/statplot/reference/plot_pvalue_barplot.md),
  causing the barplot to always display internally computed BH-adjusted
  q-values instead of the user-supplied ones. The supplied column is now
  joined from the input data into the combined-p data frame and
  forwarded as `custom_qvalues`; when not supplied, the BH fallback is
  used as before.

## statplot 0.3.0 - 2026-03-20

### Added

- `run_gsea`: wrapper around
  [`clusterProfiler::GSEA()`](https://rdrr.io/pkg/clusterProfiler/man/GSEA.html)
  for gene set enrichment analysis on a pre-ranked gene vector; returns
  results alongside the inputs needed by the pathway plotting functions
  below.
- `plot_pathways`: gene–pathway bipartite network (cnetplot) showing the
  top GSEA pathways and their constituent genes, with nodes colored by
  fold change.
- `plot_pathway_correlation_network`: gene–gene Pearson correlation
  network for a single pathway, with edges filtered by a correlation
  threshold and nodes colored by fold change and sized by degree (hub
  genes appear larger).
- Example datasets `ex_expr_pathway`, `ex_log2fc_pathway`, and
  `hallmark_t2g` bundled to support pathway analysis examples and
  vignettes.
- `plot_numeric_by_3plusgroups` for creating violin + boxplots of a
  numeric variable by a grouping factor, with optional effect size and
  pairwise Wilcoxon test letters.
- `plot_numeric_by_2groups` for creating violin + boxplots of a numeric
  variable by a grouping factor with exactly 2 levels

### Changed

- `plot_pathways`: several arguments renamed for clarity:
  - `fc_threshold` → `effect_size_threshold`
  - `fc_threshold_label` → `subtitle_effect_size_label`
  - `show_category` → `show_pathways`
  - `size_item` → `gene_node_size`
  - `size_edge` → `line_size`
  - `category_color` / `category_size` → `pathway_color` /
    `pathway_label_size`
  - `item_color` / `item_size` → `gene_color` / `gene_label_size`
- `plot_pathways`: new `max_genes_shown` argument adaptively raises
  `effect_size_threshold` so that at most `max_genes_shown` gene nodes
  are displayed; the chosen cutoff is reported in an auto-generated plot
  subtitle (subtitle is suppressed when `max_genes_shown` is `NULL`).
- `plot_pathways`: new `subtitle_effect_size_label` argument controls
  the effect-size label shown inside
  [`abs()`](https://rdrr.io/r/base/MathFun.html) in the subtitle
  (default `"effect size"`).
- `plot_pathways`: new `legend_pathway_size_title` (default
  `"Num. genes"`) and `legend_color_title` (default `"Effect size"`)
  arguments to customise legend titles for node size and color,
  respectively.
- `plot_pathways`: `legend_color_title` now accepts plotmath expressions
  via [`expression()`](https://rdrr.io/r/base/expression.html);
  validation and documentation updated.
- `plot_pathways`: new `colorkey_breaks` and `colorkey_limits` arguments
  to control the tick-mark values and range shown on the color legend.
- `plot_pathways`: new `color_low`, `color_mid`, and `color_high`
  arguments to customise the color scale. Supplying all three produces a
  3-color diverging scale; omitting `color_mid` produces a 2-color
  sequential scale; leaving all three `NULL` preserves the default
  cnetplot palette.
- `plot_pathways`: new `plot_margin` argument
  (`c(top, right, bottom, left)` in lines, default
  `c(0.5, 0.5, 0.5, 0.5)`) to control whitespace around the plot and
  prevent node labels from being clipped at the edges.
- `plot_2_categorical_vars`: new `inside_bar_stats` argument controls
  what is printed inside the stacked bars — `"pct"` (default,
  within-group percentage), `"n"` (count only), `"pct_and_n"`
  (percentage and count formatted as `pct% (n)`), or `"none"` (no
  labels).
- `plot_2_categorical_vars`: new `include_overall_bar` argument (default
  `FALSE`); when `TRUE`, a pooled bar showing the marginal distribution
  of `yvar` across all observations is prepended to the left of the
  per-group bars and separated by a vertical line. The bar respects
  `inside_bar_stats` and displays the total N label above it like all
  other bars. The bar label defaults to `"Overall"` and can be
  customised via the new `overall_label` argument.
- `plot_dotmap`: new `q` argument accepts an optional column name of
  per-cell q-values (e.g. FDR-adjusted p-values) to use for cell shading
  instead of raw p-values. When both `p` and `q` are supplied the
  combined p-value barplot (right panel) is still computed from `p`, so
  Fisher/CMC combination uses raw p-values while cells reflect adjusted
  values.
- `plot_pvalue_barplot`: `NA` p-values are now handled gracefully — rows
  with missing p-values are silently dropped rather than causing an
  error, and BH correction for q-values is applied only to the
  non-missing subset so adjusted values are not distorted.
- Use
  [`stats::reformulate()`](https://rdrr.io/r/stats/delete.response.html)
  with backticks when building formulas in numeric-by-group plotting
  functions to support non-syntactic column names (fixes issue with
  spaces/hyphens).

## statplot 0.2.0 - 2026-03-06

### Added

- `plot_dot_whiskers` for plotting effect sizes and confidence
  intervals, optionally by group and with pvalue barplot
- `plot_heatmap`
  - By default, white gridlines around cells
  - Add support for categorical heatmaps
  - Support for clustering categorical data
- `quarto_html_tabset_list`: convert a named list object to a tabset
  when knitting to HTML
- `format_pvalue`: function to format pvalues to display in plots
- `combine_pvalues` function to combine pvalues to produce a single
  overall pvalue
  - Updated methods for contemporary best practices
- `plot_pvalue_barplot`: horizontal barplot of pvalues
  - By default now shows both pvalues and qvalues stacked
- `plot_dotmap`: plot heatmap of effect sizes (dots) with cells shaded
  by pvalue
  - option to add combined pvalue barplot on the right
    - Changed default combo method to CMC as recommended by literature
  - option to show q-values for the combined pvalue barplot
  - 5 methods are supported when combining pvalues
  - show an x symbol if dot is missing

## statplot 0.1.0 - 2026-01-01

Setup first working draft.
