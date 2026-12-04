# Render a named list as a Quarto tabset

Print each element of a list under its own Markdown heading so that each
element becomes a tab in a Quarto HTML tabset. Typical use is printing a
named list of ggplot objects so each plot gets its own tab. Elements
that are themselves plain lists become nested tabsets (tabs within a
tab).

## Usage

``` r
quarto_html_tabset_list(
  list_obj,
  title = NULL,
  heading_level = 2,
  tabset_title = NULL,
  tabset_div = !is.null(tabset_title)
)
```

## Arguments

- list_obj:

  A list of printable R objects (e.g. ggplot objects). Must be named
  unless `title` is given. Elements that are plain lists (class exactly
  `"list"`) become nested tabsets; they must be named, and may
  themselves contain plain lists for deeper nesting. Elements made with
  [`tab_panel()`](https://github.com/jarbet/statplot/reference/tab_panel.md)
  combine Markdown text and objects in one tab.

- title:

  Optional character vector of tab titles, one per element of `list_obj`
  (including `NULL` elements). If `NULL`, `names(list_obj)` are used.

- heading_level:

  Integer from 1 to 6: Markdown heading level used for each tab title.
  Default `2` (`##`). Must be at least 2 when `tabset_title` is given.

- tabset_title:

  Optional single string. If given, a heading of level
  `heading_level - 1` with this text is written above the tabset, and
  the tabs are wrapped in a `::: {.panel-tabset}` div.

- tabset_div:

  Logical: wrap the top-level tabs in a `::: {.panel-tabset}` fenced
  div? Defaults to `TRUE` when `tabset_title` is given and `FALSE`
  otherwise. Set to `FALSE` only when the chunk is already inside a
  `::: {.panel-tabset}` div written in the document.

## Value

The input list, returned invisibly. Called for its side effect of
writing Markdown and printing each element.

## Details

The function writes raw Markdown, so it must be called from a code chunk
with `#| results: asis`. Without it, the headings are printed as code
output and no tabs are created (a warning is given when this is detected
during knitting).

Do not give the chunk a label starting with `fig-` (e.g.
`#| label: fig-plots`): Quarto then treats the chunk's output as one
cross-referenced figure, moves all plots below the tabset and leaves
every tab empty. Use a label without the `fig-` prefix (a warning is
given when this is detected during knitting).

Quarto only creates tabs from headings inside a fenced div
(`::: {.panel-tabset}`); the R Markdown style heading attribute
(`## Title {.panel-tabset}`) does **not** create tabs in Quarto (checked
with Quarto 1.9). Quarto just copies the `panel-tabset` class onto that
heading and its section, so the HTML mentions `panel-tabset` without
having tabs. Combining the heading attribute with `tabset_div = TRUE`
gives a single working tabset (from the div), so the attribute is
harmless but does nothing and can be dropped. There are two ways to get
a working tabset:

- Let the function write the container: set `tabset_div = TRUE`, or give
  a `tabset_title` (which also writes a heading of level
  `heading_level - 1` above the tabset).

- Write the container yourself: put the chunk between
  `::: {.panel-tabset}` and `:::` lines in the document and leave
  `tabset_div = FALSE` (the default, which matches the behaviour of
  earlier versions).

Inside a fenced div, Quarto makes a tab from every heading at the level
of the first heading in the div, so tabs work under a section of any
level and inside another tabset (nested tabsets). `heading_level` only
changes how the tab headings appear in the document outline (e.g. a
table of contents); use a level deeper than the surrounding section
(e.g. 3 under a `##` section).

**Nested tabsets.** An element that is a plain list (class exactly
`"list"`) becomes a nested tabset: its tab heading is written at
`heading_level`, followed by an inner `::: {.panel-tabset}` div whose
tabs are the element's own elements, with headings at
`heading_level + 1` (and so on for deeper nesting). Inner tabsets are
always wrapped in their own div, whatever `tabset_div` is. Lists can mix
nested lists and plots. Any other object, including ggplot objects, data
frames, gt and flextable tables and htmlwidgets (which are built on
lists but have their own class), is printed in its tab. `title` only
applies to the top level; nested lists must be named, and their names
are used as tab titles. The deepest tab headings must be at level 6 or
less.

**Text in tabs.** To show Markdown text (e.g. a bullet list) in a tab,
together with a plot or on its own, wrap the tab's content in
[`tab_panel()`](https://github.com/jarbet/statplot/reference/tab_panel.md):
e.g. `list(A = tab_panel("- point 1\n- point 2", p1))`. Its items are
shown in order: text is written as Markdown and other objects are
printed. A plain string that is not inside
[`tab_panel()`](https://github.com/jarbet/statplot/reference/tab_panel.md)
is printed like any other object (e.g. `[1] "text"`).

Elements that are `NULL` are skipped at every level, and a nested list
whose elements are all `NULL` gives no tab. In non-HTML formats (e.g.
PDF, Word) Quarto does not draw tabs; each element is shown in turn
under its heading.

## See also

[`tab_panel()`](https://github.com/jarbet/statplot/reference/tab_panel.md)
to add Markdown text to a tab.

## Examples

``` r
# Use these in a Quarto chunk with `#| results: asis`. Run in the R
# console, they print the Markdown and draw the plots.
library(ggplot2)
p_wt <- ggplot(mtcars, aes(mpg, wt)) + geom_point()
p_hp <- ggplot(mtcars, aes(mpg, hp)) + geom_point()

# One tab per plot, under a "Plots" heading (level 2 heading, level 3 tabs)
quarto_html_tabset_list(
  list(Weight = p_wt, Horsepower = p_hp),
  heading_level = 3,
  tabset_title = "Plots"
)
#> 
#> 
#> ## Plots
#> 
#> 
#> ::: {.panel-tabset}
#> 
#> ### Weight
#> 

#> 
#> 
#> ### Horsepower
#> 

#> 
#> 
#> :::
#> 

# Nested lists give nested tabsets: outer tabs "Weight" and "Horsepower",
# each with inner "Linear" and "Log" tabs
quarto_html_tabset_list(
  list(
    Weight = list(Linear = p_wt, Log = p_wt + scale_y_log10()),
    Horsepower = list(Linear = p_hp, Log = p_hp + scale_y_log10())
  ),
  heading_level = 3,
  tabset_div = TRUE
)
#> 
#> 
#> ::: {.panel-tabset}
#> 
#> ### Weight
#> 
#> 
#> 
#> ::: {.panel-tabset}
#> 
#> #### Linear
#> 

#> 
#> 
#> #### Log
#> 

#> 
#> 
#> :::
#> 
#> 
#> ### Horsepower
#> 
#> 
#> 
#> ::: {.panel-tabset}
#> 
#> #### Linear
#> 

#> 
#> 
#> #### Log
#> 

#> 
#> 
#> :::
#> 
#> 
#> :::
#> 

# Add a bullet point list to a tab with tab_panel(), which shows several
# items in one tab, in the order given
quarto_html_tabset_list(
  list(
    # Tab "Weight": a bullet list, then the plot below it
    Weight = tab_panel(
      # Text is written as Markdown, so "- " starts a bullet; consecutive
      # strings form one bullet list
      "- Heavier cars use more fuel",
      "- One point per car (n = 32)",
      # Anything that isn't text (here a ggplot) is printed, so the plot
      # appears below the bullets. Put it first to show the plot above.
      p_wt
    ),
    # Tab "Horsepower": just the plot (no tab_panel() needed)
    Horsepower = p_hp
  ),
  heading_level = 3,
  tabset_div = TRUE
)
#> 
#> 
#> ::: {.panel-tabset}
#> 
#> ### Weight
#> 
#> 
#> - Heavier cars use more fuel
#> - One point per car (n = 32)
#> 

#> 
#> 
#> ### Horsepower
#> 

#> 
#> 
#> :::
#> 
```
