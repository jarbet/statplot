#' Render a named list as a Quarto tabset
#'
#' Print each element of a list under its own Markdown heading so that each
#' element becomes a tab in a Quarto HTML tabset. Typical use is printing a
#' named list of ggplot objects so each plot gets its own tab. Elements that
#' are themselves plain lists become nested tabsets (tabs within a tab).
#'
#' The function writes raw Markdown, so it must be called from a code chunk
#' with `#| results: asis`. Without it, the headings are printed as code
#' output and no tabs are created (a warning is given when this is detected
#' during knitting).
#'
#' Do not give the chunk a label starting with `fig-` (e.g.
#' `#| label: fig-plots`): Quarto then treats the chunk's output as one
#' cross-referenced figure, moves all plots below the tabset and leaves every
#' tab empty. Use a label without the `fig-` prefix (a warning is given when
#' this is detected during knitting).
#'
#' Quarto only creates tabs from headings inside a fenced div
#' (`::: {.panel-tabset}`); the R Markdown style heading attribute
#' (`## Title {.panel-tabset}`) does **not** create tabs in Quarto (checked
#' with Quarto 1.9). Quarto just copies the `panel-tabset` class onto that
#' heading and its section, so the HTML mentions `panel-tabset` without having
#' tabs. Combining the heading attribute with `tabset_div = TRUE` gives a
#' single working tabset (from the div), so the attribute is harmless but
#' does nothing and can be dropped. There are two ways to get a working
#' tabset:
#'
#' * Let the function write the container: set `tabset_div = TRUE`, or give a
#'   `tabset_title` (which also writes a heading of level `heading_level - 1`
#'   above the tabset).
#' * Write the container yourself: put the chunk between `::: {.panel-tabset}`
#'   and `:::` lines in the document and leave `tabset_div = FALSE` (the
#'   default, which matches the behaviour of earlier versions).
#'
#' Inside a fenced div, Quarto makes a tab from every heading at the level of
#' the first heading in the div, so tabs work under a section of any level and
#' inside another tabset (nested tabsets). `heading_level` only changes how the
#' tab headings appear in the document outline (e.g. a table of contents); use
#' a level deeper than the surrounding section (e.g. 3 under a `##` section).
#'
#' **Nested tabsets.** An element that is a plain list (class exactly
#' `"list"`) becomes a nested tabset: its tab heading is written at
#' `heading_level`, followed by an inner `::: {.panel-tabset}` div whose tabs
#' are the element's own elements, with headings at `heading_level + 1` (and
#' so on for deeper nesting). Inner tabsets are always wrapped in their own
#' div, whatever `tabset_div` is. Lists can mix nested lists and plots. Any
#' other object, including ggplot objects, data frames, gt and flextable
#' tables and htmlwidgets (which are built on lists but have their own
#' class), is printed in its tab. `title` only applies to the top level;
#' nested lists must be named, and their names are used as tab titles. The
#' deepest tab headings must be at level 6 or less.
#'
#' **Text in tabs.** To show Markdown text (e.g. a bullet list) in a tab,
#' together with a plot or on its own, wrap the tab's content in
#' [tab_panel()]: e.g. `list(A = tab_panel("- point 1\n- point 2", p1))`.
#' Its items are shown in order: text is written as Markdown and other objects
#' are printed. A plain string that is not inside `tab_panel()` is printed
#' like any other object (e.g. `[1] "text"`).
#'
#' Elements that are `NULL` are skipped at every level, and a nested list
#' whose elements are all `NULL` gives no tab. In non-HTML formats (e.g. PDF, Word)
#' Quarto does not draw tabs; each element is shown in turn under its heading.
#'
#' @param list_obj A list of printable R objects (e.g. ggplot objects). Must be
#'   named unless `title` is given. Elements that are plain lists (class
#'   exactly `"list"`) become nested tabsets; they must be named, and may
#'   themselves contain plain lists for deeper nesting.
#'   Elements made with [tab_panel()] combine Markdown text and objects in
#'   one tab.
#' @param title Optional character vector of tab titles, one per element of
#'   `list_obj` (including `NULL` elements). If `NULL`, `names(list_obj)` are
#'   used.
#' @param heading_level Integer from 1 to 6: Markdown heading level used for
#'   each tab title. Default `2` (`##`). Must be at least 2 when `tabset_title`
#'   is given.
#' @param tabset_title Optional single string. If given, a heading of level
#'   `heading_level - 1` with this text is written above the tabset, and the
#'   tabs are wrapped in a `::: {.panel-tabset}` div.
#' @param tabset_div Logical: wrap the top-level tabs in a
#'   `::: {.panel-tabset}` fenced
#'   div? Defaults to `TRUE` when `tabset_title` is given and `FALSE`
#'   otherwise. Set to `FALSE` only when the chunk is already inside a
#'   `::: {.panel-tabset}` div written in the document.
#' @return The input list, returned invisibly. Called for its side effect of
#'   writing Markdown and printing each element.
#' @examples
#' library(ggplot2)
#' plots <- list(
#'   One = ggplot(mtcars, aes(mpg, wt)) + geom_point(),
#'   Two = ggplot(mtcars, aes(hp, qsec)) + geom_point()
#' )
#'
#' # In a Quarto chunk with `#| results: asis`, this makes a "Plots" heading
#' # (level 2) followed by a tabset with one tab (level 3) per plot:
#' \dontrun{
#' quarto_html_tabset_list(plots, heading_level = 3, tabset_title = "Plots")
#' }
#'
#' # Markdown written (plots replaced by text here):
#' quarto_html_tabset_list(
#'   list(One = "plot 1", Two = "plot 2"),
#'   heading_level = 3,
#'   tabset_title = "Plots"
#' )
#'
#' # Nested lists give nested tabsets: an outer tab per part, each holding
#' # inner "Linear" and "Log" tabs.
#' \dontrun{
#' nested_plots <- list(
#'   "Part 1" = list(Linear = plots$One, Log = plots$One + scale_y_log10()),
#'   "Part 2" = list(Linear = plots$Two, Log = plots$Two + scale_y_log10())
#' )
#' quarto_html_tabset_list(nested_plots, heading_level = 3, tabset_div = TRUE)
#' }
#'
#' # Markdown written for a nested list (plots replaced by text):
#' quarto_html_tabset_list(
#'   list(
#'     "Part 1" = list(Linear = "plot 1", Log = "plot 1 (log)"),
#'     "Part 2" = list(Linear = "plot 2", Log = "plot 2 (log)")
#'   ),
#'   heading_level = 3,
#'   tabset_div = TRUE
#' )
#'
#' # Add a bullet point list to a tab with tab_panel(). tab_panel() bundles
#' # several items into one tab and shows them in the order given.
#' \dontrun{
#' quarto_html_tabset_list(
#'   list(
#'     # Tab "One": a bullet list, then the plot below it
#'     One = tab_panel(
#'       # Text items are written as Markdown, so "- " starts a bullet.
#'       # Consecutive text items are joined line by line, so these two
#'       # strings form one bullet list with two points.
#'       "- Fuel economy (mpg) vs weight",
#'       "- Heavier cars use more fuel",
#'       # Anything that isn't text (here a ggplot) is printed, so the plot
#'       # appears below the bullets. Put it first to show the plot above.
#'       plots$One
#'     ),
#'     # Tab "Two": just the plot, with no text (no tab_panel() needed)
#'     Two = plots$Two
#'   ),
#'   heading_level = 3,
#'   tabset_div = TRUE
#' )
#' }
#'
#' # Markdown written for a tab with a bullet point list (a printed summary
#' # stands in for the plot):
#' quarto_html_tabset_list(
#'   list(
#'     MPG = tab_panel(
#'       "- Miles per gallon",
#'       "- 32 cars",
#'       summary(mtcars$mpg)
#'     )
#'   ),
#'   heading_level = 3,
#'   tabset_div = TRUE
#' )
#' @seealso [tab_panel()] to add Markdown text to a tab.
#' @export
quarto_html_tabset_list <- function(
    list_obj,
    title = NULL,
    heading_level = 2,
    tabset_title = NULL,
    tabset_div = !is.null(tabset_title)
) {
    is_string <- function(x) {
        is.character(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))
    }
    stopifnot(
        "`list_obj` must be a list (not a data frame)" =
            is.list(list_obj) && !is.data.frame(list_obj),
        "`heading_level` must be a single whole number from 1 to 6" =
            is.numeric(heading_level) && length(heading_level) == 1 &&
                !is.na(heading_level) && heading_level %in% 1:6,
        "`tabset_title` must be NULL or a single non-empty string" =
            is.null(tabset_title) || is_string(tabset_title),
        "`tabset_div` must be TRUE or FALSE" =
            is.logical(tabset_div) && length(tabset_div) == 1 &&
                !is.na(tabset_div),
        "`tabset_div` must be TRUE when `tabset_title` is given" =
            is.null(tabset_title) || tabset_div,
        "`heading_level` must be at least 2 when `tabset_title` is given" =
            is.null(tabset_title) || heading_level >= 2
    )

    if (is.null(title)) {
        title <- names(list_obj)
        if (length(list_obj) > 0 && is.null(title)) {
            stop(
                "`list_obj` has no names: name its elements or supply `title`",
                call. = FALSE
            )
        }
    }
    stopifnot(
        "`title` must be a character vector" =
            is.null(title) || is.character(title),
        "`title` must have one entry per element of `list_obj`" =
            length(title) == length(list_obj)
    )
    keep <- vapply(list_obj, tabset_has_content, logical(1))
    bad_title <- keep & tabset_bad_title(title)
    if (any(bad_title)) {
        stop(
            "Tab titles (`title` or `names(list_obj)`) must be non-missing, ",
            "non-empty and on a single line; problem at position(s) ",
            paste(which(bad_title), collapse = ", "),
            call. = FALSE
        )
    }

    if (!any(keep)) {
        return(invisible(list_obj))
    }

    # Check the whole tree before writing anything, so that an error never
    # leaves half-written Markdown (e.g. an unclosed `:::` fence) behind.
    tabset_check_nested(
        list_obj = list_obj[keep],
        labels = title[keep],
        path = "list_obj"
    )
    depth <- 1L + max(vapply(list_obj[keep], tabset_depth, integer(1)))
    deepest_level <- heading_level + depth - 1
    if (deepest_level > 6) {
        stop(
            "`list_obj` has ", depth, " levels of tabs, so with ",
            "`heading_level = ", heading_level, "` the innermost tabs would ",
            "need heading level ", deepest_level, ", but Markdown headings ",
            "only go to level 6. Use a smaller `heading_level` (at most ",
            7 - depth, ") or less nesting.",
            call. = FALSE
        )
    }

    if (isTRUE(getOption("knitr.in.progress"))) {
        if (!identical(knitr::opts_current$get("results"), "asis")) {
            warning(
                "quarto_html_tabset_list() must be called from a chunk with ",
                "`#| results: asis`; otherwise no tabs are created.",
                call. = FALSE
            )
        }
        label <- knitr::opts_current$get("label")
        if (is.character(label) && length(label) == 1 &&
            startsWith(label, "fig-")) {
            warning(
                "The chunk label '", label, "' starts with `fig-`, so Quarto ",
                "treats the chunk as one figure and moves all plots out of ",
                "the tabs, leaving them empty. Rename the label without the ",
                "`fig-` prefix.",
                call. = FALSE
            )
        }
    }

    if (!is.null(tabset_title)) {
        cat(
            "\n\n", strrep("#", heading_level - 1), " ", tabset_title, "\n",
            sep = ""
        )
    }
    tabset_write(
        list_obj = list_obj,
        titles = title,
        heading_level = heading_level,
        tabset_div = tabset_div
    )
    invisible(list_obj)
}

# Internal helpers --------------------------------------------------------

#' Is `x` a nested tabset (a plain list)?
#'
#' Only objects of class exactly `"list"` are nested. Classed objects built
#' on lists (ggplot objects, data frames, gt and flextable tables,
#' htmlwidgets, `tab_panel()` objects) are not.
#' @noRd
tabset_is_nested <- function(x) {
    identical(class(x), "list")
}

#' Is `x` a `tab_panel()`?
#' @noRd
tabset_is_panel <- function(x) {
    inherits(x, "statplot_tab_panel")
}

#' Does `x` produce a tab? `NULL` does not, nor does a nested list or
#' `tab_panel()` whose items (at any depth) are all `NULL`.
#' @noRd
tabset_has_content <- function(x) {
    if (tabset_is_nested(x) || tabset_is_panel(x)) {
        any(vapply(x, tabset_has_content, logical(1)))
    } else {
        !is.null(x)
    }
}

#' Number of tabset levels below `x` (0 for content that is printed). A
#' `tab_panel()` adds no level itself, but nested lists inside it do.
#' @noRd
tabset_depth <- function(x) {
    if (!tabset_has_content(x)) {
        return(0L)
    }
    if (tabset_is_panel(x)) {
        keep <- vapply(x, tabset_has_content, logical(1))
        return(max(vapply(unclass(x)[keep], tabset_depth, integer(1))))
    }
    if (!tabset_is_nested(x)) {
        return(0L)
    }
    keep <- vapply(x, tabset_has_content, logical(1))
    1L + max(vapply(x[keep], tabset_depth, integer(1)))
}

#' Which titles are unusable (missing, blank or more than one line)?
#' @noRd
tabset_bad_title <- function(title) {
    is.na(title) | !nzchar(trimws(title)) | grepl("[\r\n]", title)
}

#' Check every element of the top-level list that produces a tab.
#' `list_obj` holds only such elements and `labels` their tab titles, used to
#' say where a problem is.
#' @noRd
tabset_check_nested <- function(list_obj, labels, path) {
    for (i in seq_along(list_obj)) {
        tabset_check_element(
            el = list_obj[[i]],
            path = sprintf("%s[[%s]]", path, deparse(labels[i]))
        )
    }
    invisible(NULL)
}

#' Check that every nested list inside `el` (at any depth, including inside
#' `tab_panel()` objects) that produces tabs is named with usable titles.
#' @noRd
tabset_check_element <- function(el, path) {
    if (tabset_is_panel(el)) {
        items <- unclass(el)
        for (j in seq_along(items)) {
            tabset_check_element(
                el = items[[j]],
                path = sprintf("%s[[%d]]", path, j)
            )
        }
        return(invisible(NULL))
    }
    if (!tabset_is_nested(el) || !tabset_has_content(el)) {
        return(invisible(NULL))
    }
    keep <- vapply(el, tabset_has_content, logical(1))
    nms <- names(el)
    if (is.null(nms)) {
        stop(
            "Nested list `", path, "` has no names: name its ",
            "elements (nested tabs are titled by element names)",
            call. = FALSE
        )
    }
    bad <- keep & tabset_bad_title(nms)
    if (any(bad)) {
        stop(
            "Names of nested list `", path, "` must be non-missing, ",
            "non-empty and on a single line; problem at position(s) ",
            paste(which(bad), collapse = ", "),
            call. = FALSE
        )
    }
    tabset_check_nested(
        list_obj = el[keep],
        labels = nms[keep],
        path = path
    )
}

#' Write the tabs for one level, recursing into nested lists. Inner tabsets
#' are always wrapped in their own `::: {.panel-tabset}` div. Arguments are
#' checked by `quarto_html_tabset_list()`.
#' @noRd
tabset_write <- function(list_obj, titles, heading_level, tabset_div) {
    if (tabset_div) {
        cat("\n\n::: {.panel-tabset}\n")
    }
    hashes <- strrep("#", heading_level)
    for (i in which(vapply(list_obj, tabset_has_content, logical(1)))) {
        cat("\n", hashes, " ", titles[i], "\n\n", sep = "")
        tabset_write_content(
            el = list_obj[[i]],
            heading_level = heading_level
        )
    }
    if (tabset_div) {
        cat("\n:::\n\n")
    }
    invisible(NULL)
}

#' Write the content of one tab whose heading is at `heading_level`.
#' @noRd
tabset_write_content <- function(el, heading_level) {
    if (tabset_is_nested(el)) {
        tabset_write(
            list_obj = el,
            titles = names(el),
            heading_level = heading_level + 1,
            tabset_div = TRUE
        )
    } else if (tabset_is_panel(el)) {
        # Consecutive text items are joined line by line into one Markdown
        # block, so that e.g. separate "- " items form a single bullet list.
        text <- character(0)
        flush_text <- function() {
            if (length(text) > 0) {
                cat("\n", paste(text, collapse = "\n"), "\n\n", sep = "")
            }
            text <<- character(0)
        }
        for (item in unclass(el)) {
            if (!tabset_has_content(item)) {
                next
            }
            if (is.character(item)) {
                text <- c(text, item)
            } else {
                flush_text()
                tabset_write_content(
                    el = item,
                    heading_level = heading_level
                )
            }
        }
        flush_text()
    } else {
        print(el)
        cat("\n")
    }
    invisible(NULL)
}
