#' Render a named list as a Quarto tabset
#'
#' Print each element of a list under its own Markdown heading so that each
#' element becomes a tab in a Quarto HTML tabset. Typical use is printing a
#' named list of ggplot objects so each plot gets its own tab.
#'
#' The function writes raw Markdown, so it must be called from a code chunk
#' with `#| results: asis`. Without it, the headings are printed as code
#' output and no tabs are created (a warning is given when this is detected
#' during knitting).
#'
#' Quarto only creates tabs from headings inside a fenced div
#' (`::: {.panel-tabset}`); the R Markdown style heading attribute
#' (`## Title {.panel-tabset}`) does **not** create tabs in Quarto. There are
#' two ways to get a working tabset:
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
#' Elements that are `NULL` are skipped. In non-HTML formats (e.g. PDF, Word)
#' Quarto does not draw tabs; each element is shown in turn under its heading.
#'
#' @param list_obj A list of printable R objects (e.g. ggplot objects). Must be
#'   named unless `title` is given.
#' @param title Optional character vector of tab titles, one per element of
#'   `list_obj` (including `NULL` elements). If `NULL`, `names(list_obj)` are
#'   used.
#' @param heading_level Integer from 1 to 6: Markdown heading level used for
#'   each tab title. Default `2` (`##`). Must be at least 2 when `tabset_title`
#'   is given.
#' @param tabset_title Optional single string. If given, a heading of level
#'   `heading_level - 1` with this text is written above the tabset, and the
#'   tabs are wrapped in a `::: {.panel-tabset}` div.
#' @param tabset_div Logical: wrap the tabs in a `::: {.panel-tabset}` fenced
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
    keep <- !vapply(list_obj, is.null, logical(1))
    bad_title <- is.na(title) | !nzchar(trimws(title)) | grepl("[\r\n]", title)
    if (any(keep & bad_title)) {
        stop(
            "Tab titles (`title` or `names(list_obj)`) must be non-missing, ",
            "non-empty and on a single line; problem at position(s) ",
            paste(which(keep & bad_title), collapse = ", "),
            call. = FALSE
        )
    }

    if (!any(keep)) {
        return(invisible(list_obj))
    }

    if (
        isTRUE(getOption("knitr.in.progress")) &&
            !identical(knitr::opts_current$get("results"), "asis")
    ) {
        warning(
            "quarto_html_tabset_list() must be called from a chunk with ",
            "`#| results: asis`; otherwise no tabs are created.",
            call. = FALSE
        )
    }

    if (!is.null(tabset_title)) {
        cat(
            "\n\n", strrep("#", heading_level - 1), " ", tabset_title, "\n",
            sep = ""
        )
    }
    if (tabset_div) {
        cat("\n\n::: {.panel-tabset}\n")
    }
    hashes <- strrep("#", heading_level)
    for (i in which(keep)) {
        cat("\n", hashes, " ", title[i], "\n\n", sep = "")
        print(list_obj[[i]])
        cat("\n")
    }
    if (tabset_div) {
        cat("\n:::\n\n")
    }
    invisible(list_obj)
}
