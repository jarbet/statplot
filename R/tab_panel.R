#' Combine Markdown text and objects in one Quarto tab
#'
#' Bundle several items so that [quarto_html_tabset_list()] shows them
#' together, in order, in a single tab. Use it to put Markdown text (e.g. a
#' bullet list or a short note) above or below a plot.
#'
#' How each item is written:
#'
#' * Character vectors (including [knitr::asis_output()] objects) are written
#'   as Markdown, one element per line. Consecutive text items are joined into
#'   one block, so `tab_panel("- one", "- two")`,
#'   `tab_panel(c("- one", "- two"))` and `tab_panel("- one\n- two")` all give
#'   the same bullet list. Use an empty string `""` for a blank line, e.g.
#'   between a sentence and the list that follows it.
#' * Plain lists (class exactly `"list"`) become a nested tabset inside the
#'   tab, as in [quarto_html_tabset_list()]; they must be named.
#' * `NULL` items are skipped.
#' * Anything else (ggplot objects, tables, ...) is printed.
#'
#' Avoid Markdown headings in the text at or above the level of the tab
#' headings: Quarto would treat them as new tabs. Use bold text or a deeper
#' heading level instead.
#'
#' @param ... Items to show in the tab, in order: character vectors of
#'   Markdown text, printable objects (e.g. ggplot objects), named plain lists
#'   (for a nested tabset) or `NULL`.
#' @return An object of class `statplot_tab_panel` (a list of the items), to
#'   be used as an element of the list given to [quarto_html_tabset_list()].
#' @examples
#' # A bullet point list above a printed object. Each string is one line of
#' # Markdown; "- " starts a bullet.
#' quarto_html_tabset_list(
#'   list(
#'     MPG = tab_panel(
#'       "- Miles per gallon",
#'       "- 32 cars",
#'       summary(mtcars$mpg)
#'     ),
#'     Weight = tab_panel(
#'       "**Weight** (1000 lbs):",
#'       "",
#'       "- Lightest: 1.5",
#'       "- Heaviest: 5.4"
#'     )
#'   ),
#'   heading_level = 3,
#'   tabset_div = TRUE
#' )
#'
#' # The same bullets as one string, with "\n" between lines:
#' quarto_html_tabset_list(
#'   list(MPG = tab_panel("- Miles per gallon\n- 32 cars", summary(mtcars$mpg)))
#' )
#'
#' \dontrun{
#' # In a Quarto chunk with `#| results: asis`: bullet points above a plot in
#' # one tab, and a note below the plot in another.
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(mpg, wt)) + geom_point()
#' quarto_html_tabset_list(
#'   list(
#'     Linear = tab_panel(
#'       "- Linear scale",
#'       "- One point per car (n = 32)",
#'       p
#'     ),
#'     Log = tab_panel(p + scale_y_log10(), "Points above 4 are outliers.")
#'   ),
#'   heading_level = 3,
#'   tabset_div = TRUE
#' )
#' }
#' @seealso [quarto_html_tabset_list()]
#' @export
tab_panel <- function(...) {
    items <- list(...)
    is_text <- vapply(items, is.character, logical(1))
    text_has_na <- vapply(
        items[is_text],
        function(x) anyNA(x),
        logical(1)
    )
    stopifnot(
        "`tab_panel()` needs at least one item" = length(items) > 0,
        "Text items in `tab_panel()` must not contain NA" = !any(text_has_na)
    )
    structure(items, class = "statplot_tab_panel")
}
