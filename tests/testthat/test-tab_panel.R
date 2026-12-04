# Non-blank lines of the Markdown written, as a character vector.
panel_lines <- function(...) {
    out <- utils::capture.output(quarto_html_tabset_list(...))
    out[nzchar(out)]
}

test_that("tab_panel() returns its items with a class", {
    x <- tab_panel("text", 1, NULL)
    expect_s3_class(x, "statplot_tab_panel")
    expect_identical(unclass(x), list("text", 1, NULL))
})

test_that("tab_panel() checks its items", {
    expect_error(tab_panel(), "at least one item")
    expect_error(tab_panel("a", c("b", NA)), "must not contain NA")
})

test_that("text is written as Markdown and other objects are printed", {
    x <- list(
        A = tab_panel("- one\n- two", 42),
        B = tab_panel(42, c("**Note**", "", "- x"))
    )
    expect_identical(
        panel_lines(x, heading_level = 3, tabset_div = TRUE),
        c(
            "::: {.panel-tabset}",
            "### A",
            "- one",
            "- two",
            "[1] 42",
            "### B",
            "[1] 42",
            "**Note**",
            "- x",
            ":::"
        )
    )
})

test_that("consecutive text items form one Markdown block", {
    out <- utils::capture.output(
        quarto_html_tabset_list(
            list(A = tab_panel("Intro:", "", "- one", c("- two", "- three"), 1, "- after"))
        )
    )
    # Lines of one block are not separated by blank lines
    expect_identical(
        out,
        c(
            "", "## A", "",
            "", "Intro:", "", "- one", "- two", "- three", "",
            "[1] 1", "",
            "", "- after", ""
        )
    )
})

test_that("separate, vector and one-string bullets give the same Markdown", {
    md <- function(panel) utils::capture.output(quarto_html_tabset_list(list(A = panel)))
    expected <- md(tab_panel("- one\n- two"))
    expect_identical(md(tab_panel("- one", "- two")), expected)
    expect_identical(md(tab_panel(c("- one", "- two"))), expected)
    expect_identical(md(tab_panel("- one", NULL, "- two")), expected)
})

test_that("knitr::asis_output() text is written as Markdown", {
    expect_identical(
        panel_lines(list(A = tab_panel(knitr::asis_output("*hi*")))),
        c("## A", "*hi*")
    )
})

test_that("tab_panel() works inside nested lists and can hold a nested tabset", {
    x <- list(
        Outer = list(Inner = tab_panel("Inner text", 1)),
        WithTabs = tab_panel("Intro", list(T1 = 2, T2 = 3))
    )
    expect_identical(
        panel_lines(x, heading_level = 3, tabset_div = TRUE),
        c(
            "::: {.panel-tabset}",
            "### Outer",
            "::: {.panel-tabset}",
            "#### Inner",
            "Inner text",
            "[1] 1",
            ":::",
            "### WithTabs",
            "Intro",
            "::: {.panel-tabset}",
            "#### T1",
            "[1] 2",
            "#### T2",
            "[1] 3",
            ":::",
            ":::"
        )
    )
})

test_that("NULL items are skipped and an all-NULL panel gives no tab", {
    x <- list(A = tab_panel(NULL, "text", NULL), B = tab_panel(NULL))
    expect_identical(panel_lines(x), c("## A", "text"))
    expect_identical(
        utils::capture.output(
            quarto_html_tabset_list(list(B = tab_panel(NULL)), tabset_div = TRUE)
        ),
        character(0)
    )
})

test_that("nested lists inside tab_panel() are checked", {
    expect_error(
        quarto_html_tabset_list(list(A = tab_panel("t", list(1, 2)))),
        'Nested list `list_obj[["A"]][[2]]` has no names',
        fixed = TRUE
    )
    # Nesting inside a panel counts towards the heading-level limit
    x <- list(A = tab_panel("t", list(B = list(C = 1))))
    expect_error(
        quarto_html_tabset_list(x, heading_level = 5),
        "heading level 7"
    )
    expect_length(
        grep("^###### C$", panel_lines(x, heading_level = 4)),
        1
    )
})
