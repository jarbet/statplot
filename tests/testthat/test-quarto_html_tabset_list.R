# Non-blank lines of the Markdown written, without printed objects.
tabset_lines <- function(...) {
    out <- utils::capture.output(quarto_html_tabset_list(...))
    out[nzchar(out) & !startsWith(out, "[1]")]
}

objs <- list(A = "plot a", B = "plot b")

# Implementation before `heading_level`, `tabset_title` and `tabset_div` were
# added, kept to check backward compatibility.
legacy_tabset_list <- function(list_obj, title = NULL) {
    if (is.null(title)) {
        title <- names(list_obj)
    }
    for (i in seq_along(list_obj)) {
        p <- list_obj[[i]]
        if (is.null(p)) {
            next
        }
        nm <- title[i]
        cat("\n", sprintf("## %s", nm), "\n\n", sep = "")
        print(p)
        cat("\n")
    }
    invisible(list_obj)
}

test_that("default output matches earlier versions (## headings, no div)", {
    with_null <- list(A = "plot a", B = NULL, C = "plot c")
    with_null["B"] <- list(NULL)
    for (x in list(objs, with_null)) {
        expect_identical(
            utils::capture.output(quarto_html_tabset_list(x)),
            utils::capture.output(legacy_tabset_list(x))
        )
    }
    expect_identical(
        utils::capture.output(quarto_html_tabset_list(objs, c("x", "y"))),
        utils::capture.output(legacy_tabset_list(objs, c("x", "y")))
    )
})

test_that("the input list is returned invisibly", {
    utils::capture.output(res <- withVisible(quarto_html_tabset_list(objs)))
    expect_identical(res$value, objs)
    expect_false(res$visible)
})

test_that("heading_level sets the tab heading level", {
    expect_identical(tabset_lines(objs, heading_level = 3), c("### A", "### B"))
    expect_identical(tabset_lines(objs, heading_level = 1), c("# A", "# B"))
    expect_identical(
        tabset_lines(objs, heading_level = 6),
        c("###### A", "###### B")
    )
})

test_that("tabset_div wraps the tabs in a panel-tabset fenced div", {
    expect_identical(
        tabset_lines(objs, heading_level = 3, tabset_div = TRUE),
        c("::: {.panel-tabset}", "### A", "### B", ":::")
    )
})

test_that("tabset_title adds a parent heading and the tabset div", {
    expect_identical(
        tabset_lines(objs, heading_level = 3, tabset_title = "Distributions"),
        c("## Distributions", "::: {.panel-tabset}", "### A", "### B", ":::")
    )
    expect_identical(
        tabset_lines(objs, tabset_title = "Distributions"),
        c("# Distributions", "::: {.panel-tabset}", "## A", "## B", ":::")
    )
})

test_that("fenced div lines are surrounded by blank lines", {
    out <- utils::capture.output(
        quarto_html_tabset_list(objs, tabset_div = TRUE)
    )
    fences <- which(startsWith(out, ":::"))
    expect_length(fences, 2)
    expect_identical(out[fences - 1], c("", ""))
    expect_identical(out[fences + 1], c("", ""))
})

test_that("user-supplied titles replace the list names", {
    expect_identical(
        tabset_lines(objs, title = c("First tab", "Second tab")),
        c("## First tab", "## Second tab")
    )
})

test_that("unnamed lists need titles", {
    unnamed <- list("plot a", "plot b")
    expect_error(quarto_html_tabset_list(unnamed), "has no names")
    expect_identical(
        tabset_lines(unnamed, title = c("X", "Y")),
        c("## X", "## Y")
    )
})

test_that("missing or empty names are rejected", {
    expect_error(
        quarto_html_tabset_list(list(A = "a", "b")),
        "position\\(s\\) 2"
    )
    expect_error(
        quarto_html_tabset_list(objs, title = c("A", NA)),
        "non-missing"
    )
    expect_error(
        quarto_html_tabset_list(objs, title = c("A", "two\nlines")),
        "single line"
    )
})

test_that("NULL elements are skipped and keep their position in `title`", {
    x <- list(A = "a", B = NULL, C = "c")
    x["B"] <- list(NULL)
    expect_identical(tabset_lines(x), c("## A", "## C"))
    expect_identical(
        tabset_lines(x, title = c("one", NA, "three")),
        c("## one", "## three")
    )
})

test_that("empty and all-NULL lists write nothing", {
    expect_identical(
        utils::capture.output(res <- quarto_html_tabset_list(list())),
        character(0)
    )
    expect_identical(res, list())
    expect_identical(
        utils::capture.output(
            quarto_html_tabset_list(list(A = NULL), tabset_title = "T")
        ),
        character(0)
    )
})

test_that("named lists of ggplot objects are printed under their tabs", {
    plots <- list(
        One = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
            ggplot2::geom_point(),
        Two = ggplot2::ggplot(mtcars, ggplot2::aes(hp, qsec)) +
            ggplot2::geom_point()
    )
    png_dir <- withr::local_tempdir()
    # The device writes one file per plot drawn
    grDevices::png(file.path(png_dir, "plot%03d.png"))
    out <- tryCatch(
        utils::capture.output(
            res <- quarto_html_tabset_list(plots, heading_level = 3)
        ),
        finally = grDevices::dev.off()
    )
    expect_identical(out[nzchar(out)], c("### One", "### Two"))
    expect_identical(res, plots)
    expect_length(list.files(png_dir, pattern = "\\.png$"), 2)
})

test_that("invalid arguments give clear errors", {
    expect_error(quarto_html_tabset_list("a"), "must be a list")
    expect_error(quarto_html_tabset_list(mtcars), "must be a list")
    expect_error(
        quarto_html_tabset_list(objs, heading_level = 0),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = 7),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = 2.5),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = "3"),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = c(2, 3)),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = NA_real_),
        "from 1 to 6"
    )
    expect_error(
        quarto_html_tabset_list(objs, tabset_title = c("a", "b")),
        "single non-empty string"
    )
    expect_error(
        quarto_html_tabset_list(objs, tabset_title = ""),
        "single non-empty string"
    )
    expect_error(
        quarto_html_tabset_list(objs, tabset_title = 1),
        "single non-empty string"
    )
    expect_error(
        quarto_html_tabset_list(objs, tabset_div = NA),
        "TRUE or FALSE"
    )
    expect_error(
        quarto_html_tabset_list(objs, tabset_title = "T", tabset_div = FALSE),
        "must be TRUE when `tabset_title`"
    )
    expect_error(
        quarto_html_tabset_list(objs, heading_level = 1, tabset_title = "T"),
        "at least 2"
    )
    expect_error(
        quarto_html_tabset_list(objs, title = "only one"),
        "one entry per element"
    )
    expect_error(
        quarto_html_tabset_list(objs, title = 1:2),
        "character vector"
    )
})

test_that("warns when knitted in a chunk without results = 'asis'", {
    rmd <- withr::local_tempfile(fileext = ".Rmd")
    md <- withr::local_tempfile(fileext = ".md")
    writeLines(
        c(
            "```{r}",
            "quarto_html_tabset_list(list(A = 'a'))",
            "```",
            "",
            "```{r, results = 'asis'}",
            "quarto_html_tabset_list(list(B = 'b'))",
            "```"
        ),
        rmd
    )
    env <- new.env()
    env$quarto_html_tabset_list <- quarto_html_tabset_list
    knitr::knit(rmd, output = md, envir = env, quiet = TRUE)
    out <- readLines(md)
    expect_length(grep("Warning: quarto_html_tabset_list() must be called", out, fixed = TRUE), 1)
    expect_true("## B" %in% out)
})
