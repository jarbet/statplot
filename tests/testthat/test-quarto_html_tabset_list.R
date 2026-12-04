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

test_that("warns when knitted in a chunk whose label starts with fig-", {
    rmd <- withr::local_tempfile(fileext = ".Rmd")
    md <- withr::local_tempfile(fileext = ".md")
    writeLines(
        c(
            "```{r fig-plots, results = 'asis'}",
            "quarto_html_tabset_list(list(A = 'a'))",
            "```",
            "",
            "```{r plots, results = 'asis'}",
            "quarto_html_tabset_list(list(B = 'b'))",
            "```"
        ),
        rmd
    )
    env <- new.env()
    env$quarto_html_tabset_list <- quarto_html_tabset_list
    knitr::knit(rmd, output = md, envir = env, quiet = TRUE)
    out <- readLines(md)
    expect_length(grep("chunk label 'fig-plots'", out, fixed = TRUE), 1)
    expect_length(grep("chunk label", out, fixed = TRUE), 1)
    expect_length(grep("results: asis", out, fixed = TRUE), 0)
    expect_true(all(c("## A", "## B") %in% out))
})

# Nested lists ------------------------------------------------------------

# Check that `:::` fences open and close in order, ending balanced.
expect_balanced_fences <- function(lines) {
    depth <- 0
    for (line in lines) {
        if (identical(line, "::: {.panel-tabset}")) {
            depth <- depth + 1
        } else if (identical(line, ":::")) {
            depth <- depth - 1
            expect_gte(depth, 0)
        }
    }
    expect_identical(depth, 0)
}

open_div <- "::: {.panel-tabset}"

test_that("two-level nested lists give nested tabsets", {
    x <- list(
        "Part 1" = list(Linear = "p1", Log = "p1 log"),
        "Part 2" = list(Linear = "p2", Log = "p2 log")
    )
    out <- tabset_lines(x, heading_level = 3, tabset_div = TRUE)
    expect_identical(
        out,
        c(
            open_div,
            "### Part 1",
            open_div, "#### Linear", "#### Log", ":::",
            "### Part 2",
            open_div, "#### Linear", "#### Log", ":::",
            ":::"
        )
    )
    expect_balanced_fences(out)
    # Each plot is printed once, under its inner heading
    full <- utils::capture.output(
        quarto_html_tabset_list(x, heading_level = 3, tabset_div = TRUE)
    )
    full <- full[nzchar(full)]
    expect_identical(full[which(full == "#### Log")[1] + 1], '[1] "p1 log"')
    expect_length(grep("^\\[1\\]", full), 4)
})

test_that("inner tabsets get their own div even when tabset_div = FALSE", {
    x <- list(A = list(B = "b"))
    out <- tabset_lines(x)
    expect_identical(out, c("## A", open_div, "### B", ":::"))
    expect_balanced_fences(out)
})

test_that("three-level nested lists give three levels of tabsets", {
    x <- list(
        A = list(
            B = list(C = "c", D = "d"),
            E = "e"
        )
    )
    out <- tabset_lines(x, heading_level = 2, tabset_title = "Top")
    expect_identical(
        out,
        c(
            "# Top",
            open_div,
            "## A",
            open_div,
            "### B",
            open_div, "#### C", "#### D", ":::",
            "### E",
            ":::",
            ":::"
        )
    )
    expect_balanced_fences(out)
})

test_that("mixed lists of plots and nested lists work", {
    x <- list(
        Single = "s",
        Group = list(One = "1", Two = "2"),
        Last = "l"
    )
    out <- tabset_lines(x, heading_level = 3, tabset_div = TRUE)
    expect_identical(
        out,
        c(
            open_div,
            "### Single",
            "### Group",
            open_div, "#### One", "#### Two", ":::",
            "### Last",
            ":::"
        )
    )
    expect_balanced_fences(out)
})

test_that("NULL elements are skipped at every level", {
    x <- list(
        A = list(B = "b", C = NULL),
        D = list(E = NULL, F = NULL),
        G = list(H = list(I = NULL)),
        J = NULL,
        K = list()
    )
    out <- tabset_lines(x, heading_level = 3, tabset_div = TRUE)
    expect_identical(
        out,
        c(open_div, "### A", open_div, "#### B", ":::", ":::")
    )
    expect_balanced_fences(out)

    # Names of skipped elements are not checked
    y <- list(A = list("b", NULL))
    names(y$A) <- c("B", NA)
    expect_identical(tabset_lines(y), c("## A", open_div, "### B", ":::"))

    # A list whose nested lists are all NULL writes nothing
    expect_identical(
        utils::capture.output(
            quarto_html_tabset_list(list(A = list(B = NULL)), tabset_div = TRUE)
        ),
        character(0)
    )
})

test_that("title applies to the top level only", {
    x <- list(list(Inner = "i"), "o")
    expect_identical(
        tabset_lines(x, title = c("Outer 1", "Outer 2")),
        c("## Outer 1", open_div, "### Inner", ":::", "## Outer 2")
    )
})

test_that("nested lists must be named, with usable names", {
    expect_error(
        quarto_html_tabset_list(list(A = list("x", "y"))),
        'Nested list `list_obj[["A"]]` has no names',
        fixed = TRUE
    )
    expect_error(
        quarto_html_tabset_list(list(A = list(B = list("x")))),
        'list_obj[["A"]][["B"]]',
        fixed = TRUE
    )
    bad_names <- list(A = list("x", "y"))
    names(bad_names$A) <- c("X", "")
    expect_error(quarto_html_tabset_list(bad_names), "position\\(s\\) 2")
    names(bad_names$A) <- c("X", "two\nlines")
    expect_error(quarto_html_tabset_list(bad_names), "single line")
    # Nothing is written before the error
    expect_identical(
        utils::capture.output(
            try(
                quarto_html_tabset_list(
                    list(Fine = "f", A = list("x")),
                    tabset_div = TRUE
                ),
                silent = TRUE
            )
        ),
        character(0)
    )
})

test_that("nesting that needs a heading level above 6 is an error", {
    x <- list(A = list(B = list(C = "c")))
    expect_error(
        quarto_html_tabset_list(x, heading_level = 5),
        "heading level 7"
    )
    expect_identical(
        tabset_lines(x, heading_level = 4),
        c(
            "#### A", open_div, "##### B", open_div, "###### C", ":::", ":::"
        )
    )
    # Levels that only hold NULL don't count
    y <- list(A = list(B = "b", C = list(D = NULL)))
    expect_identical(
        tabset_lines(y, heading_level = 5),
        c("##### A", open_div, "###### B", ":::")
    )
    expect_error(
        quarto_html_tabset_list(list(A = list(B = "b")), heading_level = 6),
        "at most 5"
    )
})

test_that("ggplot objects and other classed lists are not recursed into", {
    p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) + ggplot2::geom_point()
    df <- data.frame(a = 1:2)
    x <- list(
        Plot = p,
        Table = df,
        Classed = structure(list(1), class = "statplot_test_classed")
    )
    registerS3method(
        "print",
        "statplot_test_classed",
        function(x, ...) cat("<classed>\n"),
        envir = environment()
    )
    png_dir <- withr::local_tempdir()
    grDevices::png(file.path(png_dir, "plot%03d.png"))
    out <- tryCatch(
        utils::capture.output(quarto_html_tabset_list(x, heading_level = 3)),
        finally = grDevices::dev.off()
    )
    headings <- out[startsWith(out, "#") | startsWith(out, ":::")]
    expect_identical(headings, c("### Plot", "### Table", "### Classed"))
    expect_true("<classed>" %in% out)
    expect_length(list.files(png_dir, pattern = "\\.png$"), 1)
})
