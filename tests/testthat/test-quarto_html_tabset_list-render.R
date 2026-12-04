# Integration test: render a real Quarto document and check that the HTML has
# working tabsets (nav links + tab panes holding the plots), not just headings.

# Code that makes the package available inside the R process Quarto starts.
statplot_setup_code <- function() {
    pkg_root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
    if (
        file.exists(file.path(pkg_root, "DESCRIPTION")) &&
            requireNamespace("pkgload", quietly = TRUE)
    ) {
        # Source checkout (devtools::test()): load the current code.
        sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(pkg_root))
    } else {
        # Installed package (R CMD check): use the same library paths.
        c(
            sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
            "library(statplot)"
        )
    }
}

render_qmd <- function(body, dir) {
    quarto <- Sys.getenv("QUARTO_PATH", Sys.which("quarto"))
    qmd <- file.path(dir, "tabset.qmd")
    writeLines(
        c(
            "---",
            "title: Tabset test",
            "format: html",
            "---",
            "",
            "```{r}",
            "#| include: false",
            statplot_setup_code(),
            "library(ggplot2)",
            "p1 <- ggplot(mtcars, aes(mpg, wt)) + geom_point()",
            "p2 <- ggplot(mtcars, aes(hp, qsec)) + geom_point()",
            "```",
            "",
            body
        ),
        qmd
    )
    # Run the chunks with the same R as the tests
    withr::local_envvar(QUARTO_R = file.path(R.home("bin"), "Rscript"))
    log <- withr::with_dir(
        dir,
        system2(quarto, c("render", "tabset.qmd"), stdout = TRUE, stderr = TRUE)
    )
    html <- file.path(dir, "tabset.html")
    if (!file.exists(html)) {
        stop("Quarto render failed:\n", paste(log, collapse = "\n"))
    }
    xml2::read_html(html)
}

tabset_xpath <- "div[contains(concat(' ', @class, ' '), ' panel-tabset ')]"

# Summarise each `div.panel-tabset` in the page: tab labels, the image files
# each tab pane shows directly (not inside a nested tabset), and the tab pane
# the tabset itself sits in (NA if none).
tabsets <- function(doc) {
    nodes <- xml2::xml_find_all(doc, paste0("//", tabset_xpath))
    lapply(nodes, function(node) {
        labels <- xml2::xml_find_all(
            node,
            "./ul/li/a[contains(@class, 'nav-link')]"
        )
        panes <- xml2::xml_find_all(
            node,
            "./div[@class = 'tab-content']/div[contains(@class, 'tab-pane')]"
        )
        imgs <- lapply(panes, function(pane) {
            all_imgs <- xml2::xml_find_all(pane, ".//img")
            nearest <- xml2::xml_find_first(
                all_imgs,
                paste0("ancestor::", tabset_xpath, "[1]")
            )
            own <- xml2::xml_path(nearest) == xml2::xml_path(node)
            xml2::xml_attr(all_imgs[own], "src")
        })
        parent_pane <- xml2::xml_find_first(
            node,
            "ancestor::div[contains(@class, 'tab-pane')][1]"
        )
        list(
            labels = trimws(xml2::xml_text(labels)),
            imgs = imgs,
            pane_paths = xml2::xml_path(panes),
            parent_pane = if (inherits(parent_pane, "xml_missing")) {
                NA_character_
            } else {
                xml2::xml_path(parent_pane)
            }
        )
    })
}

test_that("ggplot lists render as Quarto HTML tabsets", {
    skip_on_cran()
    quarto <- Sys.getenv("QUARTO_PATH", Sys.which("quarto"))
    skip_if(!nzchar(quarto), "Quarto is not installed")
    skip_if_not_installed("rmarkdown")
    skip_if_not_installed("xml2")
    skip_if_not_installed("ggplot2")

    dir <- withr::local_tempdir()
    doc <- render_qmd(
        c(
            # 1. Container written by the function, under no section
            "```{r}",
            "#| results: asis",
            "quarto_html_tabset_list(",
            "    list(Alpha = p1, Beta = p2),",
            "    heading_level = 3,",
            "    tabset_title = 'Distributions'",
            ")",
            "```",
            "",
            # 2. Container written by the user, under a level-2 section, with
            #    the code shown (code + output share one cell div)
            "## User container",
            "",
            "::: {.panel-tabset}",
            "",
            "```{r}",
            "#| results: asis",
            "#| echo: true",
            "quarto_html_tabset_list(",
            "    list(Gamma = p1, Delta = p2),",
            "    heading_level = 3",
            ")",
            "```",
            "",
            ":::",
            "",
            # 3. Nested inside an existing tabset
            "## Nested",
            "",
            "::: {.panel-tabset}",
            "",
            "### Outer one",
            "",
            "Text.",
            "",
            "### Outer two",
            "",
            "```{r}",
            "#| results: asis",
            "quarto_html_tabset_list(",
            "    list(Epsilon = p1, Zeta = p2),",
            "    heading_level = 4,",
            "    tabset_div = TRUE",
            ")",
            "```",
            "",
            ":::",
            "",
            "## After",
            "",
            "Text after the tabsets."
        ),
        dir
    )

    sets <- tabsets(doc)
    labels <- lapply(sets, `[[`, "labels")
    expect_identical(
        labels,
        list(
            c("Alpha", "Beta"),
            c("Gamma", "Delta"),
            c("Outer one", "Outer two"),
            c("Epsilon", "Zeta")
        )
    )

    # Each plot tab holds exactly one plot, and the image files exist
    for (s in sets[c(1, 2, 4)]) {
        expect_identical(lengths(s$imgs), c(1L, 1L))
        expect_true(all(file.exists(file.path(dir, unlist(s$imgs)))))
    }
    expect_identical(lengths(sets[[3]]$imgs), c(0L, 0L))
    expect_length(unique(unlist(lapply(sets, `[[`, "imgs"))), 6)

    # Only the nested tabset sits in a tab pane: the second outer pane
    expect_identical(
        vapply(sets, `[[`, character(1), "parent_pane"),
        c(NA, NA, NA, sets[[3]]$pane_paths[2])
    )

    # The parent heading from `tabset_title` is a level-2 heading, and the
    # following section is not swallowed by any tabset
    h2 <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//h2")))
    expect_true(all(c("Distributions", "After") %in% h2))
    after <- xml2::xml_find_all(
        doc,
        "//h2[normalize-space() = 'After']/ancestor::div[contains(@class, 'panel-tabset')]"
    )
    expect_length(after, 0)
})

test_that("nested lists render as nested Quarto HTML tabsets", {
    skip_on_cran()
    quarto <- Sys.getenv("QUARTO_PATH", Sys.which("quarto"))
    skip_if(!nzchar(quarto), "Quarto is not installed")
    skip_if_not_installed("rmarkdown")
    skip_if_not_installed("xml2")
    skip_if_not_installed("ggplot2")

    dir <- withr::local_tempdir()
    doc <- render_qmd(
        c(
            "## Nested",
            "",
            "```{r}",
            "#| label: nested-plots",
            "#| results: asis",
            "plots <- list(",
            "    'Part 1' = list(Linear = p1, Log = p1 + scale_y_log10()),",
            "    'Part 2' = list(Linear = p2, Log = p2 + scale_y_log10()),",
            "    'Single' = p1",
            ")",
            "quarto_html_tabset_list(",
            "    list_obj = plots,",
            "    heading_level = 3,",
            "    tabset_div = TRUE",
            ")",
            "```",
            "",
            "## After",
            "",
            "Text after the tabsets."
        ),
        dir
    )

    sets <- tabsets(doc)
    expect_identical(
        lapply(sets, `[[`, "labels"),
        list(
            c("Part 1", "Part 2", "Single"),
            c("Linear", "Log"),
            c("Linear", "Log")
        )
    )
    outer <- sets[[1]]

    # The outer panes hold no plots directly, except the "Single" tab
    expect_identical(lengths(outer$imgs), c(0L, 0L, 1L))

    # Each inner tabset sits in its own outer pane, and each inner tab pane
    # holds exactly one plot whose image file exists
    expect_identical(
        vapply(sets[2:3], `[[`, character(1), "parent_pane"),
        outer$pane_paths[1:2]
    )
    for (s in sets[2:3]) {
        expect_identical(lengths(s$imgs), c(1L, 1L))
        expect_true(all(file.exists(file.path(dir, unlist(s$imgs)))))
    }
    expect_length(unique(unlist(lapply(sets, `[[`, "imgs"))), 5)

    after <- xml2::xml_find_all(
        doc,
        "//h2[normalize-space() = 'After']/ancestor::div[contains(@class, 'panel-tabset')]"
    )
    expect_length(after, 0)
})

test_that("tab_panel() text renders as Markdown inside its tab", {
    skip_on_cran()
    quarto <- Sys.getenv("QUARTO_PATH", Sys.which("quarto"))
    skip_if(!nzchar(quarto), "Quarto is not installed")
    skip_if_not_installed("rmarkdown")
    skip_if_not_installed("xml2")
    skip_if_not_installed("ggplot2")

    dir <- withr::local_tempdir()
    doc <- render_qmd(
        c(
            "```{r}",
            "#| results: asis",
            "quarto_html_tabset_list(",
            "    list_obj = list(",
            "        Linear = tab_panel('- point one', '- point two', p1),",
            "        Log = tab_panel(",
            "            '**Note:** log scale.',",
            "            list(A = p2, B = p2 + scale_y_log10())",
            "        )",
            "    ),",
            "    heading_level = 3,",
            "    tabset_div = TRUE",
            ")",
            "```"
        ),
        dir
    )

    sets <- tabsets(doc)
    expect_identical(
        lapply(sets, `[[`, "labels"),
        list(c("Linear", "Log"), c("A", "B"))
    )
    pane_of <- function(label) {
        link <- xml2::xml_find_first(
            doc,
            sprintf("//a[contains(@class, 'nav-link') and normalize-space() = '%s']", label)
        )
        target <- sub("^#", "", xml2::xml_attr(link, "data-bs-target"))
        xml2::xml_find_first(doc, sprintf("//div[@id = '%s']", target))
    }

    # Linear tab: a real bullet list, followed by the plot
    linear <- pane_of("Linear")
    expect_identical(
        trimws(xml2::xml_text(xml2::xml_find_all(linear, ".//ul/li"))),
        c("point one", "point two")
    )
    # One tight list: a single <ul>, with no paragraphs inside the items
    expect_length(xml2::xml_find_all(linear, ".//ul"), 1)
    expect_length(xml2::xml_find_all(linear, ".//ul/li/p"), 0)
    expect_identical(lengths(sets[[1]]$imgs), c(1L, 0L))

    # Log tab: bold text above the inner tabset, which holds the plots
    log <- pane_of("Log")
    expect_identical(
        xml2::xml_text(xml2::xml_find_first(log, ".//p/strong")),
        "Note:"
    )
    expect_identical(sets[[2]]$parent_pane, sets[[1]]$pane_paths[2])
    expect_identical(lengths(sets[[2]]$imgs), c(1L, 1L))
})
