test_that("plot_normality returns a named list of patchwork plots", {
    set.seed(1)
    d <- data.frame(a = rlnorm(60), b = rnorm(60), c = rep(1, 60))
    res <- check_normality(d)
    plots <- plot_normality(res)
    expect_type(plots, "list")
    expect_named(plots, c("a", "b", "c"))
    for (p in plots) {
        expect_s3_class(p, "patchwork")
    }
    # All plots, including skipped log scale (b) and constant (c), can be drawn
    for (p in plots) {
        f <- tempfile(fileext = ".png")
        expect_no_error(ggplot2::ggsave(f, p, width = 9, height = 6, dpi = 50))
        expect_true(file.exists(f))
    }
})

test_that("plot_normality selects variables and validates input", {
    set.seed(2)
    res <- check_normality(data.frame(a = rexp(20), b = rexp(20)))
    expect_named(plot_normality(res, vars = "b"), "b")
    expect_error(plot_normality(res, vars = "z"), "not in `x`")
    expect_error(plot_normality(data.frame(a = 1)), "check_normality")
    expect_error(plot_normality(res, bins = 0), "bins")
})

test_that("plot_normality messages when plotting many variables", {
    set.seed(3)
    res <- check_normality(as.data.frame(matrix(rexp(10 * 25), ncol = 25)))
    expect_message(plots <- plot_normality(res), "25 variables")
    expect_length(plots, 25)
})

test_that("log label and stats text describe the settings", {
    expect_equal(
        statplot:::.normality_log_label(list(
            log_base = 2, pseudocount = 1, negative_action = "skip"
        )),
        "log2(x + 1)"
    )
    expect_equal(
        statplot:::.normality_log_label(list(
            log_base = 10, pseudocount = 0, negative_action = "skip"
        )),
        "log10(x)"
    )
    expect_equal(
        statplot:::.normality_log_label(list(
            log_base = exp(1), pseudocount = "half_min", negative_action = "shift"
        )),
        "ln(x + half min [+ shift])"
    )
    set.seed(4)
    res <- check_normality(data.frame(x = rexp(500)))
    txt <- statplot:::.normality_stats_text(res$results[1, ])
    expect_match(txt, "n > 300")
})

test_that("result label is red when exceeding and green when within", {
    set.seed(5)
    res <- check_normality(data.frame(skewed = rlnorm(200), normal = rnorm(200, 10)))
    r <- res$results
    exceeds <- statplot:::.normality_result_label(
        r[r$variable == "skewed" & r$scale == "raw", ]
    )
    within <- statplot:::.normality_result_label(
        r[r$variable == "normal" & r$scale == "raw", ]
    )
    expect_equal(exceeds, list(label = "Exceeds thresholds", colour = "#dc3c3d"))
    expect_equal(within, list(label = "Within thresholds", colour = "#006c10"))
    const <- check_normality(data.frame(k = rep(1, 10)))$results[1, ]
    expect_null(statplot:::.normality_result_label(const))
    expect_s3_class(statplot:::.normality_text_grob(const), "text")
    expect_s3_class(
        statplot:::.normality_text_grob(r[r$variable == "skewed" & r$scale == "raw", ]),
        "gTree"
    )
})

test_that("plot_normality handles scales with 1 or 2 values", {
    d <- data.frame(
        one = c(5, rep(NA, 5)),
        two = c(1, 3, rep(NA, 4)),
        ok = c(1, 2, 4, 8, 16, 32)
    )
    res <- check_normality(d)
    expect_no_error(plots <- plot_normality(res))
    expect_named(plots, c("one", "two", "ok"))
    for (p in plots) {
        f <- tempfile(fileext = ".png")
        expect_no_error(ggplot2::ggsave(f, p, width = 9, height = 6, dpi = 50))
    }
})
