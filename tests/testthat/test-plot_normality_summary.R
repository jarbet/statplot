test_that("plot_normality_summary returns the documented plots", {
    set.seed(1)
    d <- as.data.frame(cbind(
        matrix(rnorm(80 * 50, mean = 10), ncol = 50),
        matrix(rlnorm(80 * 50), ncol = 50),
        matrix(rnorm(80 * 50), ncol = 50)
    ))
    res <- check_normality(d)
    p <- plot_normality_summary(res)
    expect_named(p, c("change_bar", "boxplots", "top_variables"))
    expect_s3_class(p$change_bar, "ggplot")
    expect_s3_class(p$boxplots, "ggplot")
    expect_s3_class(p$top_variables, "patchwork")

    # Bar counts match the comparison table, including empty categories
    bar_data <- ggplot2::ggplot_build(p$change_bar)$plot$data
    expect_equal(bar_data$n, as.vector(table(res$comparison$change)))
    expect_equal(sum(bar_data$n), 150)

    for (plot in p) {
        f <- tempfile(fileext = ".png")
        expect_no_error(ggplot2::ggsave(f, plot, width = 10, height = 6, dpi = 50))
    }
})

test_that("plot_normality_summary works when nothing is evaluable on log", {
    set.seed(2)
    res <- check_normality(data.frame(a = rnorm(30), b = rnorm(30)))
    p <- plot_normality_summary(res)
    for (plot in p) {
        f <- tempfile(fileext = ".png")
        expect_no_error(ggplot2::ggsave(f, plot, width = 10, height = 6, dpi = 50))
    }
})

test_that("plot_normality_summary validates input", {
    expect_error(plot_normality_summary(list()), "check_normality")
    res <- check_normality(data.frame(a = rexp(20)))
    expect_error(plot_normality_summary(res, top_n = 0), "top_n")
    expect_error(plot_normality_summary(res, top_n = 2.5), "top_n")
})

test_that("paired data use only variables evaluable on both scales", {
    set.seed(3)
    d <- data.frame(a = rlnorm(60), b = rexp(60), neg = rnorm(60))
    res <- check_normality(d)
    long <- statplot:::.normality_paired_long(res$comparison, c("Raw", "Log"))
    expect_setequal(unique(long$variable), c("a", "b"))
    expect_equal(nrow(long), 2 * 2 * 2)
    expect_equal(
        long$value[long$variable == "a" & long$scale == "Log" &
            long$statistic == "Skewness"],
        res$comparison$skewness_log[res$comparison$variable == "a"]
    )
})

test_that("boxplot threshold lines use the cutoffs for the median n", {
    set.seed(5)
    d <- data.frame(a = rlnorm(100), b = c(rlnorm(80), rep(NA, 20)), c = rexp(100))
    res <- check_normality(d)
    p <- plot_normality_summary(res)$boxplots
    line_layer <- p$layers[[2]]
    cut <- statplot:::.kim_cutoffs(100)
    expect_equal(
        sort(line_layer$data$y),
        sort(c(-cut$skewness, cut$skewness, -cut$kurtosis, cut$kurtosis))
    )
    expect_match(p$labels$caption, "n varies from 80 to 100")
})

test_that("top_variables draws each variable's own thresholds as dashed lines", {
    set.seed(7)
    d <- data.frame(a = rlnorm(100), b = c(rlnorm(40), rep(NA, 60)), c = rexp(100))
    res <- check_normality(d)
    paired <- statplot:::.normality_paired(res$comparison)
    p <- statplot:::.normality_top_panel(
        paired, "skewness", "Log closer to 0", 10, c(-5, 5), "t"
    )
    thr <- p$layers[[2]]
    expect_equal(thr$aes_params$linetype, "dashed")
    cut <- paired$skewness_cutoff[match(p$data$variable, paired$variable)]
    expect_setequal(thr$data$x, c(-cut, cut))
    # n = 40 and n = 100 give different cutoffs
    expect_length(unique(abs(thr$data$x)), 2)
})

test_that("captions use <br> with markdown themes and \\n otherwise", {
    old <- ggplot2::theme_set(theme_bw2())
    on.exit(ggplot2::theme_set(old))
    expect_equal(statplot:::.normality_br(), "<br>")
    ggplot2::theme_set(theme_bw2(markdown = FALSE))
    expect_equal(statplot:::.normality_br(), "\n")
})

test_that("top_variables splits variables by direction and respects top_n", {
    set.seed(6)
    d <- as.data.frame(cbind(
        matrix(rlnorm(80 * 15), ncol = 15),
        matrix(rnorm(80 * 15, mean = 10), ncol = 15)
    ))
    res <- check_normality(d)
    p <- plot_normality_summary(res, top_n = 4)$top_variables
    expect_length(p$patches$plots, 3) # plus the last plot = 4 panels
    paired <- statplot:::.normality_paired(res$comparison)
    gain <- abs(paired$skewness_raw) - abs(paired$skewness_log)
    better <- statplot:::.normality_top_panel(
        paired, "skewness", "Log closer to 0", 4, c(-5, 5), "t"
    )
    shown <- better$data$variable[order(better$data$y, decreasing = TRUE)]
    expect_length(shown, 4)
    idx <- which(gain > 0)
    expected <- paired$variable[idx[order(gain[idx], decreasing = TRUE)]][1:4]
    expect_equal(shown, expected)
    worse <- statplot:::.normality_top_panel(
        paired, "skewness", "Log further from 0", 50, c(-5, 5), "t"
    )
    expect_true(all(
        abs(worse$data$log) >= abs(worse$data$raw)
    ))
})
