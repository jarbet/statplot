get_row <- function(res, var, scale) {
    res$results[res$results$variable == var & res$results$scale == scale, ]
}

test_that("standard errors reproduce Kim (2013) Table 1", {
    n <- c(5, 30, 100, 500)
    expect_equal(
        round(statplot:::.kim_se_skewness(n), 3),
        c(0.913, 0.427, 0.241, 0.109)
    )
    expect_equal(
        round(statplot:::.kim_se_kurtosis(n), 3),
        c(2.000, 0.833, 0.478, 0.218)
    )
})

test_that("skewness and kurtosis match e1071 type 2 (SPSS) estimators", {
    skip_if_not_installed("e1071")
    set.seed(10)
    for (n in c(4, 7, 25, 150, 600)) {
        x <- rgamma(n, shape = 2)
        res <- check_normality(data.frame(x = x))
        raw <- get_row(res, "x", "raw")
        expect_equal(raw$skewness, e1071::skewness(x, type = 2))
        expect_equal(raw$excess_kurtosis, e1071::kurtosis(x, type = 2))
        expect_equal(raw$z_skewness, raw$skewness / raw$se_skewness)
        expect_equal(raw$z_kurtosis, raw$excess_kurtosis / raw$se_kurtosis)
    }
})

test_that("returns the documented structure", {
    set.seed(1)
    d <- data.frame(a = rlnorm(80), b = rlnorm(80), g = letters[1:2])
    res <- check_normality(d)
    expect_s3_class(res, "statplot_normality")
    expect_named(res, c("results", "comparison", "values", "settings"))
    expect_equal(res$settings$vars, c("a", "b")) # character column skipped
    expect_equal(nrow(res$results), 4)
    expect_equal(res$results$scale, c("raw", "log", "raw", "log"))
    expect_equal(nrow(res$comparison), 2)
    expect_true(all(
        c(
            "variable", "scale", "n", "n_missing", "n_zero", "n_negative",
            "mean", "median", "sd", "min", "max", "skewness",
            "excess_kurtosis", "se_skewness", "se_kurtosis", "z_skewness",
            "z_kurtosis", "size_category", "criterion", "skewness_threshold",
            "kurtosis_threshold", "skewness_ratio", "kurtosis_ratio",
            "skewness_flag", "kurtosis_flag", "kim_flag", "kim_class",
            "log_base", "pseudocount", "shift", "status"
        ) %in%
            names(res$results)
    ))
    expect_s3_class(res$comparison$change, "factor")
    expect_output(vis <- withVisible(print(res)), "Kim \\(2013\\)")
    expect_false(vis$visible)
    expect_identical(vis$value, res)
})

test_that("typical distributions are classified as expected", {
    set.seed(2)
    n <- 1000
    d <- data.frame(
        normal = rnorm(n, 100, 10),
        lognormal = rlnorm(n, sdlog = 1),
        neg_skew = 100 - rlnorm(n, sdlog = 1),
        heavy = rt(n, df = 3) + 50
    )
    res <- check_normality(d)
    expect_equal(get_row(res, "normal", "raw")$kim_class, "Within Kim thresholds")
    expect_true(get_row(res, "lognormal", "raw")$kim_flag)
    expect_true(get_row(res, "lognormal", "raw")$skewness > 2)
    expect_false(get_row(res, "lognormal", "log")$kim_flag)
    expect_true(get_row(res, "neg_skew", "raw")$skewness < -2)
    expect_true(get_row(res, "neg_skew", "raw")$skewness_flag)
    expect_true(get_row(res, "heavy", "raw")$kurtosis_flag)
    expect_equal(
        as.character(res$comparison$change[res$comparison$variable == "lognormal"]),
        "Within log only"
    )
})

test_that("sample-size categories and boundaries follow the documented convention", {
    set.seed(3)
    sizes <- c(3, 4, 49, 50, 300, 301)
    res <- lapply(sizes, function(n) {
        get_row(check_normality(data.frame(x = rnorm(n))), "x", "raw")
    })
    cat <- vapply(res, function(r) r$size_category, character(1))
    thr <- vapply(res, function(r) r$skewness_threshold, numeric(1))
    kthr <- vapply(res, function(r) r$kurtosis_threshold, numeric(1))
    crit <- vapply(res, function(r) r$criterion, character(1))
    expect_equal(cat, c(NA, "small", "small", "medium", "medium", "large"))
    expect_equal(thr, c(NA, 1.96, 1.96, 3.29, 3.29, 2))
    expect_equal(kthr, c(NA, 1.96, 1.96, 3.29, 3.29, 4))
    expect_equal(
        crit,
        c(NA, "z-score", "z-score", "z-score", "z-score", "absolute value")
    )
    expect_equal(res[[1]]$kim_class, "Not evaluable")
    expect_true(is.na(res[[1]]$kim_flag))
    expect_match(res[[1]]$status, "n < 4")
})

test_that("ratios and flags use z for n <= 300 and raw values for n > 300", {
    set.seed(4)
    small <- get_row(check_normality(data.frame(x = rexp(30))), "x", "raw")
    expect_equal(small$skewness_ratio, abs(small$z_skewness) / 1.96)
    expect_equal(small$kurtosis_ratio, abs(small$z_kurtosis) / 1.96)
    expect_equal(small$skewness_flag, abs(small$z_skewness) > 1.96)
    large <- get_row(check_normality(data.frame(x = rexp(500))), "x", "raw")
    expect_equal(large$skewness_ratio, abs(large$skewness) / 2)
    expect_equal(large$kurtosis_ratio, abs(large$excess_kurtosis) / 4)
    expect_equal(
        large$kim_flag,
        abs(large$skewness) > 2 || abs(large$excess_kurtosis) > 4
    )
})

test_that("zeros: pseudocount 1 works, pseudocount 0 skips the log scale", {
    set.seed(5)
    x <- c(0, 0, rpois(60, 3))
    d <- data.frame(x = x)
    r1 <- get_row(check_normality(d, pseudocount = 1), "x", "log")
    expect_equal(r1$status, "ok")
    expect_true(r1$n_zero >= 2)
    expect_equal(r1$mean, mean(log2(x + 1)))
    r0 <- get_row(check_normality(d, pseudocount = 0), "x", "log")
    expect_match(r0$status, "zero values with pseudocount = 0")
    expect_equal(r0$kim_class, "Not evaluable")
    expect_true(is.na(r0$skewness))
    # Strictly positive data with pseudocount 0: plain log
    y <- rlnorm(60)
    r_pos <- get_row(check_normality(data.frame(y = y), pseudocount = 0), "y", "log")
    expect_equal(r_pos$mean, mean(log2(y)))
})

test_that("negative values: skipped by default, shifted on request", {
    set.seed(6)
    x <- rnorm(80)
    d <- data.frame(x = x)
    res <- check_normality(d)
    expect_equal(get_row(res, "x", "raw")$status, "ok")
    log_row <- get_row(res, "x", "log")
    expect_match(log_row$status, "negative values")
    expect_equal(log_row$kim_class, "Not evaluable")
    expect_equal(log_row$n, 80)
    expect_equal(get_row(res, "x", "raw")$n_negative, sum(x < 0))
    expect_equal(as.character(res$comparison$change), "Not evaluable")
    expect_false(any(res$values$scale == "log"))

    shifted <- get_row(
        check_normality(d, negative_action = "shift", pseudocount = 1),
        "x",
        "log"
    )
    expect_equal(shifted$shift, -min(x))
    expect_equal(shifted$status, "ok")
    expect_equal(shifted$mean, mean(log2(x - min(x) + 1)))
    # Default half_min: half the smallest positive value after shifting
    shifted_hm <- get_row(check_normality(d, negative_action = "shift"), "x", "log")
    s <- x - min(x)
    expect_equal(shifted_hm$pseudocount, min(s[s > 0]) / 2)
    # Variables without negatives are not shifted
    pos <- get_row(
        check_normality(data.frame(y = rexp(20)), negative_action = "shift"),
        "y",
        "log"
    )
    expect_equal(pos$shift, 0)
})

test_that("half_min (default) pseudocount uses half the smallest positive value", {
    x <- c(0, 0.002, 0.004, 0.01, 0.03, 0.05, 0.2)
    r <- get_row(check_normality(data.frame(x = x)), "x", "log")
    expect_equal(r$pseudocount, 0.001)
    expect_equal(r$mean, mean(log2(x + 0.001)))
    # all zero / no positive values
    z <- get_row(
        check_normality(data.frame(z = c(0, 0, 0, 0, 0)), pseudocount = "half_min"),
        "z",
        "log"
    )
    expect_match(z$status, "no positive values")
})

test_that("log base changes values but not skewness or kurtosis", {
    set.seed(7)
    d <- data.frame(x = rlnorm(100))
    r2 <- get_row(check_normality(d, log_base = 2), "x", "log")
    re <- get_row(check_normality(d, log_base = exp(1)), "x", "log")
    r10 <- get_row(check_normality(d, log_base = 10), "x", "log")
    expect_equal(r2$skewness, re$skewness)
    expect_equal(r2$skewness, r10$skewness)
    expect_equal(r2$excess_kurtosis, r10$excess_kurtosis)
    pc <- min(d$x) / 2
    expect_equal(r2$mean, mean(log2(d$x + pc)))
    expect_equal(r10$mean, mean(log10(d$x + pc)))
    expect_equal(r10$log_base, 10)
})

test_that("pseudocount changes the log-scale statistics", {
    set.seed(8)
    d <- data.frame(x = rlnorm(100, meanlog = -5))
    small_pc <- get_row(check_normality(d, pseudocount = 1e-4), "x", "log")
    big_pc <- get_row(check_normality(d, pseudocount = 1), "x", "log")
    expect_equal(big_pc$pseudocount, 1)
    # Adding 1 to tiny values leaves them almost linear, so still skewed
    expect_gt(abs(big_pc$skewness), abs(small_pc$skewness))
})

test_that("constant, missing, all-missing and infinite values are handled", {
    d <- data.frame(
        const = rep(5, 20),
        miss = c(1:15, rep(NA, 5)) + c(rep(0, 14), 30, rep(0, 5)),
        all_na = NA_real_,
        inf = c(1:19, Inf)
    )
    res <- check_normality(d)
    const <- get_row(res, "const", "raw")
    expect_equal(const$status, "constant values")
    expect_equal(const$kim_class, "Not evaluable")
    expect_true(is.na(const$skewness))
    expect_equal(const$sd, 0)

    miss <- get_row(res, "miss", "raw")
    expect_equal(miss$n, 15)
    expect_equal(miss$n_missing, 5)
    expect_equal(miss$status, "ok")
    expect_equal(get_row(res, "miss", "log")$n, 15)

    all_na <- get_row(res, "all_na", "raw")
    expect_equal(all_na$n, 0)
    expect_equal(all_na$n_missing, 20)
    expect_equal(all_na$status, "all values missing")

    inf <- get_row(res, "inf", "raw")
    expect_equal(inf$status, "infinite values")
    expect_equal(inf$kim_class, "Not evaluable")
    expect_match(get_row(res, "inf", "log")$status, "infinite")
})

test_that("input data are not modified", {
    set.seed(9)
    d <- data.frame(a = rnorm(30), b = c(0, rexp(29)), c = c(NA, rlnorm(29)))
    d_copy <- d
    check_normality(d, negative_action = "shift", pseudocount = "half_min")
    expect_identical(d, d_copy)
})

test_that("invalid arguments give errors", {
    d <- data.frame(x = rexp(20), g = letters[1:20])
    expect_error(check_normality(as.matrix(d)), "data frame")
    expect_error(check_normality(data.frame(g = letters)), "no numeric columns")
    expect_error(check_normality(d, vars = "nope"), "not found")
    expect_error(check_normality(d, vars = "g"), "must be numeric")
    expect_error(check_normality(d, vars = c("x", "x")), "duplicates")
    expect_error(check_normality(d, vars = 1), "character")
    expect_error(check_normality(d, log_base = 1), "log_base")
    expect_error(check_normality(d, log_base = 0), "log_base")
    expect_error(check_normality(d, log_base = -2), "log_base")
    expect_error(check_normality(d, log_base = 0.5), "log_base")
    expect_error(check_normality(d, log_base = c(2, 10)), "log_base")
    expect_error(check_normality(d, pseudocount = -1), "pseudocount")
    expect_error(check_normality(d, pseudocount = c(1, 2)), "pseudocount")
    expect_error(check_normality(d, pseudocount = "min"), "pseudocount")
    expect_error(check_normality(d, negative_action = "drop"), "should be one of")
})

test_that("many variables are handled", {
    set.seed(11)
    d <- as.data.frame(matrix(rlnorm(60 * 150), ncol = 150))
    res <- check_normality(d)
    expect_equal(nrow(res$results), 300)
    expect_equal(nrow(res$comparison), 150)
    expect_equal(res$comparison$variable, names(d))
})

test_that("very large finite values don't overflow", {
    skip_if_not_installed("e1071")
    x <- c(1, 2, 3, 4, 7, 9) * 1e100
    r <- get_row(check_normality(data.frame(x = x)), "x", "raw")
    expect_equal(r$status, "ok")
    expect_true(is.finite(r$excess_kurtosis))
    y <- x / 1e100
    expect_equal(r$skewness, e1071::skewness(y, type = 2))
    expect_equal(r$excess_kurtosis, e1071::kurtosis(y, type = 2))
    # Values near the largest double: mean(x) itself would overflow
    big <- c(1, 1.2, 1.3, 1.5, 1.7) * 1e308
    rb <- get_row(check_normality(data.frame(big = big)), "big", "raw")
    expect_equal(rb$skewness, e1071::skewness(big / 1e308, type = 2))
    expect_equal(rb$excess_kurtosis, e1071::kurtosis(big / 1e308, type = 2))
})

test_that("half_min log-scale results don't depend on units; pseudocount 1 does", {
    set.seed(12)
    x <- rlnorm(200)
    d <- data.frame(mg = x, ug = x * 1000, g = x / 1000)
    hm <- check_normality(d)$comparison
    expect_equal(hm$skewness_log[2], hm$skewness_log[1])
    expect_equal(hm$skewness_log[3], hm$skewness_log[1])
    expect_equal(hm$excess_kurtosis_log[3], hm$excess_kurtosis_log[1])
    expect_equal(hm$kim_class_log[2], hm$kim_class_log[1])
    expect_equal(hm$kim_class_log[3], hm$kim_class_log[1])
    expect_equal(hm$change[2], hm$change[1])
    expect_equal(hm$change[3], hm$change[1])
    res <- check_normality(d)$results
    expect_length(unique(res$kim_flag[res$scale == "log"]), 1)
    one <- check_normality(d, pseudocount = 1)$comparison
    expect_gt(abs(one$skewness_log[3] - one$skewness_log[2]), 1)
})

test_that("cutoffs are Kim's rules on the skewness / kurtosis scale", {
    cut <- statplot:::.kim_cutoffs(c(3, 30, 100, 300, 301))
    expect_equal(cut$skewness[1], NA_real_)
    expect_equal(round(cut$skewness[3], 3), round(3.29 * 0.2414, 3))
    expect_equal(cut$skewness[2], 1.96 * statplot:::.kim_se_skewness(30))
    expect_equal(cut$kurtosis[4], 3.29 * statplot:::.kim_se_kurtosis(300))
    expect_equal(cut$skewness[5], 2)
    expect_equal(cut$kurtosis[5], 4)

    # flag == |statistic| > cutoff, for every size category
    set.seed(13)
    for (n in c(20, 120, 500)) {
        d <- as.data.frame(matrix(rgamma(n * 30, shape = 3), ncol = 30))
        r <- check_normality(d)$results
        r <- r[r$status == "ok", ]
        expect_equal(r$skewness_flag, abs(r$skewness) > r$skewness_cutoff)
        expect_equal(r$kurtosis_flag, abs(r$excess_kurtosis) > r$kurtosis_cutoff)
    }
    # comparison table carries the cutoffs and per-statistic flags
    cmp <- check_normality(data.frame(x = rexp(100)))$comparison
    expect_equal(cmp$skewness_cutoff, statplot:::.kim_cutoffs(100)$skewness)
    expect_true(all(
        c("skewness_flag_raw", "skewness_flag_log", "kurtosis_flag_raw", "kurtosis_flag_log") %in%
            names(cmp)
    ))
})

test_that("change categories cover all raw/log combinations", {
    expect_equal(
        levels(check_normality(data.frame(x = rexp(30)))$comparison$change),
        c("Within on both", "Within log only", "Within raw only", "Exceeds on both", "Not evaluable")
    )
})
