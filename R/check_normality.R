#' Screen numeric variables for non-normality with Kim's (2013) skewness and kurtosis rules
#'
#' For each numeric variable, compute skewness and excess kurtosis on the raw
#' scale and on a log scale, and compare them with the sample-size-dependent
#' thresholds of Kim (2013). Use [plot_normality()] to plot single variables
#' and [plot_normality_summary()] for an overview of all variables.
#'
#' @section Estimators:
#' For a variable with \eqn{n} non-missing values and central moments
#' \eqn{m_k = \frac{1}{n}\sum (x_i - \bar{x})^k}{m_k = mean((x - mean(x))^k)}:
#'
#' * Skewness \eqn{G_1 = g_1 \sqrt{n(n-1)}/(n-2)}{G1 = g1 * sqrt(n(n-1)) / (n-2)},
#'   with \eqn{g_1 = m_3 / m_2^{3/2}}{g1 = m3 / m2^1.5}.
#' * Excess kurtosis
#'   \eqn{G_2 = \frac{(n-1)}{(n-2)(n-3)}\left[(n+1) g_2 + 6\right]}{G2 = (n-1) / ((n-2)(n-3)) * ((n+1) g2 + 6)},
#'   with \eqn{g_2 = m_4 / m_2^2 - 3}{g2 = m4 / m2^2 - 3}. Excess kurtosis is
#'   0 for a normal distribution; "proper" kurtosis is excess kurtosis + 3.
#' * \eqn{SE_{skew} = \sqrt{6n(n-1) / ((n-2)(n+1)(n+3))}}{SE_skew = sqrt(6n(n-1) / ((n-2)(n+1)(n+3)))}
#' * \eqn{SE_{kurt} = 2\, SE_{skew} \sqrt{(n^2-1) / ((n-3)(n+5))}}{SE_kurt = 2 SE_skew sqrt((n^2-1) / ((n-3)(n+5)))}
#' * \eqn{z_{skew} = G_1 / SE_{skew}}{z_skew = G1 / SE_skew} and
#'   \eqn{z_{kurt} = G_2 / SE_{kurt}}{z_kurt = G2 / SE_kurt}.
#'
#' These are the estimators used by SPSS (and by Kim, whose Table 1 comes from
#' SPSS), SAS, and `e1071::skewness(type = 2)` / `e1071::kurtosis(type = 2)`.
#' The formulas reproduce the standard errors in Kim's Table 1. Other software
#' (e.g. `moments`, or `type = 1`/`3` in e1071) uses slightly different
#' estimators, so values can differ in small samples.
#'
#' @section Decision rules:
#' Kim (2013) recommends, based on the number of non-missing values \eqn{n}:
#'
#' | Sample size | Kim's wording | Used here | Exceeds if |
#' |---|---|---|---|
#' | small | n < 50 | 4 <= n < 50 | \|z_skew\| > 1.96 or \|z_kurt\| > 1.96 |
#' | medium | 50 < n < 300 | 50 <= n <= 300 | \|z_skew\| > 3.29 or \|z_kurt\| > 3.29 |
#' | large | n > 300 | n > 300 | \|skewness\| > 2 or \|excess kurtosis\| > 4 |
#'
#' Kim does not say where n = 50 and n = 300 belong; this function puts both
#' in the medium group. For large samples Kim uses proper kurtosis > 7, which
#' is excess kurtosis > 4. Fewer than 4 values, constant values, or infinite
#' values give `"Not evaluable"` (the statistics are `NA`), because skewness,
#' kurtosis and their standard errors can't be computed.
#'
#' `skewness_ratio` and `kurtosis_ratio` divide the statistic that the rule
#' uses (\eqn{|z|} for n <= 300, the absolute skewness or excess kurtosis for
#' n > 300) by its threshold. A ratio above 1 means the threshold is exceeded.
#' Ratios show how far a variable is from Kim's decision threshold, not how
#' non-normal it is: for n <= 300 the z-score grows with \eqn{\sqrt{n}}, so
#' the same skewness gives a larger ratio in a larger sample, and the rule
#' switches to absolute cut-offs above n = 300. Comparing the raw and log
#' ratios of the same variable is fine (same n). To compare how non-normal
#' variables with different n are, use `skewness` and `excess_kurtosis`.
#'
#' `skewness_cutoff` and `kurtosis_cutoff` give each rule as a cutoff on the
#' skewness and excess kurtosis scale: the rule is exceeded when
#' \eqn{|G_1|} > `skewness_cutoff` or \eqn{|G_2|} > `kurtosis_cutoff`. For
#' n <= 300, \eqn{|z| > t} is the same as \eqn{|G| > t \cdot SE}, so the cutoff
#' is the threshold times the standard error, which depends only on n (e.g.
#' for n = 100, skewness 0.79 and excess kurtosis 1.57). For n > 300 the
#' cutoffs are 2 and 4. Variables with the same n share the same cutoffs.
#'
#' @section Interpretation:
#' Kim's rules are heuristic screening criteria, not formal tests:
#'
#' * Being within the thresholds does not show that a variable is normally
#'   distributed. Small samples have little power to detect non-normality,
#'   and skewness and kurtosis are unstable in small samples.
#' * The rules are applied to each variable separately, with no correction
#'   for multiple variables. A variable is flagged if either skewness or
#'   kurtosis exceeds its threshold. In simulations of normally distributed
#'   variables (4000 per sample size), 5-7% were flagged for n < 50 and
#'   0.5-1.5% for 50 <= n <= 300, depending on n. With many variables, some
#'   "Exceeds" results are expected by chance alone.
#' * The large-sample cutoffs are rules of thumb and only detect substantial
#'   asymmetry or heavy tails, not every departure from normality.
#' * \eqn{n} is the number of non-missing values of each variable. With
#'   correlated observations (e.g. repeated measures of the same person), there
#'   is less information than \eqn{n} suggests and the thresholds are not
#'   calibrated.
#' * Many methods don't need normally distributed variables. For example,
#'   linear regression assumes normal residuals, not normal predictors or
#'   outcomes. A variable that exceeds the thresholds does not by itself need
#'   to be transformed.
#' * A variable that moves from "Exceeds" on the raw scale to "Within" on the
#'   log scale does not prove that the log scale is better. Compare the actual
#'   skewness (symmetry) and excess kurtosis (tails), look at the plots from
#'   [plot_normality()], and consider which scale makes sense for the
#'   analysis.
#'
#' @section Log transformation:
#' The log scale is `log(x + shift + pseudocount, base = log_base)`, where
#' `shift` is 0 unless `negative_action = "shift"` and the variable has
#' negative values. The input data are never changed.
#'
#' * Variables with negative values: by default (`negative_action = "skip"`)
#'   the log scale is not computed and its `status` explains why. With
#'   `negative_action = "shift"`, `shift = -min(x)` moves the smallest value to
#'   0 before adding the pseudocount. Shifting changes the shape of the
#'   transformed distribution depending on where the minimum is, so use it
#'   only when that makes sense for the variable. The shift depends on the
#'   sample's minimum, so the same variable gets a different transformation
#'   in different datasets or subsets; when the transformation must be the
#'   same everywhere, add a fixed constant to the data yourself before
#'   calling `check_normality()`.
#' * Pseudocount: by default (`pseudocount = "half_min"`) each variable gets
#'   half of its own smallest positive value (after any shift). Because this
#'   changes with the variable's scale, log-scale skewness and kurtosis are
#'   the same whatever the units (e.g. ug/L, mg/L or g/L), which matters when
#'   variables in different units are screened together. A fixed pseudocount
#'   such as 1 does not have this property: for values around 1000 it changes
#'   almost nothing, while for values around 0.001 the log scale becomes
#'   nearly linear (log(x + 1) is about x / log(base) for small x), so the log
#'   transform appears not to help. Drawbacks of `"half_min"`: it depends on
#'   the sample's smallest positive value (one very small value, e.g. near a
#'   detection limit, makes it small), so it can differ between datasets; and
#'   with many zeros, the zeros form a separate low cluster that can give
#'   negative skewness on the log scale. Use `pseudocount = 1` for counts
#'   (the usual `log2(x + 1)`), or `pseudocount = 0` for a plain log of
#'   strictly positive variables (variables containing zeros are then
#'   skipped on the log scale).
#'
#' Skewness and kurtosis on the log scale don't depend on `log_base`, since
#' changing the base only multiplies the values by a constant.
#'
#' @references Kim HY (2013). Statistical notes for clinical researchers:
#'   assessing normal distribution (2) using skewness and kurtosis.
#'   *Restorative Dentistry & Endodontics*, 38(1), 52-54.
#'   \doi{10.5395/rde.2013.38.1.52}
#'
#' @param data A data frame.
#' @param vars character. Names of the numeric columns to check. Default
#'   `NULL` uses all numeric columns.
#' @param log_base numeric(1). Base of the logarithm, greater than 1 (a base
#'   below 1 would reverse the sign of skewness). Default 2.
#' @param pseudocount `"half_min"` (default) to add half of each variable's
#'   smallest positive value (after any shift) before taking logs, or a
#'   numeric(1) >= 0 to add the same constant to every variable (e.g. 1 for
#'   counts). See the *Log transformation* section.
#' @param negative_action character(1). What to do with the log scale of
#'   variables that contain negative values: `"skip"` (default) or `"shift"`.
#'
#' @return An object of class `statplot_normality`: a list with
#' \describe{
#'   \item{results}{A tibble with one row per variable and scale (`"raw"`,
#'     `"log"`): `n` (non-missing values), `n_missing`, `n_zero` and
#'     `n_negative` (counted on the raw values), `mean`, `median`, `sd`,
#'     `min`, `max`, `skewness` (\eqn{G_1}), `excess_kurtosis`
#'     (\eqn{G_2}), `se_skewness`, `se_kurtosis`, `z_skewness`, `z_kurtosis`,
#'     `size_category` (`"small"`, `"medium"`, `"large"`), `criterion`
#'     (`"z-score"` or `"absolute value"`), `skewness_threshold`,
#'     `kurtosis_threshold`, `skewness_cutoff`, `kurtosis_cutoff` (the
#'     thresholds on the skewness and excess kurtosis scale, see *Decision
#'     rules*), `skewness_ratio`, `kurtosis_ratio`,
#'     `skewness_flag`, `kurtosis_flag`, `kim_flag` (`TRUE` if either is
#'     exceeded, `NA` if not evaluable), `kim_class` (`"Within Kim
#'     thresholds"`, `"Exceeds Kim thresholds"`, `"Not evaluable"`),
#'     `log_base`, `pseudocount` and `shift` (`NA` on the raw scale or when
#'     the log scale was skipped), and `status` (`"ok"` or the reason a
#'     scale was not evaluable).}
#'   \item{comparison}{A tibble with one row per variable comparing the raw
#'     and log scales (`_raw` and `_log` columns), the variable's
#'     `skewness_cutoff` and `kurtosis_cutoff`, plus `change`: `"Within on
#'     both"`, `"Within log only"` (the raw scale exceeds the thresholds and
#'     the log scale is within them), `"Within raw only"`, `"Exceeds on
#'     both"`, or `"Not evaluable"` (either scale not evaluable).}
#'   \item{values}{A tibble (`variable`, `scale`, `value`) with the
#'     non-missing values of each evaluated scale, used for plotting.}
#'   \item{settings}{A list with the arguments used.}
#' }
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   normal = rnorm(200, mean = 50, sd = 10),
#'   lognormal = rlnorm(200),
#'   counts = rpois(200, lambda = 2),
#'   change = rnorm(200)
#' )
#' res <- check_normality(d)
#' res
#' res$comparison
#'
#' # log2(x + 1) for counts, natural log
#' check_normality(d, vars = "counts", pseudocount = 1,
#'                 log_base = exp(1))$results
#'
#' # Shift variables with negative values to 0 before taking logs
#' check_normality(d, vars = "change", negative_action = "shift")$results
#' @export
check_normality <- function(
    data,
    vars = NULL,
    log_base = 2,
    pseudocount = "half_min",
    negative_action = c("skip", "shift")
) {
    stopifnot("`data` must be a data frame" = is.data.frame(data))
    if (is.null(vars)) {
        vars <- names(data)[vapply(data, is.numeric, logical(1))]
        stopifnot("`data` has no numeric columns" = length(vars) > 0)
    }
    stopifnot(
        "`vars` must be a non-empty character vector" = is.character(vars) &&
            length(vars) > 0 &&
            !anyNA(vars),
        "`vars` must not contain duplicates" = !anyDuplicated(vars)
    )
    missing_vars <- setdiff(vars, names(data))
    if (length(missing_vars) > 0) {
        stop(
            "Columns not found in `data`: ",
            paste(missing_vars, collapse = ", "),
            call. = FALSE
        )
    }
    not_numeric <- vars[!vapply(data[vars], is.numeric, logical(1))]
    if (length(not_numeric) > 0) {
        stop(
            "Columns must be numeric: ",
            paste(not_numeric, collapse = ", "),
            call. = FALSE
        )
    }
    stopifnot(
        "`log_base` must be a single number greater than 1" = is.numeric(
            log_base
        ) &&
            length(log_base) == 1 &&
            is.finite(log_base) &&
            log_base > 1,
        "`pseudocount` must be a single number >= 0 or \"half_min\"" = (is.numeric(
            pseudocount
        ) &&
            length(pseudocount) == 1 &&
            is.finite(pseudocount) &&
            pseudocount >= 0) ||
            identical(pseudocount, "half_min")
    )
    negative_action <- match.arg(negative_action)

    per_var <- lapply(vars, function(v) {
        .normality_one_var(
            x = as.numeric(data[[v]]),
            variable = v,
            log_base = log_base,
            pseudocount = pseudocount,
            negative_action = negative_action
        )
    })

    results <- dplyr::bind_rows(lapply(per_var, `[[`, "rows"))
    values <- dplyr::bind_rows(lapply(per_var, `[[`, "values"))

    structure(
        list(
            results = results,
            comparison = .normality_comparison(results),
            values = values,
            settings = list(
                vars = vars,
                log_base = log_base,
                pseudocount = pseudocount,
                negative_action = negative_action
            )
        ),
        class = "statplot_normality"
    )
}

#' Change categories used in the comparison table and summary plots
#' @keywords internal
#' @noRd
.normality_change_levels <- c(
    "Within on both",
    "Within log only",
    "Within raw only",
    "Exceeds on both",
    "Not evaluable"
)

#' Kim classes
#' @keywords internal
#' @noRd
.kim_class_levels <- c(
    "Within Kim thresholds",
    "Exceeds Kim thresholds",
    "Not evaluable"
)

#' SPSS-type skewness, excess kurtosis and their standard errors
#'
#' @param x numeric vector without missing or infinite values.
#' @return Named list: skewness, excess_kurtosis, se_skewness, se_kurtosis.
#'   All `NA` when `length(x) < 4` or `x` is constant.
#' @keywords internal
#' @noRd
.kim_moments <- function(x) {
    n <- length(x)
    out <- list(
        skewness = NA_real_,
        excess_kurtosis = NA_real_,
        se_skewness = NA_real_,
        se_kurtosis = NA_real_
    )
    if (n < 4) {
        return(out)
    }
    # g1 and g2 don't depend on the scale of x. Divide by the largest absolute
    # value before centering (so mean(x) can't overflow) and by the largest
    # deviation before taking powers (so d^4 can't overflow).
    x <- x / max(abs(x))
    d <- x - mean(x)
    d_max <- max(abs(d))
    if (!is.finite(d_max) || d_max == 0) {
        return(out)
    }
    d <- d / d_max
    m2 <- mean(d^2)
    g1 <- mean(d^3) / m2^1.5
    g2 <- mean(d^4) / m2^2 - 3
    out$skewness <- g1 * sqrt(n * (n - 1)) / (n - 2)
    out$excess_kurtosis <- (n - 1) / ((n - 2) * (n - 3)) * ((n + 1) * g2 + 6)
    out$se_skewness <- .kim_se_skewness(n)
    out$se_kurtosis <- .kim_se_kurtosis(n)
    out
}

#' @keywords internal
#' @noRd
.kim_se_skewness <- function(n) {
    sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
}

#' @keywords internal
#' @noRd
.kim_se_kurtosis <- function(n) {
    2 * .kim_se_skewness(n) * sqrt((n^2 - 1) / ((n - 3) * (n + 5)))
}

#' Kim's rules as cutoffs on the skewness and excess kurtosis scale
#'
#' |z| > t is the same as |G| > t * SE, so for n <= 300 the cutoff is the
#' threshold times the standard error; for n > 300 it is 2 (skewness) and 4
#' (excess kurtosis).
#'
#' @param n numeric vector of sample sizes.
#' @return List with numeric vectors `skewness` and `kurtosis` (NA for n < 4).
#' @keywords internal
#' @noRd
.kim_cutoffs <- function(n) {
    n <- as.numeric(n)
    ok <- !is.na(n) & n >= 4
    skew <- rep(NA_real_, length(n))
    kurt <- rep(NA_real_, length(n))
    m <- n[ok]
    z <- ifelse(m < 50, 1.96, 3.29)
    skew[ok] <- ifelse(m > 300, 2, z * .kim_se_skewness(m))
    kurt[ok] <- ifelse(m > 300, 4, z * .kim_se_kurtosis(m))
    list(skewness = skew, kurtosis = kurt)
}

#' Apply Kim's sample-size dependent rules
#'
#' @param n number of non-missing values.
#' @param m output of `.kim_moments()`.
#' @return Named list of classification columns.
#' @keywords internal
#' @noRd
.kim_classify <- function(n, m) {
    out <- list(
        size_category = NA_character_,
        criterion = NA_character_,
        skewness_threshold = NA_real_,
        kurtosis_threshold = NA_real_,
        skewness_cutoff = NA_real_,
        kurtosis_cutoff = NA_real_,
        skewness_ratio = NA_real_,
        kurtosis_ratio = NA_real_,
        skewness_flag = NA,
        kurtosis_flag = NA,
        kim_flag = NA,
        kim_class = "Not evaluable"
    )
    if (is.na(m$skewness) || is.na(m$excess_kurtosis)) {
        return(out)
    }
    if (n > 300) {
        out$size_category <- "large"
        out$criterion <- "absolute value"
        out$skewness_threshold <- 2
        out$kurtosis_threshold <- 4
        skew_stat <- abs(m$skewness)
        kurt_stat <- abs(m$excess_kurtosis)
    } else {
        out$size_category <- if (n < 50) "small" else "medium"
        out$criterion <- "z-score"
        threshold <- if (n < 50) 1.96 else 3.29
        out$skewness_threshold <- threshold
        out$kurtosis_threshold <- threshold
        skew_stat <- abs(m$skewness / m$se_skewness)
        kurt_stat <- abs(m$excess_kurtosis / m$se_kurtosis)
    }
    cutoffs <- .kim_cutoffs(n)
    out$skewness_cutoff <- cutoffs$skewness
    out$kurtosis_cutoff <- cutoffs$kurtosis
    out$skewness_ratio <- skew_stat / out$skewness_threshold
    out$kurtosis_ratio <- kurt_stat / out$kurtosis_threshold
    out$skewness_flag <- skew_stat > out$skewness_threshold
    out$kurtosis_flag <- kurt_stat > out$kurtosis_threshold
    out$kim_flag <- out$skewness_flag || out$kurtosis_flag
    out$kim_class <- if (out$kim_flag) {
        "Exceeds Kim thresholds"
    } else {
        "Within Kim thresholds"
    }
    out
}

#' One results row for one variable on one scale
#'
#' @param x numeric values of this scale (may contain NA).
#' @param status character(1) or NULL. If not NULL, the scale was not
#'   evaluated and all statistics are NA.
#' @keywords internal
#' @noRd
.normality_row <- function(
    x,
    variable,
    scale,
    n_missing,
    n_zero,
    n_negative,
    log_base = NA_real_,
    pseudocount = NA_real_,
    shift = NA_real_,
    status = NULL
) {
    x <- x[!is.na(x)]
    n <- length(x)
    if (is.null(status)) {
        status <- if (n == 0) {
            "all values missing"
        } else if (any(!is.finite(x))) {
            "infinite values"
        } else if (n < 4) {
            "too few non-missing values (n < 4)"
        } else if (all(x == x[1])) {
            "constant values"
        } else {
            "ok"
        }
    }
    ok_values <- status %in% c("ok", "constant values", "too few non-missing values (n < 4)")
    m <- if (status == "ok") .kim_moments(x) else .kim_moments(numeric(0))
    cls <- .kim_classify(n, m)
    num_or_na <- function(f) if (ok_values && n > 0) f(x) else NA_real_
    sd_x <- if (ok_values && n > 1) stats::sd(x) else NA_real_
    dplyr::tibble(
        variable = variable,
        scale = scale,
        n = n,
        n_missing = n_missing,
        n_zero = n_zero,
        n_negative = n_negative,
        mean = num_or_na(mean),
        median = num_or_na(stats::median),
        sd = sd_x,
        min = num_or_na(min),
        max = num_or_na(max),
        skewness = m$skewness,
        excess_kurtosis = m$excess_kurtosis,
        se_skewness = m$se_skewness,
        se_kurtosis = m$se_kurtosis,
        z_skewness = m$skewness / m$se_skewness,
        z_kurtosis = m$excess_kurtosis / m$se_kurtosis,
        size_category = cls$size_category,
        criterion = cls$criterion,
        skewness_threshold = cls$skewness_threshold,
        kurtosis_threshold = cls$kurtosis_threshold,
        skewness_cutoff = cls$skewness_cutoff,
        kurtosis_cutoff = cls$kurtosis_cutoff,
        skewness_ratio = cls$skewness_ratio,
        kurtosis_ratio = cls$kurtosis_ratio,
        skewness_flag = cls$skewness_flag,
        kurtosis_flag = cls$kurtosis_flag,
        kim_flag = cls$kim_flag,
        kim_class = cls$kim_class,
        log_base = log_base,
        pseudocount = pseudocount,
        shift = shift,
        status = status
    )
}

#' Raw and log rows (and plotting values) for one variable
#' @keywords internal
#' @noRd
.normality_one_var <- function(
    x,
    variable,
    log_base,
    pseudocount,
    negative_action
) {
    n_missing <- sum(is.na(x))
    x_obs <- x[!is.na(x)]
    n_zero <- sum(x_obs == 0)
    n_negative <- sum(x_obs < 0)
    common <- list(
        variable = variable,
        n_missing = n_missing,
        n_zero = n_zero,
        n_negative = n_negative
    )

    raw_row <- do.call(.normality_row, c(list(x = x, scale = "raw"), common))

    # Log scale
    log_status <- NULL
    shift <- NA_real_
    pc <- NA_real_
    log_x <- rep(NA_real_, length(x))
    if (length(x_obs) == 0) {
        log_status <- "all values missing"
    } else if (any(!is.finite(x_obs))) {
        log_status <- "log skipped: infinite values"
    } else if (n_negative > 0 && negative_action == "skip") {
        log_status <- "log skipped: negative values (use negative_action = 'shift')"
    } else {
        shift <- if (n_negative > 0) -min(x_obs) else 0
        shifted <- x + shift
        if (identical(pseudocount, "half_min")) {
            positive <- shifted[!is.na(shifted) & shifted > 0]
            if (length(positive) == 0) {
                log_status <- "log skipped: no positive values for pseudocount = 'half_min'"
            } else {
                pc <- min(positive) / 2
            }
        } else {
            pc <- pseudocount
        }
        if (is.null(log_status)) {
            log_x <- log(shifted + pc, base = log_base)
            if (any(!is.finite(log_x[!is.na(log_x)]))) {
                log_status <- if (pc == 0) {
                    "log skipped: zero values with pseudocount = 0"
                } else {
                    "log skipped: non-finite values after transformation"
                }
                log_x <- rep(NA_real_, length(x))
            }
        }
    }
    log_row <- do.call(
        .normality_row,
        c(
            list(
                x = if (is.null(log_status)) log_x else numeric(0),
                scale = "log",
                log_base = log_base,
                pseudocount = pc,
                shift = shift,
                status = log_status
            ),
            common
        )
    )
    if (!is.null(log_status)) {
        log_row$n <- length(x_obs)
    }

    values <- dplyr::bind_rows(
        if (raw_row$status %in% c("ok", "constant values", "too few non-missing values (n < 4)")) {
            dplyr::tibble(variable = variable, scale = "raw", value = x_obs)
        },
        if (is.null(log_status)) {
            dplyr::tibble(
                variable = variable,
                scale = "log",
                value = log_x[!is.na(log_x)]
            )
        }
    )
    list(rows = dplyr::bind_rows(raw_row, log_row), values = values)
}

#' Wide raw-vs-log comparison table
#' @keywords internal
#' @noRd
.normality_comparison <- function(results) {
    cols <- c(
        "skewness",
        "excess_kurtosis",
        "skewness_ratio",
        "kurtosis_ratio",
        "skewness_flag",
        "kurtosis_flag",
        "kim_class",
        "status"
    )
    raw <- results[
        results$scale == "raw",
        c("variable", "n", "n_missing", "skewness_cutoff", "kurtosis_cutoff", cols)
    ]
    log <- results[results$scale == "log", c("variable", cols)]
    names(raw)[names(raw) %in% cols] <- paste0(cols, "_raw")
    names(log)[names(log) %in% cols] <- paste0(cols, "_log")
    out <- dplyr::left_join(raw, log, by = "variable")
    exceeds_raw <- out$kim_class_raw == "Exceeds Kim thresholds"
    exceeds_log <- out$kim_class_log == "Exceeds Kim thresholds"
    change <- dplyr::case_when(
        out$kim_class_raw == "Not evaluable" |
            out$kim_class_log == "Not evaluable" ~ "Not evaluable",
        exceeds_raw & exceeds_log ~ "Exceeds on both",
        exceeds_raw ~ "Within log only",
        exceeds_log ~ "Within raw only",
        TRUE ~ "Within on both"
    )
    out$change <- factor(change, levels = .normality_change_levels)
    out[, c(
        "variable",
        "n",
        "n_missing",
        "skewness_raw",
        "skewness_log",
        "excess_kurtosis_raw",
        "excess_kurtosis_log",
        "skewness_ratio_raw",
        "skewness_ratio_log",
        "kurtosis_ratio_raw",
        "kurtosis_ratio_log",
        "skewness_cutoff",
        "kurtosis_cutoff",
        "skewness_flag_raw",
        "skewness_flag_log",
        "kurtosis_flag_raw",
        "kurtosis_flag_log",
        "kim_class_raw",
        "kim_class_log",
        "change",
        "status_raw",
        "status_log"
    )]
}

#' Print a normality screening summary
#'
#' @param x A `statplot_normality` object from [check_normality()].
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
print.statplot_normality <- function(x, ...) {
    res <- x$results
    s <- x$settings
    pc <- if (is.character(s$pseudocount)) {
        "half of smallest positive value"
    } else {
        format(s$pseudocount)
    }
    cat("<statplot_normality> Kim (2013) skewness/kurtosis screening\n")
    cat(sprintf(
        "%d variable(s); log scale: log(x + %s, base = %s), negative values: %s\n\n",
        length(s$vars),
        pc,
        format(signif(s$log_base, 4)),
        s$negative_action
    ))
    tab <- table(
        factor(res$kim_class, levels = .kim_class_levels),
        factor(res$scale, levels = c("raw", "log"))
    )
    print(tab)
    cat("\nRaw vs log:\n")
    print(table(x$comparison$change))
    cat(
        "\nKim's rules are screening heuristics: being within the thresholds",
        "does not show normality.\nSee $results (one row per variable and scale) and $comparison",
        "(raw vs log), or plot_normality() / plot_normality_summary().\n"
    )
    invisible(x)
}
