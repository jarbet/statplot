#' Plot the distribution of variables on the raw and log scales
#'
#' For each variable checked by [check_normality()], draw a histogram with a
#' fitted normal density and a normal Q-Q plot, on the raw scale (top row) and
#' the log scale (bottom row). Next to each row, a text panel shows n,
#' skewness, excess kurtosis, the Kim (2013) rule that applies to that sample
#' size, and the result: "Exceeds thresholds" (red) or "Within thresholds"
#' (green). If a scale could not be evaluated (e.g. the log scale
#' of a variable with negative values), its row shows the reason instead.
#'
#' The plots are returned as a named list, so many variables can be shown one
#' per tab with [quarto_html_tabset_list()] instead of in one huge figure.
#' Draw each plot about 9 x 6 inches.
#'
#' @param x A `statplot_normality` object from [check_normality()].
#' @param vars character. Variables to plot. Default `NULL` plots all
#'   variables in `x` (with a message if there are more than 20).
#' @param bins integer(1). Number of histogram bins. Default 30.
#' @return A named list of patchwork objects, one per variable.
#' @seealso [check_normality()], [plot_normality_summary()]
#' @examples
#' ggplot2::theme_set(theme_bw2())
#' set.seed(1)
#' d <- data.frame(normal = rnorm(100), lognormal = rlnorm(100),
#'                 change = rnorm(100))
#' res <- check_normality(d)
#' plots <- plot_normality(res)
#' plots$lognormal
#' plots$change # log scale skipped: negative values
#'
#' # In a Quarto chunk with `#| results: asis`, one tab per variable:
#' # quarto_html_tabset_list(plots, tabset_div = TRUE)
#' @export
plot_normality <- function(x, vars = NULL, bins = 30) {
    stopifnot(
        "`x` must be the result of check_normality()" = inherits(
            x,
            "statplot_normality"
        ),
        "`bins` must be a single positive whole number" = is.numeric(bins) &&
            length(bins) == 1 &&
            is.finite(bins) &&
            bins >= 1 &&
            bins == round(bins)
    )
    all_vars <- x$settings$vars
    if (is.null(vars)) {
        vars <- all_vars
        if (length(vars) > 20) {
            message(
                "Plotting ",
                length(vars),
                " variables; use `vars` to choose a subset."
            )
        }
    }
    stopifnot(
        "`vars` must be a non-empty character vector" = is.character(vars) &&
            length(vars) > 0 &&
            !anyNA(vars)
    )
    unknown <- setdiff(vars, all_vars)
    if (length(unknown) > 0) {
        stop(
            "Variables not in `x`: ",
            paste(unknown, collapse = ", "),
            call. = FALSE
        )
    }

    log_label <- .normality_log_label(x$settings)
    plots <- lapply(vars, function(v) {
        rows <- lapply(c("raw", "log"), function(s) {
            res <- x$results[x$results$variable == v & x$results$scale == s, ]
            vals <- x$values$value[x$values$variable == v & x$values$scale == s]
            title <- if (s == "raw") "Raw" else log_label
            .normality_plot_row(vals, res, title, bins)
        })
        patchwork::wrap_plots(rows, ncol = 1) +
            patchwork::plot_annotation(title = v)
    })
    stats::setNames(plots, vars)
}

#' Label of the log scale, e.g. "log2(x + half min)"
#' @keywords internal
#' @noRd
.normality_log_label <- function(settings) {
    base <- settings$log_base
    fun <- if (isTRUE(all.equal(base, 2))) {
        "log2"
    } else if (isTRUE(all.equal(base, 10))) {
        "log10"
    } else if (isTRUE(all.equal(base, exp(1)))) {
        "ln"
    } else {
        paste0("log", format(signif(base, 3)))
    }
    pc <- if (is.character(settings$pseudocount)) {
        "half min"
    } else {
        format(settings$pseudocount)
    }
    inner <- if (identical(settings$pseudocount, 0)) "x" else paste0("x + ", pc)
    if (settings$negative_action == "shift") {
        inner <- paste0(inner, " [+ shift]")
    }
    paste0(fun, "(", inner, ")")
}

#' Text describing the statistics of one results row
#' @keywords internal
#' @noRd
.normality_stats_text <- function(res) {
    n_line <- paste0(
        "n = ",
        res$n,
        if (res$n_missing > 0) paste0(" (", res$n_missing, " missing)")
    )
    if (res$scale == "log" && !is.na(res$shift) && res$shift != 0) {
        n_line <- paste0(n_line, "\nshift = ", signif(res$shift, 3))
    }
    if (res$scale == "log" && !is.na(res$pseudocount)) {
        n_line <- paste0(n_line, "\npseudocount = ", signif(res$pseudocount, 3))
    }
    if (res$status != "ok") {
        return(paste0(
            n_line,
            "\n\nNot evaluable:\n",
            paste(strwrap(res$status, width = 28), collapse = "\n")
        ))
    }
    f <- function(z) formatC(z, format = "f", digits = 2)
    stats_lines <- paste0(
        "Skewness = ",
        f(res$skewness),
        "\nExcess kurtosis = ",
        f(res$excess_kurtosis)
    )
    if (res$criterion == "z-score") {
        stats_lines <- paste0(
            stats_lines,
            "\nz skewness = ",
            f(res$z_skewness),
            "\nz kurtosis = ",
            f(res$z_kurtosis)
        )
        rule <- paste0(
            "Rule (",
            if (res$size_category == "small") "n < 50" else "n 50-300",
            "):\n|z| > ",
            res$skewness_threshold
        )
    } else {
        rule <- "Rule (n > 300):\n|skewness| > 2 or\n|excess kurtosis| > 4"
    }
    paste0(n_line, "\n", stats_lines, "\n\n", rule)
}

#' Short result label and color for the text panel (NULL if not evaluable)
#' @keywords internal
#' @noRd
.normality_result_label <- function(res) {
    if (is.na(res$kim_flag)) {
        return(NULL)
    }
    if (res$kim_flag) {
        list(label = "Exceeds thresholds", colour = "#dc3c3d")
    } else {
        list(label = "Within thresholds", colour = "#006c10")
    }
}

#' Text panel: statistics, then the result in bold red/green below them
#' @keywords internal
#' @noRd
.normality_text_grob <- function(res) {
    x <- grid::unit(0.05, "npc")
    main <- grid::textGrob(
        .normality_stats_text(res),
        x = x,
        hjust = 0,
        gp = grid::gpar(fontsize = 9)
    )
    result <- .normality_result_label(res)
    if (is.null(result)) {
        return(main)
    }
    # Centre the stats text and the result line together as one block
    line <- grid::unit(1.2, "lines")
    main$y <- grid::unit(0.5, "npc") + 0.5 * line
    result_grob <- grid::textGrob(
        result$label,
        x = x,
        y = grid::unit(0.5, "npc") - 0.5 * grid::grobHeight(main),
        hjust = 0,
        vjust = 1,
        gp = grid::gpar(fontsize = 9, fontface = "bold", col = result$colour)
    )
    grid::grobTree(main, result_grob)
}

#' One row of the per-variable plot: histogram | Q-Q | text
#' @keywords internal
#' @noRd
.normality_plot_row <- function(vals, res, title, bins) {
    text_panel <- patchwork::wrap_elements(full = .normality_text_grob(res))
    if (length(vals) == 0) {
        empty <- patchwork::wrap_elements(
            full = grid::textGrob(
                paste0(title, ": not shown\n(", res$status, ")"),
                gp = grid::gpar(fontsize = 10)
            )
        )
        return(patchwork::wrap_plots(
            empty,
            text_panel,
            widths = c(2, 0.8)
        ))
    }
    d <- data.frame(value = vals)
    hist <- ggplot2::ggplot(d, ggplot2::aes(x = .data$value)) +
        ggplot2::geom_histogram(
            ggplot2::aes(y = ggplot2::after_stat(density)),
            bins = bins,
            fill = "grey75",
            colour = "white"
        ) +
        ggplot2::labs(title = title, x = NULL, y = "Density")
    # sd() is NA for a single value; draw the normal reference only when the
    # spread is defined and positive.
    sd_vals <- stats::sd(vals)
    has_spread <- is.finite(sd_vals) && sd_vals > 0
    if (has_spread) {
        hist <- hist +
            ggplot2::stat_function(
                fun = stats::dnorm,
                args = list(mean = mean(vals), sd = sd_vals),
                colour = "#257de0",
                linewidth = 0.8
            )
    }
    qq <- ggplot2::ggplot(d, ggplot2::aes(sample = .data$value)) +
        ggplot2::stat_qq(size = 1, alpha = 0.6) +
        ggplot2::labs(
            title = "Normal Q-Q",
            x = "Theoretical quantiles",
            y = "Sample quantiles"
        )
    if (has_spread) {
        qq <- qq + ggplot2::stat_qq_line(colour = "#257de0", linewidth = 0.8)
    }
    patchwork::wrap_plots(hist, qq, text_panel, widths = c(1, 1, 0.8))
}
