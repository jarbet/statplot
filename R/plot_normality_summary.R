#' Overview of Kim (2013) normality screening across many variables
#'
#' Summarize the results of [check_normality()] for all variables: how many
#' are within Kim's thresholds on each scale, how skewness and excess kurtosis change from the raw to the log scale, and
#' which variables are the most extreme.
#'
#' **Categories** (`change_bar`). "Within log only" means the raw scale
#' exceeds the thresholds and the log scale is within them; "Within raw only"
#' is the reverse. This is only a change in classification, not proof that
#' one scale is better (see [check_normality()]). Variables where either
#' scale is not evaluable (e.g. negative values, constant, n < 4) are counted
#' as "Not evaluable".
#'
#' **Kim's thresholds in the plots** (`boxplots`, `top_variables`). Kim's
#' rules depend on sample size. For n <= 300 the rule \eqn{|z| > t} is the
#' same as \eqn{|statistic| > t \cdot SE}, so each variable has a cutoff on the
#' skewness and excess kurtosis scale that depends only on its n (columns
#' `skewness_cutoff` and `kurtosis_cutoff` of `x$comparison`). For n > 300
#' the cutoffs are 2 and 4. Note the jump at n = 300: the z-based cutoff for
#' skewness is about 0.46 at n = 300 and the absolute cutoff 2 at n = 301, so
#' Kim's large-sample rule is much more lenient. In `top_variables` each
#' variable's own cutoffs are drawn as short dashed lines on its row (they
#' join into one dashed line when the variables have the same n). In
#' `boxplots` all
#' variables share one panel, so the dashed lines use the cutoffs for the
#' median n; when n differs between variables (e.g. because of missing
#' values) the caption gives the range of n.
#'
#' Skewness and excess kurtosis axes use a pseudo-log scale (linear between
#' -1 and 1, logarithmic beyond), so that a few extreme values don't squash
#' the rest. `boxplots` and `top_variables` only include variables that are
#' evaluable on both scales, so the raw and log scales contain the same
#' variables.
#'
#' @param x A `statplot_normality` object from [check_normality()].
#' @param top_n integer(1). Maximum number of variables shown in each of the
#'   four panels of `top_variables`. Default 10.
#' @return A list of plots:
#' \describe{
#'   \item{change_bar}{Bar chart of the number of variables in each category
#'     ("Within on both", "Within log only", "Within raw only", "Exceeds on
#'     both", "Not evaluable").}
#'   \item{boxplots}{Violin plots with boxplots and one point per variable
#'     for skewness and excess kurtosis on the raw and log scales, with
#'     Kim's thresholds as dashed lines.}
#'   \item{top_variables}{A 2 x 2 grid: skewness (top row) and excess
#'     kurtosis (bottom row); variables whose value is closer to 0 on the log
#'     scale (left, green arrows) and further from 0 (right, red arrows).
#'     Each panel shows up to `top_n` variables with the largest change in
#'     absolute value, \eqn{||raw| - |log||}: the left panels show the
#'     variables that moved furthest toward 0, the right panels those that
#'     moved furthest away from 0. Dashed lines show Kim's thresholds for
#'     each variable's n. An arrow goes from the raw value (open circle) to the
#'     log value. Panels in a row
#'     share the x-axis. Pass the names to [plot_normality()] to look at the
#'     variables.}
#' }
#' @seealso [check_normality()], [plot_normality()]
#' @examples
#' ggplot2::theme_set(theme_bw2())
#' set.seed(1)
#' d <- as.data.frame(cbind(
#'   matrix(rnorm(100 * 20, mean = 10), ncol = 20),
#'   matrix(rlnorm(100 * 20), ncol = 20),
#'   matrix(rexp(100 * 20), ncol = 20),
#'   matrix(rlnorm(100 * 10, sdlog = 2), ncol = 10),
#'   matrix(rpois(100 * 10, lambda = 0.5), ncol = 10)
#' ))
#' res <- check_normality(d)
#' p <- plot_normality_summary(res)
#' p$change_bar
#' p$boxplots
#' p$top_variables
#' @export
plot_normality_summary <- function(x, top_n = 10) {
    stopifnot(
        "`x` must be the result of check_normality()" = inherits(
            x,
            "statplot_normality"
        ),
        "`top_n` must be a single positive whole number" = is.numeric(top_n) &&
            length(top_n) == 1 &&
            is.finite(top_n) &&
            top_n >= 1 &&
            top_n == round(top_n)
    )
    cmp <- x$comparison
    log_label <- .normality_log_label(x$settings)
    scale_labels <- c("Raw", log_label)
    scale_colors <- stats::setNames(c("grey45", "#e24d8b"), scale_labels)

    list(
        change_bar = .normality_change_bar(cmp, log_label),
        boxplots = .normality_stat_boxplots(cmp, scale_labels, scale_colors),
        top_variables = .normality_top_variables(cmp, log_label, top_n)
    )
}

#' Colors of the change categories
#' @keywords internal
#' @noRd
.normality_change_colors <- c(
    "Within on both" = "#257de0",
    "Within log only" = "#00b894",
    "Within raw only" = "#f47230",
    "Exceeds on both" = "#f2a600",
    "Not evaluable" = "grey60"
)

#' Colors for "log closer to 0" (improved) / "further from 0" (worse)
#' @keywords internal
#' @noRd
.normality_direction_colors <- c(
    "Log closer to 0" = "#0aac23",
    "Log further from 0" = "#dc3c3d"
)

#' Line break for captions: "<br>" if the active theme renders captions as
#' markdown (e.g. theme_bw2()), otherwise "\n"
#' @keywords internal
#' @noRd
.normality_br <- function() {
    if (inherits(ggplot2::theme_get()$plot.caption, "element_markdown")) {
        "<br>"
    } else {
        "\n"
    }
}

#' Placeholder plot when there is nothing to show
#' @keywords internal
#' @noRd
.normality_empty_plot <- function(
    title,
    label = "No variables evaluable\non both scales"
) {
    ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0, y = 0, label = label) +
        ggplot2::labs(title = title, x = NULL, y = NULL) +
        ggplot2::theme(
            axis.text = ggplot2::element_blank(),
            axis.ticks = ggplot2::element_blank()
        )
}

#' Pseudo-log scale for skewness / kurtosis axes
#' @keywords internal
#' @noRd
.normality_pseudo_log <- function(axis = c("x", "y")) {
    axis <- match.arg(axis)
    breaks <- c(
        -100, -50, -20, -10, -5, -2, -1, 0, 1, 2, 5, 10, 20, 50, 100, 200, 500
    )
    fun <- if (axis == "x") {
        ggplot2::scale_x_continuous
    } else {
        ggplot2::scale_y_continuous
    }
    fun(transform = scales::transform_pseudo_log(sigma = 1), breaks = breaks)
}

#' Rows of the comparison table evaluable on both scales
#' @keywords internal
#' @noRd
.normality_paired <- function(cmp) {
    cmp[!is.na(cmp$skewness_raw) & !is.na(cmp$skewness_log), ]
}

#' Variables evaluable on both scales, in long format (one row per variable,
#' scale and statistic)
#' @keywords internal
#' @noRd
.normality_paired_long <- function(cmp, scale_labels) {
    paired <- .normality_paired(cmp)
    if (nrow(paired) == 0) {
        return(NULL)
    }
    k <- nrow(paired)
    out <- data.frame(
        variable = rep(paired$variable, 4),
        scale = rep(rep(scale_labels, each = k), 2),
        statistic = rep(c("Skewness", "Excess kurtosis"), each = 2 * k),
        value = c(
            paired$skewness_raw,
            paired$skewness_log,
            paired$excess_kurtosis_raw,
            paired$excess_kurtosis_log
        )
    )
    out$scale <- factor(out$scale, levels = scale_labels)
    out$statistic <- factor(
        out$statistic,
        levels = c("Skewness", "Excess kurtosis")
    )
    out
}

#' @keywords internal
#' @noRd
.normality_change_bar <- function(cmp, log_label) {
    counts <- as.data.frame(table(change = cmp$change), responseName = "n")
    ggplot2::ggplot(
        counts,
        ggplot2::aes(x = .data$change, y = .data$n, fill = .data$change)
    ) +
        ggplot2::geom_col(width = 0.7, show.legend = FALSE) +
        ggplot2::geom_text(ggplot2::aes(label = .data$n), vjust = -0.4) +
        ggplot2::scale_fill_manual(values = .normality_change_colors) +
        ggplot2::scale_y_continuous(
            expand = ggplot2::expansion(mult = c(0, 0.1))
        ) +
        ggplot2::labs(
            x = NULL,
            y = "Number of variables",
            title = paste0("Kim (2013) thresholds: raw vs ", log_label),
            caption = paste(
                "\"Within log only\": exceeds on the raw scale, within on",
                "the log scale."
            )
        )
}

#' Text describing the dashed threshold lines for a set of sample sizes
#' @keywords internal
#' @noRd
.normality_cutoff_caption <- function(n) {
    n_used <- stats::median(n)
    if (length(unique(n)) == 1) {
        return(paste0("Dashed lines: Kim's thresholds for n = ", n_used, "."))
    }
    paste0(
        "Dashed lines: Kim's thresholds for the median n (",
        n_used,
        "); n varies from ",
        min(n),
        " to ",
        max(n),
        ", so thresholds differ between variables."
    )
}

#' @keywords internal
#' @noRd
.normality_stat_boxplots <- function(cmp, scale_labels, scale_colors) {
    title <- "Skewness and excess kurtosis across variables"
    long <- .normality_paired_long(cmp, scale_labels)
    if (is.null(long)) {
        return(.normality_empty_plot(title))
    }
    n <- .normality_paired(cmp)$n
    cut <- .kim_cutoffs(stats::median(n))
    lines <- data.frame(
        statistic = factor(
            rep(c("Skewness", "Excess kurtosis"), each = 2),
            levels = c("Skewness", "Excess kurtosis")
        ),
        y = c(-cut$skewness, cut$skewness, -cut$kurtosis, cut$kurtosis)
    )
    ggplot2::ggplot(
        long,
        ggplot2::aes(x = .data$scale, y = .data$value)
    ) +
        ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
        ggplot2::geom_hline(
            data = lines,
            ggplot2::aes(yintercept = .data$y),
            linetype = "dashed",
            colour = "grey30"
        ) +
        ggplot2::geom_violin(
            ggplot2::aes(fill = .data$scale),
            alpha = 0.25,
            colour = NA,
            scale = "width",
            width = 0.8,
            show.legend = FALSE
        ) +
        ggplot2::geom_point(
            ggplot2::aes(colour = .data$scale),
            position = ggplot2::position_jitter(
                width = 0.12,
                height = 0,
                seed = 1
            ),
            size = 1,
            alpha = 0.4,
            show.legend = FALSE
        ) +
        ggplot2::geom_boxplot(
            outlier.shape = NA,
            width = 0.18,
            fill = NA,
            linewidth = 0.6
        ) +
        ggplot2::scale_fill_manual(values = scale_colors) +
        ggplot2::scale_colour_manual(values = scale_colors) +
        .normality_pseudo_log("y") +
        ggplot2::facet_wrap(
            ggplot2::vars(.data$statistic),
            scales = "free_y"
        ) +
        ggplot2::labs(
            title = title,
            x = NULL,
            y = NULL,
            caption = paste0(
                "One point per variable (",
                length(n),
                " of ",
                nrow(cmp),
                " evaluable on both scales). Pseudo-log axis.",
                .normality_br(),
                .normality_cutoff_caption(n)
            )
        )
}

#' One lollipop panel: raw -> log arrows for one statistic and direction
#'
#' @param direction "Log closer to 0" or "Log further from 0".
#' @param xlim x-axis limits shared by the panels of one statistic.
#' @keywords internal
#' @noRd
.normality_top_panel <- function(paired, stat, direction, top_n, xlim, title) {
    raw <- paired[[paste0(stat, "_raw")]]
    log <- paired[[paste0(stat, "_log")]]
    cutoff <- if (stat == "skewness") {
        paired$skewness_cutoff
    } else {
        paired$kurtosis_cutoff
    }
    # Positive = log closer to 0
    gain <- abs(raw) - abs(log)
    idx <- if (direction == "Log closer to 0") {
        which(gain > 0)
    } else {
        which(gain <= 0)
    }
    if (length(idx) == 0) {
        return(.normality_empty_plot(title, "No variables"))
    }
    idx <- idx[order(abs(gain[idx]), decreasing = TRUE)]
    keep <- idx[seq_len(min(top_n, length(idx)))]
    vars <- paired$variable[keep]
    # Numeric rows (largest change at the top) so each variable's own
    # threshold can be drawn as a dashed segment spanning its row
    k <- length(vars)
    d <- data.frame(
        variable = vars,
        y = rev(seq_len(k)),
        raw = raw[keep],
        log = log[keep],
        cutoff = cutoff[keep]
    )
    thresholds <- data.frame(
        x = c(-d$cutoff, d$cutoff),
        y = rep(d$y, 2)
    )
    ggplot2::ggplot(d, ggplot2::aes(y = .data$y)) +
        ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
        ggplot2::geom_segment(
            data = thresholds,
            ggplot2::aes(
                x = .data$x,
                xend = .data$x,
                y = .data$y - 0.5,
                yend = .data$y + 0.5
            ),
            linetype = "dashed",
            colour = "grey40"
        ) +
        ggplot2::geom_segment(
            ggplot2::aes(x = .data$raw, xend = .data$log, yend = .data$y),
            colour = .normality_direction_colors[[direction]],
            linewidth = 0.8,
            arrow = grid::arrow(
                length = grid::unit(0.08, "inches"),
                type = "closed"
            )
        ) +
        ggplot2::geom_point(
            ggplot2::aes(x = .data$raw),
            shape = 21,
            size = 2.2,
            fill = "white",
            colour = "grey30"
        ) +
        .normality_pseudo_log("x") +
        ggplot2::scale_y_continuous(
            breaks = d$y,
            labels = d$variable,
            expand = ggplot2::expansion(add = 0.6)
        ) +
        ggplot2::coord_cartesian(xlim = xlim) +
        ggplot2::labs(title = title, x = NULL, y = NULL) +
        ggplot2::theme(panel.grid.minor.y = ggplot2::element_blank())
}

#' @keywords internal
#' @noRd
.normality_top_variables <- function(cmp, log_label, top_n) {
    title <- "Largest changes from raw to log"
    paired <- .normality_paired(cmp)
    if (nrow(paired) == 0) {
        return(.normality_empty_plot(title))
    }
    panels <- list()
    for (stat in c("skewness", "excess_kurtosis")) {
        label <- if (stat == "skewness") "Skewness" else "Excess kurtosis"
        cutoff <- if (stat == "skewness") {
            paired$skewness_cutoff
        } else {
            paired$kurtosis_cutoff
        }
        values <- c(
            paired[[paste0(stat, "_raw")]],
            paired[[paste0(stat, "_log")]],
            cutoff,
            -cutoff
        )
        xlim <- range(values, na.rm = TRUE)
        for (direction in names(.normality_direction_colors)) {
            panels[[length(panels) + 1]] <- .normality_top_panel(
                paired,
                stat,
                direction,
                top_n,
                xlim,
                paste0(label, ": ", tolower(direction))
            )
        }
    }
    patchwork::wrap_plots(panels, ncol = 2) +
        patchwork::plot_annotation(
            title = title,
            caption = paste0(
                "Each panel: the ",
                top_n,
                " variables whose absolute value changed most from raw to ",
                "log, toward 0 (left) or away from 0 (right).",
                .normality_br(),
                "Arrows go from raw (open circle) to ",
                log_label,
                ". Pseudo-log axis.",
                .normality_br(),
                "Dashed lines: Kim's threshold for each variable's n ",
                "(values beyond them exceed the threshold)."
            )
        )
}
