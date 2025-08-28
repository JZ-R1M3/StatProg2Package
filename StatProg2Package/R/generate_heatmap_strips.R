#' Generate Heatmap Strips
#'
#' @description Creates heatmap strips showing how outcome values vary
#' across analytical decision variables.
#'
#' @param dat A data.frame containing the outcome variable and decision variables.
#' @param outcome_var String. Name of the outcome variable column.
#' @param strip_vars Character vector. Names of decision variables.
#' @param variable_labels Named vector. Labels for decision variables.
#' @param nbins Integer. Number of bins for outcome values (default = 120).
#' @param outcome_label String. Label for x-axis (default = outcome_var).
#'
#' @return A ggplot object.
#' @export
#' @examples
#' # generate_heatmap_strips(df, "edif", c("k1","k2"), variable_labels)
generate_heatmap_strips <- function(dat, outcome_var, strip_vars, variable_labels,
                                    nbins = 120L, outcome_label = NULL) {
  if (is.null(outcome_label)) outcome_label <- outcome_var


  strip_vars <- intersect(strip_vars, names(dat))
  if (length(strip_vars) == 0L) stop("No valid strip_vars present in data.")


  panels <- lapply(strip_vars, function(v) {
    x   <- dat[[outcome_var]]
    lvl <- dat[[v]]
    ok  <- !is.na(x) & !is.na(lvl)
    if (!any(ok)) return(NULL)

    x   <- as.numeric(x[ok])
    lvl <- as.factor(lvl[ok])

    rng <- range(x, na.rm = TRUE)
    if (!is.finite(rng[1]) || !is.finite(rng[2]) || rng[1] == rng[2]) {
      x_center <- rep(if (is.finite(rng[1])) rng[1] else 0, length(x))
    } else {
      brks    <- seq(rng[1], rng[2], length.out = as.integer(nbins) + 1L)
      centers <- (head(brks, -1L) + tail(brks, -1L)) / 2
      bin_id  <- cut(x, breaks = brks, include.lowest = TRUE,
                     right = FALSE, labels = FALSE)
      x_center <- centers[bin_id]
    }

    dfp <- data.frame(level = lvl, x_center = x_center, stringsAsFactors = FALSE)

    # 聚合计数（每 level × x_center）
    tab <- as.data.frame(table(dfp$level, dfp$x_center), stringsAsFactors = FALSE)
    names(tab) <- c("level", "x_center", "n")
    tab$level    <- as.factor(tab$level)
    tab$x_center <- as.numeric(tab$x_center)
    tab$n        <- as.numeric(tab$n)

    # 按 level 的加权均值（权重 = n）来排序
    split_tab <- split(tab, tab$level)
    wmean <- sapply(split_tab, function(d) stats::weighted.mean(d$x_center, w = d$n))
    lvl_order <- names(sort(wmean, decreasing = TRUE))

    disp <- if (v %in% names(variable_labels)) variable_labels[[v]] else v
    tab$decision_var_label <- disp
    tab$level <- factor(tab$level, levels = lvl_order)

    tab[, c("decision_var_label", "level", "x_center", "n")]
  })

  panels <- Filter(Negate(is.null), panels)
  if (length(panels) == 0L) stop("All panels are empty after filtering.")

  all_panels <- do.call(rbind, panels)
  y_limits  <- rev(levels(all_panels$level))

  ggplot2::ggplot(all_panels, ggplot2::aes(x = x_center, y = level, fill = n)) +
    ggplot2::geom_tile(height = 0.9) +
    ggplot2::facet_grid(decision_var_label ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_y_discrete(limits = y_limits) +
    ggplot2::scale_fill_viridis_c(option = "C", direction = -1) +
    ggplot2::labs(x = outcome_label, y = NULL, fill = "Runs") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      strip.text.y    = ggplot2::element_text(face = "bold"),
      panel.spacing.y = grid::unit(6, "pt"),
      legend.position = "right"
    )
}
