#' Plot Multiverse Analysis
#'
#' @description Combines density plot and heatmap strips into one plot
#' for a given use case (hurricane, beauty, etc.).
#'
#' @param use_case String. Name of dataset to use ("hurricane" or "beauty").
#' @param output_path Optional file path to save the plot as PNG.
#' @param nbins Integer. Number of bins for heatmap (default = 120).
#'
#' @return A ggplot object (combined).
#' @export
#'
#' @examples
#' # plot_multiverse("hurricane")
plot_multiverse <- function(use_case = "hurricane", output_path = NULL, nbins = 120L) {
  source("prep_data.R")
  lst <- prep_data(use_case)
  df <- lst[[1]]
  outcome_var <- lst[[2]]
  outcome_var_label <- lst[[3]]
  strip_vars <- lst[[4]]
  variable_labels <- lst[[5]]

  p_top <- generate_density_plot(df, outcome_var, outcome_var_label)
  p_bot <- generate_heatmap_strips(df, outcome_var, strip_vars, variable_labels, nbins = nbins, outcome_label = outcome_var_label)

  density_ratio <- 0.5
  strip_levels <- sapply(strip_vars, function(var) nlevels(df[[var]]))
  total_strip_levels <- sum(strip_levels)
  heights_vector <- c(density_ratio * total_strip_levels, strip_levels + 1)
  h_top <- heights_vector[1]
  h_bot <- sum(heights_vector[-1])

  if (requireNamespace("patchwork", quietly = TRUE)) {
    p_all <- p_top / p_bot + patchwork::plot_layout(heights = c(h_top, h_bot))
  } else if (requireNamespace("cowplot", quietly = TRUE)) {
    p_all <- cowplot::plot_grid(p_top, p_bot, ncol = 1, rel_heights = c(h_top, h_bot))
  } else {
    p_all <- p_top
  }

  if (!is.null(output_path)) {
    ggplot2::ggsave(filename = output_path, plot = p_all, width = 11.50, height = 6.12, units = "in", dpi = 300)
  }
  p_all
}
