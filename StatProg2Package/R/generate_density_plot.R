#' Generate Density Plot
#'
#' @param data A dataframe with outcome variable
#' @param outcome_var String, name of the outcome variable
#' @param outcome_var_label String, label for the outcome variable
#'
#' @return A ggplot object
#' @export
#' @examples
#' generate_density_plot(df, "edif", "Excess Fatalities")
generate_density_plot <- function(data, outcome_var, outcome_var_label) {
  x_min <- min(data[[outcome_var]], na.rm = TRUE)
  x_max <- max(data[[outcome_var]], na.rm = TRUE)

  dens_all <- stats::density(data[[outcome_var]], na.rm = TRUE)
  dens_all <- data.frame(x = dens_all$x, y = dens_all$y)

  dens_sig <- stats::density(data[data$significant %in% TRUE, outcome_var], na.rm = TRUE)
  sig_share <- mean(data$significant, na.rm = TRUE)
  dens_sig <- data.frame(x = dens_sig$x, y = dens_sig$y)
  dens_sig$y <- pmin(dens_sig$y * sig_share, approx(dens_all$x, dens_all$y, dens_sig$x, rule = 2)$y)

  df_dens <- dplyr::bind_rows(
    dplyr::mutate(dens_all, type = "All"),
    dplyr::mutate(dens_sig, type = "Significant")
  )

  x_buffer <- 0.1 * (x_max - x_min)
  common_xlim <- c(x_min, x_max + x_buffer)

  ggplot() +
    geom_line(
      data = dplyr::filter(df_dens, type == "All"),
      mapping = aes(x, y, color = type),
      linewidth = 0.9
    ) +
    geom_area(
      data = dplyr::filter(df_dens, type == "Significant"),
      mapping = aes(x, y, fill = type),
      alpha = 0.45
    ) +
    scale_color_manual(values = c(All = "steelblue")) +
    scale_fill_manual(values  = c(Significant = "tomato")) +
    coord_cartesian(xlim = common_xlim) +
    labs(x = outcome_var_label, y = "Density") +
    theme_minimal(base_size = 11) +
    theme(
      legend.key.height = grid::unit(0.3, "cm"),
      legend.text = element_text(size = 9),
      legend.position = c(0.9, 0.95),
      legend.justification = c("right", "top"),
      legend.direction = "vertical",
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.title.y = element_blank(),
      axis.title.x = element_text(size = 10),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.y = element_blank()
    )
}
