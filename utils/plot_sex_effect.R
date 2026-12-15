plot_sex_effect <- function(data, xlim = c(0, 0.90)) {
  
  estimates <- data$estimates
  comparisons <- data$comparisons
  
  # Order lesions by mean estimated probability
  metric_order <- estimates |>
    dplyr::group_by(Lesion) |>
    dplyr::summarise(
      mean_prob = mean(prob),
      .groups = "drop"
    ) |>
    dplyr::arrange(mean_prob) |>
    dplyr::pull(Lesion)
  
  estimates <- estimates |>
    dplyr::mutate(
      Lesion = factor(Lesion, levels = metric_order)
    )
  
  comparisons <- comparisons |>
    dplyr::mutate(
      Lesion = factor(Lesion, levels = metric_order)
    )
  
  ggplot(
    estimates,
    aes(x = prob, y = Lesion, color = Sex)
  ) +
    geom_errorbar(
      aes(
        xmin = asymp.LCL,
        xmax = asymp.UCL
      ),
      orientation = "y",
      position = position_dodge(width = 0.5),
      height = 0.15,
      linewidth = 0.4
    ) +
    geom_point(
      aes(shape = Sex),
      position = position_dodge(width = 0.5),
      size = 3
    ) +
    geom_text(
      data = comparisons,
      aes(
        x = xlim[2] * 0.87,
        y = Lesion,
        label = p_label
      ),
      inherit.aes = FALSE,
      hjust = 0,
      color = "black",
      size = 3.2
    ) +
    scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      limits = xlim,
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_color_manual(
      values = c("#F6BDC3", "#A653A7")
    ) +
    labs(
      x = "发生率",
      y = "DPAS光老化类型",
      color = "性别",
      shape = "性别"
    ) +
    theme_classic(base_size = 12) +
    theme(
      text = element_text(face = "bold"),
      legend.position = "top",
      axis.line.y = element_blank(),
      axis.ticks.y = element_blank()
    )
}