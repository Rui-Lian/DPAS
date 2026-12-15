plot_age_effect <- function(data, xlim = c(-0.15, 0.15)) {
  
  lower_col <- intersect(
    c("lower.CL", "asymp.LCL"),
    names(data)
  )[1]
  
  upper_col <- intersect(
    c("upper.CL", "asymp.UCL"),
    names(data)
  )[1]
  
  if (is.na(lower_col) || is.na(upper_col)) {
    stop("Confidence interval columns not found.")
  }
  
  data <- data |>
    dplyr::mutate(
      significance = if_else(
        p.value < 0.05,
        "P < 0.05",
        "P ≥ 0.05"
      ),
      Lesion = forcats::fct_reorder(
        Lesion,
        Age.trend
      )
    )
  
  ggplot(
    data,
    aes(
      x = Age.trend,
      y = Lesion,
      color = significance
    )
  ) +
    geom_vline(
      xintercept = 0,
      color = "grey60",
      linetype = "dashed",
      linewidth = 0.5
    ) +
    geom_errorbar(
      aes(
        xmin = .data[[lower_col]],
        xmax = .data[[upper_col]]
      ),
      orientation = "y",
      width = 0.15,
      linewidth = 0.5
    ) +
    geom_point(size = 3) +
    coord_cartesian(xlim = xlim) +
    scale_color_manual(
      values = c(
        "P < 0.05" = "#A653A7",
        "P ≥ 0.05" = "grey60"
      )
    ) +
    labs(
      x = "Age-associated slope (log odds per year)",
      y = "DPAS光老化类型",
      color = NULL
    ) +
    theme_classic(base_size = 12) +
    theme(
      text = element_text(face = "bold"),
      legend.position = "top",
      axis.line.y = element_blank(),
      axis.ticks.y = element_blank()
    )
}
