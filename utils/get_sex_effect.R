# 2. Sex-associated effects
get_sex_effect <- function(model, variable = "Sex") {
  
  # Estimated probabilities for each sex within each lesion
  estimates <- emmeans(
    model,
    specs = as.formula(paste("~", variable, "| Lesion")),
    type = "response"
  ) |>
    as.data.frame()
  
  # Pairwise comparisons on the log-odds scale
  comparisons <- emmeans(
    model,
    specs = as.formula(paste("~", variable, "| Lesion"))
  ) |>
    pairs() |>
    summary(infer = TRUE) |>
    as.data.frame() |>
    dplyr::mutate(
      p_label = dplyr::case_when(
        p.value < 0.001 ~ "p < 0.001",
        TRUE ~ paste0(
          "p = ",
          format.pval(p.value, digits = 2, eps = 0.001)
        )
      )
    ) |>
    dplyr::select(Lesion, p_label)
  
  list(
    estimates = estimates,
    comparisons = comparisons
  )
}