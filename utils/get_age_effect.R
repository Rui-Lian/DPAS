# 1. Age-associated effects
get_age_effect <- function(model, variable = "Age") {
  
  emtrends(
    model,
    specs = ~ Lesion,
    var = variable
  ) |>
    summary(infer = c(TRUE, TRUE)) |>
    as.data.frame()
}


