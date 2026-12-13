# Metrics tools -----------------------------------------------------------

calc_metrics <- function(pred, actual) {
  rmse <- sqrt(mean((pred - actual)^2))
  mae <- mean(abs(pred - actual))

  r2 <- 1 -
    sum((pred - actual)^2) /
      sum((actual - mean(actual))^2)

  return(
    list(
      rmse = rmse,
      mae = mae,
      r2 = r2
    )
  )
}



calc_mars_complexity <- function(model) {
  
  selected_terms <- model$selected.terms
  
  # Exclude the intercept (term 1)
  selected_terms <- selected_terms[selected_terms != 1]
  
  # Total number of basis functions
  n_basis_functions <- length(selected_terms)
  
  # Handle intercept-only models
  if (n_basis_functions == 0) {
    return(data.frame(
      n_basis_functions = 0L,
      n_main_effect_basis_functions = 0L,
      n_interaction_basis_functions = 0L
    ))
  }
  
  # Extract directions for selected terms only
  selected_dirs <- model$dirs[
    selected_terms,
    ,
    drop = FALSE
  ]
  
  # Count the number of predictors in each basis function
  predictors_per_term <- rowSums(selected_dirs != 0)
  
  # Classify basis functions
  n_main_effect_basis_functions <-
    sum(predictors_per_term == 1)
  
  n_interaction_basis_functions <-
    sum(predictors_per_term >= 2)
  
  # Return complexity measures
  data.frame(
    n_basis_functions = n_basis_functions,
    n_main_effect_basis_functions =
      n_main_effect_basis_functions,
    n_interaction_basis_functions =
      n_interaction_basis_functions
  )
}
