# Metrics tools -----------------------------------------------------------

source("R scripts/global_variables.R")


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
