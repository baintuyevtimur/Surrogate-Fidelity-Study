# Models tools ------------------------------------------------------------

source("R scripts/global_variables.R")


# Teacher models:  --------------------------------------------------------

fit_and_pred_xgb <- function(
  teacher_target,
  teacher_train,
  teacher_test,
  reference,
  params = XGB_PARAMS,
  nrounds = 500,
  early_stopping_rounds = 30
) {
  prepare_data <- function(data) {
    list(
      x = as.matrix(data %>% select(-all_of(teacher_target))),
      y = data[[teacher_target]]
    )
  }
  train_data <- prepare_data(teacher_train)
  test_data <- prepare_data(teacher_test)
  reference_data <- prepare_data(reference)

  dtrain <- xgb.DMatrix(data = train_data$x, label = train_data$y)
  dreference <- xgb.DMatrix(data = reference_data$x, label = reference_data$y)
  dtest <- xgb.DMatrix(data = test_data$x, label = test_data$y)

  model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    evals = list(train = dtrain, test = dtest), # ?
    early_stopping_rounds = early_stopping_rounds,
    verbose = 0
  )
  # if (!isTRUE(model$converged)) {     этот пример для gml а надо для xgb
  #   stop("Teacher model did not converge")
  # }
  pred_test <- predict(model, dtest)
  pred_reference <- predict(model, dreference)

  # print(calc_metrics(pred_test, test_data$y))

  return(
    list(
      model = model,
      pred_test = pred_test,
      pred_reference = pred_reference
    )
  )
}


# Surrogate models:  ------------------------------------------------------

fit_and_pred_mars <- function(
  target_surr,
  surr_train,
  target_reference,
  reference
) {
  surr_predictors <- setdiff(names(surr_train), target_surr)

  formula <- reformulate(
    termlabels = surr_predictors,
    response = target_surr
  )

  model <- earth(
    formula = formula,
    data = surr_train,
    degree = 2,
    nprune = 10
  )
  # if (!isTRUE(model$converged)) {     этот пример для gml а надо для mars
  #   stop("Surrogate model did not converge")
  # }

  reference_predictors <- setdiff(names(reference), target_reference)
  reference_x <- reference %>%
    select(all_of(reference_predictors))

  pred_reference <- predict(
    model,
    newdata = reference_x
  )

  list(
    model = model,
    pred_reference = pred_reference
  )
}
