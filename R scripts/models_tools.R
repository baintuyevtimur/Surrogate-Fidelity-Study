# Models tools ------------------------------------------------------------

# Teacher models:  --------------------------------------------------------

fit_and_pred_xgb <- function(
  target,
  teacher_train,
  surr_train,
  reference,
  params = XGB_PARAMS,
  nrounds = 500,
  early_stopping_rounds = 30
) {
  prepare_data <- function(data) {
    list(
      x = as.matrix(data %>% select(-all_of(target))),
      y = data[[target]]
    )
  }
  train_data <- prepare_data(teacher_train)
  test_data <- prepare_data(surr_train)
  reference_data <- prepare_data(reference)

  dtrain <- xgb.DMatrix(data = train_data$x, label = train_data$y)
  dreference <- xgb.DMatrix(data = reference_data$x)
  dtest <- xgb.DMatrix(data = test_data$x, label = test_data$y)

  model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    evals = list(train = dtrain, validation = dtest),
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
  target,
  surr_train,
  reference_target,
  reference,
  degree = 1,
  nprune = NULL
) {
  surr_predictors <- setdiff(names(surr_train), target)

  formula <- reformulate(
    termlabels = surr_predictors,
    response = target
  )

  model <- earth(
    formula = formula,
    data = surr_train,
    degree = degree,
    nprune = nprune
  )
  # if (!isTRUE(model$converged)) {     этот пример для gml а надо для mars
  #   stop("Surrogate model did not converge")
  # }

  reference_predictors <- setdiff(names(reference), reference_target)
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
