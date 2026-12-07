# Goal:
# 1. Load regression data
# 2. Train a decision tree (teacher)
# 3. Train surrogate models
# 4. Evaluate fidelity

# Повторять эскперимент много раз с разными случайными генерациями данных
# Потихоньку выностить проект в функции и отдельные файлы
# Фиксировать процесс в журнал и в GIT.

# install.packages("xgboost")

library(tidyverse)
library(rpart)
library(rpart.plot)
library(xgboost)

RANDOM_SEED <- 42
N_SIM <- 100
N_OBS <- 500

TRAIN_SIZE <- 0.5
TEST_SIZE <- 0.3

XGB_PARAMS <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.05,
  subsample = 0.8,
  colsample_bytree = 0.8,
  seed = RANDOM_SEED
)

set.seed(RANDOM_SEED)


split_data <- function(data, train_size = 0.5, test_size = 0.3) {
  stopifnot(
    is.data.frame(data),
    train_size > 0,
    test_size > 0,
    train_size + test_size < 1
  )

  n <- nrow(data)
  indices <- sample(seq_len(n))

  train_idx <- indices[seq_len(floor(n * train_size))]

  test_idx <- indices[
    seq.int(
      from = length(train_idx) + 1,
      length.out = floor(n * test_size)
    )
  ]

  valid_idx <- setdiff(indices, c(train_idx, test_idx))

  list(
    train = data[train_idx, , drop = FALSE],
    test = data[test_idx, , drop = FALSE],
    valid = data[valid_idx, , drop = FALSE]
  )
}


create_surr_train <- function(test, target, teacher_pred_test) {
  surr_train <- test %>%
    select(-target) %>%
    mutate(teacher_pred = teacher_pred_test)
}


calc_metrics <- function(pred, actual) {
  rmse <- sqrt(mean((pred - actual)^2))
  mae <- mean(abs(pred - actual))

  r2 <- 1 -
    sum((pred - actual)^2) /
      sum((actual - mean(actual))^2)

  cat(sprintf(
    "\nPerformance\nRMSE: %.3f\nMAE: %.3f\nR2: %.3f\n",
    rmse,
    mae,
    r2
  ))
}


fit_and_pred_xgb <- function(
  teacher_target,
  teacher_train,
  teacher_test,
  valid,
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
  valid_data <- prepare_data(valid)

  dtrain <- xgb.DMatrix(data = train_data$x, label = train_data$y)
  dvalid <- xgb.DMatrix(data = valid_data$x, label = valid_data$y)
  dtest <- xgb.DMatrix(data = test_data$x, label = test_data$y)

  model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    evals = list(train = dtrain, test = dtest), # ?
    early_stopping_rounds = early_stopping_rounds,
    verbose = 0
  )

  pred_test <- predict(model, dtest)
  pred_valid <- predict(model, dvalid)

  calc_metrics(pred_test, test_data$y)

  return(
    list(
      model = model,
      pred_test = pred_test,
      pred_valid = pred_valid
    )
  )
}


fit_and_pred_lm <- function(
  target_surr,
  surr_train,
  target_valid,
  valid
) {
  predictors <- setdiff(names(surr_train), target_surr)

  formula <- reformulate(
    termlabels = predictors,
    response = target_surr
  )

  model <- lm(
    formula = formula,
    data = surr_train
  )

  valid_x <- valid %>%
    select(all_of(predictors))

  pred_valid <- predict(
    model,
    newdata = valid_x
  )

  list(
    model = model,
    pred_valid = pred_valid
  )
}


# 1. Load data ------------------------------------------------------------
#### реальные данные - это прикладной эксперимент
#### simulation study - это сгенерированные данные.
#### ! Заменить на Data-generating mechanisms (DGM) — генерация данных
data <- read_csv("data/ozone_kang2026.csv")

glimpse(data)
sum(is.na(data))

teacher_target <- "Y_ozone"


# 2. Split data -----------------------------------------------------------

split_results <- split_data(
  data,
  train_size = TRAIN_SIZE,
  test_size = TEST_SIZE
)

teacher_train <- split_results$train
teacher_test <- split_results$test
valid <- split_results$valid

# 3. Train teacher model --------------------------------------------------
##### XGBoost и другие модели

teacher_results <- fit_and_pred_xgb(
  teacher_target = teacher_target,
  teacher_train = teacher_train,
  teacher_test = teacher_test,
  valid = valid,
  params = XGB_PARAMS
)

# Performance
# RMSE: 4.077
# MAE: 3.152
# R2: 0.777

teacher_model <- teacher_results$model
teacher_pred_test <- teacher_results$pred_test
teacher_pred_valid <- teacher_results$pred_valid


# 4. Prepare surrogate training data --------------------------------------

surr_train <- create_surr_train(
  teacher_test,
  teacher_target,
  teacher_pred_test
)

# 5. Train linear regression surrogate -----------------------------------
#### рассмотреть COSSO и MARS

surr_results <- fit_and_pred_lm(
  target_surr = "teacher_pred",
  surr_train = surr_train,
  target_valid = teacher_target,
  valid = valid
)

surr_model <- surr_results$model
surr_pred_valid <- surr_results$pred_valid

# 7. Evaluate linear surrogate fidelity ----------------------------------
#### сложность суррогата, стабильность, вычислительные зартраты
#### оценка неопределенности
#### графики и диагностика

calc_metrics(surr_pred_valid, teacher_pred_valid)
# Performance
# RMSE: 2.714
# MAE: 2.215
# R2: 0.827
