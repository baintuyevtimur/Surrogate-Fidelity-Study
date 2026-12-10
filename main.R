# Tasks:
# 1. Implement data generating procedures
# 2. Find the true estimand-fidelity
# 3. Implement performance measure calculation procedures
# 4. Write other surrogate methods
# 5. Adjust DGM
# 6. Plots
# 7. Debug
# 8. Full Run

# install.packages("xgboost")
# install.packages("earth")

library(tidyverse)
library(tibble)
library(rpart)
library(rpart.plot)
library(xgboost)
library(earth)

RANDOM_SEED <- 42
N_SIM <- 1

N_OBS <- 5000
P <- 20
N_INTERACTIONS <- 1
RHO <- 0.15
SNR <- 5

TEACHER_SIZE <- 0.4
SURR_SIZE <- 0.4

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


generate_data <- function(
  n,
  p = 20,
  n_interactions = 0,
  rho = 0,
  snr = 5
) {
  # 1. Validate input
  if (n <= 0 || p < 4) {
    stop("n must be positive and p must be at least 4.")
  }

  if (!n_interactions %in% c(0, 1, 2)) {
    stop("n_interactions must be 0, 1, or 2.")
  }

  if (n_interactions == 0 && rho != 0) {
    stop("For an additive DGM, rho must be 0.")
  }

  if (n_interactions > 0 && (rho <= 0 || rho >= 1)) {
    stop("For interaction DGM, rho must be between 0 and 1.")
  }

  if (snr <= 0) {
    stop("snr must be positive.")
  }

  # 2. Generate independent predictors
  X <- matrix(
    runif(n * p, -1, 1),
    nrow = n,
    ncol = p
  )
  colnames(X) <- paste0("x", 1:p)

  # 3. Define centered, standardized main effects
  q1 <- sqrt(2) * sin(pi * X[, 1])
  q2 <- sqrt(45) / 2 * (X[, 2]^2 - 1 / 3)
  q3 <- sqrt(3) * X[, 3]
  q4 <- sqrt(2) * cos(pi * X[, 4])

  # 4. Additive component
  m <- q1 + q2 + q3 + q4

  # 5. Add interaction components
  if (n_interactions == 1) {
    gamma <- sqrt(4 * rho / (1 - rho))
    h12 <- q1 * q2
    m <- m + gamma * h12
  } else if (n_interactions == 2) {
    gamma <- sqrt(2 * rho / (1 - rho))
    h12 <- q1 * q2
    h34 <- q3 * q4
    m <- m + gamma * h12 + gamma * h34
  }

  # 6. Set noise variance to maintain constant SNR
  theoretical_var_m <- 4 / (1 - rho)
  sigma <- sqrt(theoretical_var_m / snr)
  epsilon <- rnorm(n, mean = 0, sd = sigma)

  # 7. Generate observed response
  y <- m + epsilon

  # 8. Return generated data
  return(list(
    X = as.data.frame(X),
    m = m,
    epsilon = epsilon,
    y = y,
    sigma = sigma,
    rho = rho,
    n_interactions = n_interactions
  ))
}


split_data <- function(data, teacher_size = 0.4, surr_size = 0.4) {
  stopifnot(
    is.data.frame(data),
    teacher_size > 0,
    surr_size > 0,
    teacher_size + surr_size < 1
  )

  n <- nrow(data)
  if (n < 3) {
    stop("Data must contain at least 3 observations.")
  }

  indices <- sample(seq_len(n))

  n_teacher <- floor(n * teacher_size)
  n_surr <- floor(n * surr_size)

  teacher_idx <- indices[seq_len(n_teacher)]

  surr_idx <- indices[
    seq.int(
      from = n_teacher + 1,
      length.out = n_surr
    )
  ]

  reference_idx <- indices[
    seq.int(
      from = n_teacher + n_surr + 1,
      length.out = n - n_teacher - n_surr
    )
  ]

  list(
    teacher_train = data[teacher_idx, , drop = FALSE],
    surr_train = data[surr_idx, , drop = FALSE],
    reference = data[reference_idx, , drop = FALSE],
    indices = list(
      teacher = teacher_idx,
      surr = surr_idx,
      reference = reference_idx
    )
  )
}


update_surr_train <- function(test, target, teacher_pred_test) {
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

  # cat(sprintf(
  #   "\nPerformance\nRMSE: %.3f\nMAE: %.3f\nR2: %.3f\n",
  #   rmse,
  #   mae,
  #   r2
  # ))
  return(
    list(
      rmse = rmse,
      mae = mae,
      r2 = r2
    )
  )
}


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


i <- 1

failed_simulations <- tibble(
  simulation = integer(),
  error = character()
)

dgm1_estimands <- tibble(
  simulation = integer(),
  rmse = double(),
  mae = double(),
  r2 = double()
)


# Generate one dataset
dat <- generate_data(
  n = N_OBS,
  p = P,
  n_interactions = N_INTERACTIONS,
  rho = RHO,
  snr = SNR
)
# Check dimensions
dim(dat$X)

# Check response
length(dat$y)

# Check theoretical and empirical variance
var(dat$m)

# Check noise variance
var(dat$epsilon)

# Check SNR
var(dat$m) / var(dat$epsilon)

dat_all <- data.frame(
  dat$X,
  Y = dat$y,
  m = dat$m,
  epsilon = dat$epsilon
)

teacher_target <- "Y"

splits <- split_data(dat_all)
nrow(splits$teacher_train)
nrow(splits$surr_train)
nrow(splits$reference)
all_indices <- c(
  splits$indices$teacher,
  splits$indices$surr,
  splits$indices$reference
)

length(unique(all_indices)) == N_OBS

# Check that all observations are included
setequal(all_indices, seq_len(N_OBS))

# Check that subsets do not overlap
length(intersect(
  splits$indices$teacher,
  splits$indices$surr
)) == 0

length(intersect(
  splits$indices$teacher,
  splits$indices$reference
)) == 0

length(intersect(
  splits$indices$surr,
  splits$indices$reference
)) == 0

while (i <= N_SIM) {
  if (i %% 100 == 0) {
    print(paste("Simulation number:", i))
  }
  result <- tryCatch(
    {
      # 1. Load data ------------------------------------------------------------

      # glimpse(dat_all)
      # sum(is.na(dat_all))

      # 2. Split data -----------------------------------------------------------

      split_results <- split_data(
        dat_all,
        teacher_size = TEACHER_SIZE,
        surr_size = SURR_SIZE
      )

      teacher_train <- split_results$teacher_train
      surr_train <- split_results$surr_train
      reference <- split_results$reference

      # 3. Train teacher --------------------------------------------------

      teacher_results <- fit_and_pred_xgb(
        teacher_target = teacher_target,
        teacher_train = teacher_train,
        teacher_test = surr_train,
        reference = reference,
        params = XGB_PARAMS
      )

      teacher_model <- teacher_results$model
      teacher_pred_test <- teacher_results$pred_test
      teacher_pred_reference <- teacher_results$pred_reference

      # Performance
      # RMSE: 4.077
      # MAE: 3.152
      # R2: 0.777

      # 4. Prepare surrogate training data --------------------------------------

      surr_train <- update_surr_train(
        surr_train,
        teacher_target,
        teacher_pred_test
      )

      # 5. Train surrogate -----------------------------------

      surr_results <- fit_and_pred_mars(
        target_surr = "teacher_pred",
        surr_train = surr_train,
        target_reference = teacher_target,
        reference = reference
      )

      surr_model <- surr_results$model
      surr_pred_reference <- surr_results$pred_reference

      # 6. Evaluate fidelity ----------------------------------

      fidelity_results <- calc_metrics(
        surr_pred_reference,
        teacher_pred_reference
      )
      # print("Fidelity results: ")
      # print(fidelity_results)
      if (any(!is.finite(unlist(fidelity_results)))) {
        stop("Non-finite metric values")
      }
      fidelity_results
    },
    error = function(e) {
      failed_simulations <<- failed_simulations %>%
        add_row(
          simulation = i,
          error = conditionMessage(e)
        )

      NULL
    }
  )
  # Performance
  # RMSE: 2.534
  # MAE: 1.971
  # R2: 0.849

  if (is.null(result)) {
    failed_simulations <<- failed_simulations %>%
      add_row(
        simulation = i,
        error = "Fidelity is empty"
      )
  } else {
    dgm1_estimands <- dgm1_estimands %>%
      add_row(
        simulation = i,
        rmse = result$rmse,
        mae = result$mae,
        r2 = result$r2
      )
  }

  i <- i + 1
}
