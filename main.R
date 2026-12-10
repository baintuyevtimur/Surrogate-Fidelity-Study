# Libraries and external scripts ------------------------------------------

# install.packages("xgboost")
# install.packages("earth")

library(tidyverse)
library(tibble)
library(rpart)
library(rpart.plot)
library(xgboost)
library(earth)

source("R scripts/global_variables.R")
source("R scripts/data_tools.R")
source("R scripts/models_tools.R")
source("R scripts/metrics_tools.R")


# Simulation --------------------------------------------------------------

set.seed(RANDOM_SEED)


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
)) ==
  0

length(intersect(
  splits$indices$teacher,
  splits$indices$reference
)) ==
  0

length(intersect(
  splits$indices$surr,
  splits$indices$reference
)) ==
  0

while (i <= N_SIM) {
  if (i %% 100 == 0) {
    print(paste("Simulation number:", i))
  }
  result <- tryCatch(
    {
      ## 1. Load data ----------------------------------------------------------

      # glimpse(dat_all)
      # sum(is.na(dat_all))

      ## 2. Split data ---------------------------------------------------------

      split_results <- split_data(
        dat_all,
        teacher_size = TEACHER_SIZE,
        surr_size = SURR_SIZE
      )

      teacher_train <- split_results$teacher_train
      surr_train <- split_results$surr_train
      reference <- split_results$reference

      ## 3. Train teacher ------------------------------------------------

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

      ## 4. Prepare surrogate training data ------------------------------------

      surr_train <- update_surr_train(
        surr_train,
        teacher_target,
        teacher_pred_test
      )

      ## 5. Train surrogate ---------------------------------

      surr_results <- fit_and_pred_mars(
        target_surr = "teacher_pred",
        surr_train = surr_train,
        target_reference = teacher_target,
        reference = reference
      )

      surr_model <- surr_results$model
      surr_pred_reference <- surr_results$pred_reference

      ## 6. Evaluate fidelity --------------------------------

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
