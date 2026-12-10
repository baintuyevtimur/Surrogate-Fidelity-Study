# MAIN --------------------------------------------------------------------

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

simulations <- tibble(
  simulation = integer(),
  random_state = integer(),
  error = character()
)

scenarios <- expand_grid(
  n_interactions = c(0, 1, 2),
  rho = c(0, 0.05, 0.15, 0.30),
  xgb_max_depth = c(1, 2, 4),
  mars_degree = c(1, 2)
) %>%
  filter(
    (n_interactions == 0 & rho == 0) |
      (n_interactions > 0 & rho > 0)
  ) %>%
  mutate(
    scenario_id = row_number()
  ) %>%
  select(
    scenario_id,
    everything()
  )

results <- tibble(
  scenario_id = integer(),
  simulation = integer(),
  random_seed = integer(),

  fidelity_rmse = double(),
  fidelity_mae = double(),
  fidelity_r2 = double(),

  teacher_rmse = double(),
  teacher_mae = double(),
  teacher_r2 = double(),

  surrogate_rmse = double(),
  surrogate_mae = double(),
  surrogate_r2 = double(),

  status = character(),
  error = character()
)

dgm1_estimands <- tibble(
  # surrogate performance relatively teacher = fidelity
  simulation = integer(),
  rmse = double(),
  mae = double(),
  r2 = double()
)

dgm1_other_estimands <- tibble(
  # teacher and surrogate performance relatively generated data
  simulation = integer(),
  teacher_rmse = double(),
  teacher_mae = double(),
  teacher_r2 = double(),
  surr_rmse = double(),
  surr_mae = double(),
  surr_r2 = double()
)

i <- 1
current_random_state <- RANDOM_SEED

while (i <= N_SIM) {
  set.seed(current_random_state)

  if (i %% 100 == 0) {
    print(paste("Simulation number:", i))
  }

  result <- tryCatch(
    {
      ## 1. Generate data ----------------------------------------------------------

      dat <- generate_data(
        n = N_OBS,
        p = P,
        n_interactions = N_INTERACTIONS,
        rho = RHO,
        snr = SNR
      )
      dat_all <- data.frame(
        dat$X,
        Y = dat$y
      )
      original_target <- "Y"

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
      params_i <- XGB_PARAMS
      params_i$seed <- current_random_state # случайность XGBoost привязана к номеру симуляции

      teacher_results <- fit_and_pred_xgb(
        target = original_target,
        teacher_train = teacher_train,
        surr_train = surr_train,
        reference = reference,
        params = params_i
      )

      teacher_model <- teacher_results$model
      teacher_pred_test <- teacher_results$pred_test
      teacher_pred_reference <- teacher_results$pred_reference

      teacher_perfm_results <- calc_metrics(
        teacher_pred_reference,
        reference$Y
      )

      ## 4. Prepare surrogate training data ------------------------------------

      surr_train <- update_surr_train(
        surr_train,
        original_target,
        teacher_pred_test
      )

      ## 5. Train surrogate ---------------------------------

      surr_results <- fit_and_pred_mars(
        target = "teacher_pred",
        surr_train = surr_train,
        reference_target = original_target,
        reference = reference,
        degree = 1,
        nprune = NULL
      )

      surr_model <- surr_results$model
      surr_pred_reference <- surr_results$pred_reference

      surr_perfm_results <- calc_metrics(
        surr_pred_reference,
        reference$Y
      )
      ## 6. Evaluate fidelity --------------------------------

      fidelity_results <- calc_metrics(
        surr_pred_reference,
        teacher_pred_reference
      )

      if (any(!is.finite(unlist(fidelity_results)))) {
        stop("Non-finite metric values")
      }

      ## 7. Return results --------------------------------
      list(
        fidelity_results = fidelity_results,
        teacher_perfm_results = teacher_perfm_results,
        surr_perfm_results = surr_perfm_results
      )
    },
    error = function(e) {
      simulations <<- simulations %>%
        add_row(
          simulation = i,
          random_state = current_random_state,
          error = conditionMessage(e)
        )

      NULL
    }
  )

  if (is.null(result)) {
    # Error has already been recorded in tryCatch
  } else {
    dgm1_estimands <- dgm1_estimands %>%
      add_row(
        simulation = i,
        rmse = result$fidelity_results$rmse,
        mae = result$fidelity_results$mae,
        r2 = result$fidelity_results$r2
      )

    dgm1_other_estimands <- dgm1_other_estimands %>%
      add_row(
        simulation = i,
        teacher_rmse = result$teacher_perfm_results$rmse,
        teacher_mae = result$teacher_perfm_results$mae,
        teacher_r2 = result$teacher_perfm_results$r2,
        surr_rmse = result$surr_perfm_results$rmse,
        surr_mae = result$surr_perfm_results$mae,
        surr_r2 = result$surr_perfm_results$r2
      )

    simulations <- simulations %>%
      add_row(
        simulation = i,
        random_state = current_random_state,
        error = "success"
      )
  }

  i <- i + 1
  current_random_state <- current_random_state + 1
}
