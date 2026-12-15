# MAIN --------------------------------------------------------------------

# Libraries and external scripts ------------------------------------------

library(tidyverse)
library(tibble)
library(xgboost)
library(earth)

source("R scripts/global_variables.R")
source("R scripts/data_tools.R")
source("R scripts/models_tools.R")
source("R scripts/metrics_tools.R")

# global variables:
#   RANDOM_SEED
#   N_SIM
#   N_OBS
#   P
#   SNR
#   TEACHER_SIZE
#   SURR_SIZE
#   XGB_PARAMS
#   metric_names
#   scenarios

# Simulation --------------------------------------------------------------

# Initialize a list for storing results from all simulation scenarios
results_list <- list()
result_index <- 1L


# Extract unique combinations of DGM parameters
dgm_scenarios <- scenarios %>%
  distinct(n_interactions, rho)


# Initialize the random state used for reproducibility
current_random_state <- RANDOM_SEED

message(
  "Simulation has started, total iterations: ",
  N_SIM
)
for (i in seq_len(N_SIM)) {
  current_random_state <- RANDOM_SEED + i - 1L

  set.seed(current_random_state)

  ## Generate base data

  base <- generate_base_randomness(
    n = N_OBS,
    p = P
  )

  ## Generate common split indices

  split_indices <- make_split_indices(
    n = N_OBS,
    teacher_size = TEACHER_SIZE,
    surr_size = SURR_SIZE
  )

  ## Loop over DGM scenarios (7 times)
  ## 1. n_interaction (0,1,2)
  ## 2. rho (0, 0.05, 0.15, 0.3)
  for (d in seq_len(nrow(dgm_scenarios))) {
    # Generate data and prepare the corresponding datasets
    # Errors at this stage are recorded without terminating the simulation
    dgm_result <- tryCatch(
      {
        dgm <- dgm_scenarios[d, ]

        dat <- generate_data(
          base = base,
          n_interactions = dgm$n_interactions,
          rho = dgm$rho,
          snr = SNR
        )

        dat_all <- data.frame(
          dat$X,
          Y = dat$Y
        )

        original_target <- "Y"

        true_model_reference <- dat$m[
          split_indices$reference_idx
        ]

        teacher_train <- dat_all[
          split_indices$teacher_idx,
          ,
          drop = FALSE
        ]

        surr_train <- dat_all[
          split_indices$surr_idx,
          ,
          drop = FALSE
        ]

        reference <- dat_all[
          split_indices$reference_idx,
          ,
          drop = FALSE
        ]

        list(
          success = TRUE,
          dgm = dgm,
          original_target = original_target,
          true_model_reference = true_model_reference,
          teacher_train = teacher_train,
          surr_train = surr_train,
          reference = reference
        )
      },
      error = function(e) {
        list(
          success = FALSE,
          error = conditionMessage(e)
        )
      }
    )

    # If DGM fails, record the failure
    if (!dgm_result$success) {
      failed_scenarios <- scenarios %>%
        filter(
          n_interactions == dgm$n_interactions,
          rho == dgm$rho
        )

      for (k in seq_len(nrow(failed_scenarios))) {
        results_list[[result_index]] <-
          make_failed_result(
            scenario = failed_scenarios[k, ],
            simulation = i,
            random_seed = current_random_state,
            stage = "DGM",
            error_message = dgm_result$error
          )
        result_index <- result_index + 1L
      }

      next
    }

    # When DGM is okay
    dgm <- dgm_result$dgm
    original_target <- dgm_result$original_target
    true_model_reference <- dgm_result$true_model_reference
    teacher_train <- dgm_result$teacher_train
    surr_train <- dgm_result$surr_train
    reference <- dgm_result$reference

    ## Loop over XGBoost depths (3 times)
    ## xgb_max_depth (1, 2, 4)
    for (depth in sort(unique(scenarios$xgb_max_depth))) {
      teacher_result <- tryCatch(
        {
          params_i <- XGB_PARAMS
          params_i$max_depth <- depth
          params_i$seed <- current_random_state # The randomness of XGBoost is tied to the simulation number

          # Fit the XGBoost teacher and get predictions
          teacher_results <- fit_and_pred_xgb(
            target = original_target,
            teacher_train = teacher_train,
            surr_train = surr_train,
            reference = reference,
            params = params_i
          )

          teacher_pred_test <- teacher_results$pred_test
          teacher_pred_reference <- teacher_results$pred_reference

          teacher_perfm_results <- calc_metrics(
            teacher_pred_reference,
            reference$Y
          )

          teacher_true_perfm_results <- calc_metrics(
            teacher_pred_reference,
            true_model_reference
          )

          list(
            success = TRUE,
            teacher_pred_test = teacher_pred_test,
            teacher_pred_reference = teacher_pred_reference,
            teacher_perfm_results = teacher_perfm_results,
            teacher_true_perfm_results = teacher_true_perfm_results
          )
        },
        error = function(e) {
          list(
            success = FALSE,
            error = conditionMessage(e)
          )
        }
      )

      # If teacher fitting fails, record the failure
      if (!teacher_result$success) {
        failed_scenarios <- scenarios %>%
          filter(
            n_interactions == dgm$n_interactions,
            rho == dgm$rho,
            xgb_max_depth == depth
          )

        for (k in seq_len(nrow(failed_scenarios))) {
          results_list[[result_index]] <-
            make_failed_result(
              scenario = failed_scenarios[k, ],
              simulation = i,
              random_seed = current_random_state,
              stage = "XGBoost",
              error_message = teacher_result$error
            )
          result_index <- result_index + 1L
        }

        next
      }

      # When Teacher model is okay
      teacher_pred_test <- teacher_result$teacher_pred_test
      teacher_pred_reference <- teacher_result$teacher_pred_reference
      teacher_perfm_results <- teacher_result$teacher_perfm_results
      teacher_true_perfm_results <- teacher_result$teacher_true_perfm_results

      ## Loop over MARS degrees (2 times)
      ## degree (1, 2)
      for (degree in sort(unique(scenarios$mars_degree))) {
        surrogate_result <- tryCatch(
          {
            scenario <- scenarios %>%
              filter(
                n_interactions == dgm$n_interactions,
                rho == dgm$rho,
                xgb_max_depth == depth,
                mars_degree == degree
              )

            # Replace the original response with teacher predictions in the surrogate training dataset
            surr_train_i <- update_surr_train(
              surr_train,
              original_target,
              teacher_pred_test
            )

            # Fit MARS and get predictions on the reference sample
            surr_results <- fit_and_pred_mars(
              target = "teacher_pred",
              surr_train = surr_train_i,
              reference_target = original_target,
              reference = reference,
              degree = degree,
              nprune = NULL
            )

            surr_model <- surr_results$model
            surr_complexity <- calc_mars_complexity(surr_model)

            surr_pred_reference <- surr_results$pred_reference

            surr_perfm_results <- calc_metrics(
              surr_pred_reference,
              reference$Y
            )

            surr_true_perfm_results <- calc_metrics(
              surr_pred_reference,
              true_model_reference
            )

            fidelity_results <- calc_metrics(
              surr_pred_reference,
              teacher_pred_reference
            )

            list(
              success = TRUE,
              scenario = scenario,
              surr_complexity = surr_complexity,
              surr_perfm_results = surr_perfm_results,
              surr_true_perfm_results = surr_true_perfm_results,
              fidelity_results = fidelity_results
            )
          },
          error = function(e) {
            list(
              success = FALSE,
              error = conditionMessage(e)
            )
          }
        )

        # If surrogate fitting fails, record the failure
        if (!surrogate_result$success) {
          failed_scenarios <- scenarios %>%
            filter(
              n_interactions == dgm$n_interactions,
              rho == dgm$rho,
              xgb_max_depth == depth,
              mars_degree == degree
            )

          for (k in seq_len(nrow(failed_scenarios))) {
            results_list[[result_index]] <-
              make_failed_result(
                scenario = failed_scenarios[k, ],
                simulation = i,
                random_seed = current_random_state,
                stage = "MARS",
                error_message = surrogate_result$error
              )
            result_index <- result_index + 1L
          }

          next
        }

        # When Surrogate model is okay
        scenario <- surrogate_result$scenario
        surr_complexity <- surrogate_result$surr_complexity
        surr_perfm_results <- surrogate_result$surr_perfm_results
        surr_true_perfm_results <- surrogate_result$surr_true_perfm_results
        fidelity_results <- surrogate_result$fidelity_results

        ## Store one result for one scenario

        results_list[[result_index]] <- tibble(
          scenario_id = scenario$scenario_id,
          simulation = i,
          random_seed = current_random_state,

          # Fidelity: approximations between teacher and surrogate predictions.
          fidelity_rmse = fidelity_results$rmse,
          fidelity_mae = fidelity_results$mae,
          fidelity_r2 = fidelity_results$r2,

          # Surrogate complexity: total, interaction, and main-effect bases
          complexity_n_basis_functions = surr_complexity$n_basis_functions,
          complexity_n_interaction_basis_functions = surr_complexity$n_interaction_basis_functions,
          complexity_n_main_effect_basis_functions = surr_complexity$n_main_effect_basis_functions,

          # Teacher predictive performance against observed outcomes
          teacher_rmse = teacher_perfm_results$rmse,
          teacher_mae = teacher_perfm_results$mae,
          teacher_r2 = teacher_perfm_results$r2,

          # Surrogate predictive performance against observed outcomes
          surrogate_rmse = surr_perfm_results$rmse,
          surrogate_mae = surr_perfm_results$mae,
          surrogate_r2 = surr_perfm_results$r2,

          # Teacher estimation accuracy against the true regression function
          teacher_true_rmse = teacher_true_perfm_results$rmse,
          teacher_true_mae = teacher_true_perfm_results$mae,
          teacher_true_r2 = teacher_true_perfm_results$r2,

          # Surrogate estimation accuracy against the true regression function
          surrogate_true_rmse = surr_true_perfm_results$rmse,
          surrogate_true_mae = surr_true_perfm_results$mae,
          surrogate_true_r2 = surr_true_perfm_results$r2,

          status = "success",
          error = NA_character_
        )

        result_index <- result_index + 1L
      }
    }
  }

  if (i %% 100 == 0) {
    print(paste("Simulation number:", i))
  }

  message(
    "Completed simulation: ",
    i,
    "/",
    N_SIM
  )
}

# Save all simulation results as an RDS file for subsequent analysis
saveRDS(results_list, file = "results/my_results_list.rds")

# Analisys of results -----------------------------------------------------
# go to the analysis_of_results.R
# Result summarization and visualization are performed separately
