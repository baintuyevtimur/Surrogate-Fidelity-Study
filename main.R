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

# Total 42 scenarios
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


results_list <- list()
result_index <- 1L


dgm_scenarios <- scenarios %>%
  distinct(n_interactions, rho)


current_random_state <- RANDOM_SEED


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

    ## Loop over XGBoost depths (3 times)
    ## xgb_max_depth (1, 2, 4)
    for (depth in sort(unique(scenarios$xgb_max_depth))) {
      params_i <- XGB_PARAMS
      params_i$max_depth <- depth
      params_i$seed <- current_random_state # случайность XGBoost привязана к номеру симуляции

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

      ## Loop over MARS degrees (2 times)
      ## degree (1, 2)
      for (degree in sort(unique(scenarios$mars_degree))) {
        scenario <- scenarios %>%
          filter(
            n_interactions == dgm$n_interactions,
            rho == dgm$rho,
            xgb_max_depth == depth,
            mars_degree == degree
          )

        surr_train_i <- update_surr_train(
          surr_train,
          original_target,
          teacher_pred_test
        )

        surr_results <- fit_and_pred_mars(
          target = "teacher_pred",
          surr_train = surr_train_i,
          reference_target = original_target,
          reference = reference,
          degree = degree,
          nprune = NULL
        )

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

        ## Store one result for one scenario

        results_list[[result_index]] <- tibble(
          scenario_id = scenario$scenario_id,
          simulation = i,
          random_seed = current_random_state,

          fidelity_rmse = fidelity_results$rmse,
          fidelity_mae = fidelity_results$mae,
          fidelity_r2 = fidelity_results$r2,

          teacher_rmse = teacher_perfm_results$rmse,
          teacher_mae = teacher_perfm_results$mae,
          teacher_r2 = teacher_perfm_results$r2,

          surrogate_rmse = surr_perfm_results$rmse,
          surrogate_mae = surr_perfm_results$mae,
          surrogate_r2 = surr_perfm_results$r2,

          teacher_true_rmse = teacher_true_perfm_results$rmse,
          teacher_true_mae = teacher_true_perfm_results$mae,
          teacher_true_r2 = teacher_true_perfm_results$r2,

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
