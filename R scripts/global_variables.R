# Global variables --------------------------------------------------------

RANDOM_SEED <- 42
N_SIM <- 200

N_OBS <- 5000
P <- 20
SNR <- 5

TEACHER_SIZE <- 0.4
SURR_SIZE <- 0.4

XGB_PARAMS <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 1,
  eta = 0.05,
  subsample = 0.8,
  colsample_bytree = 0.8,
  seed = RANDOM_SEED
)

metric_names <- c(
  "fidelity_rmse",
  "fidelity_mae",
  "fidelity_r2",
  "complexity_n_basis_functions",
  "complexity_n_interaction_basis_functions",
  "complexity_n_main_effect_basis_functions",
  "teacher_rmse",
  "teacher_mae",
  "teacher_r2",
  "surrogate_rmse",
  "surrogate_mae",
  "surrogate_r2",
  "teacher_true_rmse",
  "teacher_true_mae",
  "teacher_true_r2",
  "surrogate_true_rmse",
  "surrogate_true_mae",
  "surrogate_true_r2"
)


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
