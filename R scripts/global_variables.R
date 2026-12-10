# Global variables --------------------------------------------------------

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
