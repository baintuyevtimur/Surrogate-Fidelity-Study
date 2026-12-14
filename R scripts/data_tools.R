# Data tools --------------------------------------------------------------

generate_base_randomness <- function(n, p) {
  X <- as.data.frame(
    matrix(
      runif(n * p, min = -1, max = 1),
      nrow = n,
      ncol = p
    )
  )

  names(X) <- paste0("x", 1:p)

  Z <- rnorm(n)

  list(
    X = X,
    Z = Z
  )
}

generate_data <- function(
  base,
  n_interactions = 0,
  rho = 0,
  snr = 5
) {
  # n must be positive and p must be at least 4
  # For an additive DGM, rho must be 0
  # For interaction DGM, rho must be between 0 and 1
  # snr must be positive

  # Generate independent predictors
  X <- base$X
  Z <- base$Z

  # Define centered, standardized main effects
  q1 <- sqrt(2) * sin(pi * X$x1)
  q2 <- sqrt(45) / 2 * (X$x2^2 - 1 / 3)
  q3 <- sqrt(3) * X$x3
  q4 <- sqrt(2) * cos(pi * X$x4)

  # Additive component
  m <- q1 + q2 + q3 + q4

  # Add interaction components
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

  # Set noise variance to maintain constant SNR
  theoretical_var_m <- 4 / (1 - rho)
  sigma <- sqrt(theoretical_var_m / snr)
  epsilon <- sigma * Z

  # Generate observed response
  Y <- m + epsilon

  # Return generated data
  return(list(
    X = as.data.frame(X),
    m = m,
    epsilon = epsilon,
    Y = Y,
    sigma = sigma,
    rho = rho,
    n_interactions = n_interactions
  ))
}


make_split_indices <- function(n, teacher_size, surr_size) {
  indices <- sample(seq_len(n))

  n_teacher <- floor(n * teacher_size)
  n_surr <- floor(n * surr_size)

  list(
    teacher_idx = indices[seq_len(n_teacher)],
    surr_idx = indices[
      seq.int(
        from = n_teacher + 1,
        length.out = n_surr
      )
    ],
    reference_idx = indices[
      seq.int(
        from = n_teacher + n_surr + 1,
        length.out = n - n_teacher - n_surr
      )
    ]
  )
}


update_surr_train <- function(test, target, teacher_pred_test) {
  surr_train <- test %>%
    select(-all_of(target)) %>%
    mutate(teacher_pred = teacher_pred_test)
}


make_failed_result <- function(
  scenario,
  simulation,
  random_seed,
  stage,
  error_message
) {
  empty_metrics <- as_tibble(
    setNames(
      as.list(rep(NA_real_, length(metric_names))),
      metric_names
    )
  )

  bind_cols(
    tibble(
      scenario_id = as.integer(scenario$scenario_id),
      simulation = as.integer(simulation),
      random_seed = as.integer(random_seed)
    ),
    empty_metrics,
    tibble(
      status = "error",
      error = paste(stage, error_message, sep = ": ")
    )
  )
}
