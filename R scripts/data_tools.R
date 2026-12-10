# Data tools --------------------------------------------------------------

source("R scripts/global_variables.R")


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


dat <- generate_data(
  n = 5000,
  p = 20,
  n_interactions = 1,
  rho = 0.15,
  snr = 5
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
