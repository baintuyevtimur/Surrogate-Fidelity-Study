# Data tools test --------------------------------------------------------------

source("R scripts/data_tools.R")


set.seed(RANDOM_SEED)

# Additive structure
dat <- generate_data(
  n = 5000,
  p = 20,
  n_interactions = 0,
  rho = 0,
  snr = 5
)

# Check dimensions
dim(dat$X) # [1] 5000   20

# Check response
length(dat$y) # [1] 5000

# Check empirical variance
var(dat$m) # [1] 3.986827

# Check noise variance
var(dat$epsilon) # [1] 0.7891189

# Check SNR
var(dat$m) / var(dat$epsilon) # [1] 5.052252

# What must be? n=5000, p=20, snr=5:  ---------------------------------
## 1. Additive without interactions  ---------------------------------
# n_interactions=0, rho=0
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/1 = 4
# - Noise variance is approximately: 4/5=0.8
# - SNR is approximately: 5

## 2. Additive with one weak interaction  ---------------------------------
# n_interactions=1, rho=0.05
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.95 = 4.210
# - Noise variance is approximately: 4.210/5=0.842
# - SNR is approximately: 5

## 3. Additive with one moderate interaction  ---------------------------------
# n_interactions=1, rho=0.15
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.85 = 4.706
# - Noise variance is approximately: 4.706/5=0.941
# - SNR is approximately: 5

## 4. Additive with one strong interaction  ---------------------------------
# n_interactions=1, rho=0.30
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.7 = 5.714
# - Noise variance is approximately: 5.714/5=1.142
# - SNR is approximately: 5

## 5. Additive with two weak interactions  ---------------------------------
# n_interactions=2, rho=0.05
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.95 = 4.210
# - Noise variance is approximately: 4.210/5=0.842
# - SNR is approximately: 5

## 6. Additive with two moderate interaction  ---------------------------------
# n_interactions=2, rho=0.15
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.85 = 4.706
# - Noise variance is approximately: 4.706/5=0.941
# - SNR is approximately: 5

## 7. Additive with two strong interaction  ---------------------------------
# n_interactions=2, rho=0.30
# - Dimension: 5000 × 20
# - The length of response(Y): 5000
# - Empirical variance of m is approximately: 4/0.7 = 5.714
# - Noise variance is approximately: 5.714/5=1.142
# - SNR is approximately: 5

# Split data? ---------------------------------

dat_all <- data.frame(
  dat$X,
  Y = dat$y,
  m = dat$m,
  epsilon = dat$epsilon
)

splits <- split_data(dat_all) # default split into 4/4/2
nrow(splits$teacher_train) # 2000
nrow(splits$surr_train) # 2000
nrow(splits$reference) # 1000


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
