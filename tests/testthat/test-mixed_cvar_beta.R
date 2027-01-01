
test_that("mixed_cvar_beta calculates correct values", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  result <- mixed_cvar_beta(r, rm)
  
  expect_type(result, "double")
  expect_length(result, 1)
  expect_equal(result, 1.271186, tolerance = 1e-5)
})


test_that("mixed_cvar_beta uses equal weights by default", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  beta_default <- mixed_cvar_beta(r, rm)
  
  beta_equal <- mixed_cvar_beta(
    r, rm,
    alphas = c(0.90, 0.95, 0.99),
    weights = c(1/3, 1/3, 1/3)
  )
  
  expect_equal(beta_default, beta_equal)
})


test_that("mixed_cvar_beta responds to different weights", {
  
  set.seed(123)
  
  n <- 100
  rm <- rnorm(n, mean = 0.0003, sd = 0.01)
  r <- 0.8 * rm + rnorm(n, mean = 0, sd = 0.012)
  
  beta_equal <- mixed_cvar_beta(
    r, rm,
    weights = c(1/3, 1/3, 1/3)
  )
  
  beta_unequal <- mixed_cvar_beta(
    r, rm,
    weights = c(0.6, 0.3, 0.1)
  )
  
  expect_false(isTRUE(all.equal(beta_equal, beta_unequal)))
})


test_that("mixed_cvar_beta agrees with direct risk identifier calculation", {
  
  set.seed(123)
  
  n <- 100
  rm <- rnorm(n, mean = 0.0003, sd = 0.01)
  r <- 0.8 * rm + rnorm(n, mean = 0, sd = 0.012)
  
  alphas <- c(0.90, 0.95, 0.99)
  weights <- c(0.6, 0.3, 0.1)
  
  get_risk_identifier <- function(rm, alpha) {
    
    n <- length(rm)
    q <- (1 - alpha) * n
    threshold <- sort(rm)[ceiling(q)]
    
    below <- rm < threshold
    boundary <- rm == threshold
    
    boundary_weight <- (q - sum(below)) / sum(boundary)
    
    w <- numeric(n)
    w[below] <- 1
    w[boundary] <- boundary_weight
    
    w / sum(w)
  }
  
  Q <- sapply(
    alphas,
    function(a) get_risk_identifier(rm, a)
  )
  
  q_mixed <- as.numeric(Q %*% weights)
  
  beta_direct <- (
    mean(r) - sum(q_mixed * r)
  ) / (
    mean(rm) - sum(q_mixed * rm)
  )
  
  beta_function <- mixed_cvar_beta(
    r, rm,
    alphas = alphas,
    weights = weights
  )
  
  expect_equal(beta_function, beta_direct)
})


test_that("mixed_cvar_beta handles multiple assets", {
  
  set.seed(123)
  
  n <- 100
  rm <- rnorm(n, mean = 0.0003, sd = 0.01)
  r <- 0.8 * rm + rnorm(n, mean = 0, sd = 0.012)
  
  R <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = rm
  )
  
  beta <- mixed_cvar_beta(R, rm)
  
  expect_length(beta, 3)
  expect_named(beta, c("Asset_A", "Asset_B", "Asset_C"))
  
  expect_equal(
    unname(beta["Asset_B"] / beta["Asset_A"]),
    2
  )
  
  expect_equal(unname(beta["Asset_C"]), 1)
})


test_that("mixed_cvar_beta handles a single-column matrix", {
  
  set.seed(123)
  
  n <- 100
  rm <- rnorm(n, mean = 0.0003, sd = 0.01)
  r <- 0.8 * rm + rnorm(n, mean = 0, sd = 0.012)
  
  R <- cbind(Asset_A = r)
  
  beta_matrix <- mixed_cvar_beta(R, rm)
  beta_vector <- mixed_cvar_beta(r, rm)
  
  expect_equal(beta_matrix, beta_vector)
  expect_type(beta_matrix, "double")
  expect_length(beta_matrix, 1)
})


test_that("mixed_cvar_beta handles xts and zoo inputs", {
  
  set.seed(123)
  
  n <- 100
  rm <- rnorm(n, mean = 0.0003, sd = 0.01)
  r <- 0.8 * rm + rnorm(n, mean = 0, sd = 0.012)
  
  dates <- seq.Date(
    from = as.Date("2020-01-01"),
    by = "day",
    length.out = n
  )
  
  r_xts <- xts::xts(r, order.by = dates)
  rm_xts <- xts::xts(rm, order.by = dates)
  
  r_zoo <- zoo::zoo(r, order.by = dates)
  rm_zoo <- zoo::zoo(rm, order.by = dates)
  
  beta_numeric <- mixed_cvar_beta(r, rm)
  beta_xts <- mixed_cvar_beta(r_xts, rm_xts)
  beta_zoo <- mixed_cvar_beta(r_zoo, rm_zoo)
  
  expect_equal(beta_xts, beta_numeric)
  expect_equal(beta_zoo, beta_numeric)
})


test_that("mixed_cvar_beta rejects mismatched indexes", {
  
  dates <- seq.Date(
    from = as.Date("2020-01-01"),
    by = "day",
    length.out = 10
  )
  
  r <- xts::xts(seq_len(10), order.by = dates)
  rm <- xts::xts(seq_len(10), order.by = dates + 1)
  
  expect_error(
    mixed_cvar_beta(r, rm),
    "identical indexes"
  )
})


test_that("mixed_cvar_beta returns one for market returns", {
  
  set.seed(123)
  
  rm <- rnorm(100, mean = 0.0003, sd = 0.01)
  
  beta <- mixed_cvar_beta(rm, rm)
  
  expect_equal(beta, 1)
})


test_that("mixed_cvar_beta returns NA for constant market returns", {
  
  set.seed(123)
  
  r <- rnorm(100)
  rm <- rep(0.001, 100)
  
  expect_true(is.na(mixed_cvar_beta(r, rm)))
})


test_that("mixed_cvar_beta validates alphas", {
  
  r <- rnorm(100)
  rm <- rnorm(100)
  
  expect_error(mixed_cvar_beta(r, rm, alphas = numeric(0)))
  expect_error(mixed_cvar_beta(r, rm, alphas = c(0.9, 1)))
  expect_error(mixed_cvar_beta(r, rm, alphas = c(0.9, 0)))
  expect_error(mixed_cvar_beta(r, rm, alphas = c(0.9, NA)))
  expect_error(mixed_cvar_beta(r, rm, alphas = c(0.9, Inf)))
  expect_error(mixed_cvar_beta(r, rm, alphas = c(0.9, 0.9)))
})


test_that("mixed_cvar_beta validates weights", {
  
  r <- rnorm(100)
  rm <- rnorm(100)
  
  expect_error(mixed_cvar_beta(r, rm, weights = c(0.5, 0.5)))
  expect_error(mixed_cvar_beta(r, rm, weights = c(0.5, 0.3, 0.1)))
  expect_error(mixed_cvar_beta(r, rm, weights = c(0.5, 0.3, 0)))
  expect_error(mixed_cvar_beta(r, rm, weights = c(0.5, NA, 0.5)))
  expect_error(mixed_cvar_beta(r, rm, weights = c(0.5, Inf, 0.5)))
  expect_error(mixed_cvar_beta(r, rm, weights = c(-0.1, 0.5, 0.6)))
})


test_that("mixed_cvar_beta rejects invalid return inputs", {
  
  r <- rnorm(100)
  rm <- rnorm(100)
  
  r_na <- r
  r_na[10] <- NA
  
  rm_inf <- rm
  rm_inf[10] <- Inf
  
  expect_error(mixed_cvar_beta(r_na, rm))
  expect_error(mixed_cvar_beta(r, rm_inf))
})


test_that("mixed_cvar_beta validates input dimensions", {
  
  r <- rnorm(100)
  rm <- rnorm(99)
  
  # Different number of observations
  expect_error(
    mixed_cvar_beta(r, rm),
    "same number of observations"
  )
  
  # Matrix with multiple assets is valid
  R <- matrix(rnorm(200), nrow = 100, ncol = 2)
  
  expect_no_error(
    mixed_cvar_beta(R, r)
  )
})
