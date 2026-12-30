test_that("cdar_beta returns the correct value", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    2
  )
})

test_that("cdar_beta handles alpha boundaries", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(cdar_beta(r, rm, alpha = 0), 2)
  expect_equal(cdar_beta(r, rm, alpha = 1), 2)
})

test_that("cdar_beta handles ties at the tail boundary", {
  r <- c(0.10, -0.02, 0.03, -0.04)
  rm <- c(0.10, -0.05, 0.00, -0.05)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    0.2333333333,
    tolerance = 1e-8
  )
})

test_that("cdar_beta works with compounded returns", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  result <- cdar_beta(r, rm, alpha = 0.5, compounded = TRUE)
  
  expect_true(is.numeric(result))
  expect_length(result, 1)
  expect_true(is.finite(result))
})



test_that("cdar_beta includes the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    2,
    tolerance = 1e-7
  )
})

test_that("cdar_beta can exclude the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    cdar_beta(
      r, rm,
      alpha = 0.5,
      include_initial = FALSE
    ),
    2,
    tolerance = 1e-7
  )
})

test_that("cdar_beta supports multiple assets in a matrix", {
  
  rm <- c(0.01, -0.02, 0.03, -0.01, 0.02)
  
  R <- cbind(
    Asset1 = c(0.02, -0.03, 0.04, -0.02, 0.01),
    Asset2 = c(0.01, -0.01, 0.02, -0.03, 0.03),
    Asset3 = c(0.03, -0.04, 0.02, -0.01, 0.01)
  )
  
  beta <- cdar_beta(R, rm, alpha = 0.5)
  
  expect_type(beta, "double")
  expect_length(beta, 3)
  expect_named(beta, colnames(R))
  
  beta_reference <- sapply(seq_len(ncol(R)), function(j) {
    cdar_beta(R[, j], rm, alpha = 0.5)
  })
  
  expect_equal(
    unname(beta),
    unname(beta_reference)
  )
})


test_that("cdar_beta supports multiple assets in xts", {
  
  dates <- as.Date("2020-01-01") + 0:4
  
  rm <- xts::xts(
    c(0.01, -0.02, 0.03, -0.01, 0.02),
    order.by = dates
  )
  
  R <- xts::xts(
    cbind(
      Asset1 = c(0.02, -0.03, 0.04, -0.02, 0.01),
      Asset2 = c(0.01, -0.01, 0.02, -0.03, 0.03)
    ),
    order.by = dates
  )
  
  beta <- cdar_beta(R, rm, alpha = 0.5)
  
  expect_length(beta, 2)
  expect_named(beta, colnames(R))
})


test_that("cdar_beta supports multiple assets in zoo", {
  
  dates <- as.Date("2020-01-01") + 0:4
  
  rm <- zoo::zoo(
    c(0.01, -0.02, 0.03, -0.01, 0.02),
    order.by = dates
  )
  
  R <- zoo::zoo(
    cbind(
      Asset1 = c(0.02, -0.03, 0.04, -0.02, 0.01),
      Asset2 = c(0.01, -0.01, 0.02, -0.03, 0.03)
    ),
    order.by = dates
  )
  
  beta <- cdar_beta(R, rm, alpha = 0.5)
  
  expect_length(beta, 2)
  expect_named(beta, colnames(R))
})


test_that("cdar_beta rejects multiple market return series", {
  
  r <- matrix(rnorm(20), ncol = 2)
  rm <- matrix(rnorm(20), ncol = 2)
  
  expect_error(
    cdar_beta(r, rm),
    "exactly one return series"
  )
})


test_that("cdar_beta rejects different time indexes", {
  
  dates_r <- as.Date("2020-01-01") + 0:4
  dates_rm <- as.Date("2020-01-02") + 0:4
  
  R <- xts::xts(
    matrix(rnorm(10), ncol = 2),
    order.by = dates_r
  )
  
  rm <- xts::xts(
    rnorm(5),
    order.by = dates_rm
  )
  
  expect_error(
    cdar_beta(R, rm),
    "identical indexes"
  )
})


test_that("cdar_beta supports multiple assets with both tail methods", {
  
  rm <- c(0.01, -0.02, 0.03, -0.01, 0.02)
  
  R <- cbind(
    Asset1 = c(0.02, -0.03, 0.04, -0.02, 0.01),
    Asset2 = c(0.01, -0.01, 0.02, -0.03, 0.03)
  )
  
  for (method in c("fractional", "floor")) {
    
    beta <- cdar_beta(
      R, rm,
      alpha = 0.5,
      tail_method = method
    )
    
    beta_reference <- sapply(seq_len(ncol(R)), function(j) {
      cdar_beta(
        R[, j], rm,
        alpha = 0.5,
        tail_method = method
      )
    })
    
    expect_equal(
      unname(beta),
      unname(beta_reference)
    )
  }
})
