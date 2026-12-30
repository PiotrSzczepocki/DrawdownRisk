test_that("erod_beta returns the correct value", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0),
    2
  )
})

test_that("erod_beta applies the epsilon threshold", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0.06),
    2
  )
})

test_that("erod_beta returns NA when market drawdowns are zero", {
  r <- c(0.10, 0.05, 0.03)
  rm <- c(0.02, 0.03, 0.04)
  
  expect_true(is.na(erod_beta(r, rm)))
})



test_that("erod_beta includes the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0),
    2,
    tolerance = 1e-7
  )
})

test_that("erod_beta can exclude the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0, include_initial = FALSE),
    2,
    tolerance = 1e-7
  )
})

test_that("erod_beta supports multiple assets in a matrix", {
  
  rm <- c(0.01, -0.02, 0.03, -0.01, 0.02)
  
  R <- cbind(
    Asset1 = c(0.02, -0.03, 0.04, -0.02, 0.01),
    Asset2 = c(0.01, -0.01, 0.02, -0.03, 0.03),
    Asset3 = c(0.03, -0.04, 0.02, -0.01, 0.01)
  )
  
  beta <- erod_beta(R, rm)
  
  expect_type(beta, "double")
  expect_length(beta, 3)
  expect_named(beta, colnames(R))
  
  beta_reference <- sapply(seq_len(ncol(R)), function(j) {
    erod_beta(R[, j], rm)
  })
  
  expect_equal(
    unname(beta),
    unname(beta_reference)
  )
})


test_that("erod_beta supports multiple assets in xts", {
  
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
  
  beta <- erod_beta(R, rm)
  
  expect_length(beta, 2)
  expect_named(beta, colnames(R))
})


test_that("erod_beta supports multiple assets in zoo", {
  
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
  
  beta <- erod_beta(R, rm)
  
  expect_length(beta, 2)
  expect_named(beta, colnames(R))
})


test_that("erod_beta rejects multiple market return series", {
  
  r <- matrix(
    rnorm(20),
    ncol = 2
  )
  
  rm <- matrix(
    rnorm(20),
    ncol = 2
  )
  
  expect_error(
    erod_beta(r, rm),
    "exactly one return series"
  )
})


test_that("erod_beta rejects different time indexes", {
  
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
    erod_beta(R, rm),
    "identical indexes"
  )
})
