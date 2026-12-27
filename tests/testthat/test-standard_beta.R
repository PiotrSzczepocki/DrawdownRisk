test_that("standard_beta calculates beta correctly", {
  r <- c(0.02, -0.01, 0.03, -0.02, 0.01)
  rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
  
  expect_equal(
    standard_beta(r, rm),
    cov(r, rm) / var(rm)
  )
})

test_that("standard_beta works with xts", {
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(c(0.02, -0.01, 0.03, -0.02, 0.01),
                order.by = dates)
  rm <- xts::xts(c(0.01, -0.02, 0.02, -0.01, 0.01),
                 order.by = dates)
  
  expect_equal(standard_beta(r, rm), 1.14814814814815)
})

test_that("standard_beta works with zoo", {
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- zoo::zoo(c(0.02, -0.01, 0.03, -0.02, 0.01),
                order.by = dates)
  rm <- zoo::zoo(c(0.01, -0.02, 0.02, -0.01, 0.01),
                 order.by = dates)
  
  expect_equal(standard_beta(r, rm), 1.14814814814815)
})

test_that("standard_beta rejects different indexes", {
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(1:5 / 100, order.by = dates)
  rm <- xts::xts(1:5 / 100, order.by = dates + 1)
  
  expect_error(
    standard_beta(r, rm),
    "identical indexes"
  )
})

test_that("standard_beta rejects different lengths", {
  r <- c(0.01, 0.02, 0.03)
  rm <- c(0.01, 0.02)
  
  expect_error(
    standard_beta(r, rm),
    "same length"
  )
})

test_that("standard_beta rejects missing values", {
  r <- c(0.01, NA, 0.03)
  rm <- c(0.01, 0.02, 0.03)
  
  expect_error(
    standard_beta(r, rm),
    "NA, NaN or infinite"
  )
})

test_that("standard_beta rejects zero market variance", {
  r <- c(0.01, 0.02, 0.03)
  rm <- c(0.02, 0.02, 0.02)
  
  expect_error(
    standard_beta(r, rm),
    "positive variance"
  )
})