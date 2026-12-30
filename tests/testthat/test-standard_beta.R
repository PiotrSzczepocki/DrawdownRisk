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
    "same number of observations"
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


test_that("standard_beta works with a single numeric vector", {
  
  r <- c(0.02, -0.01, 0.03, -0.02, 0.01)
  rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
  
  result <- standard_beta(r, rm)
  
  expected <- cov(r, rm) / var(rm)
  
  expect_type(result, "double")
  expect_length(result, 1)
  expect_equal(result, expected)
})


test_that("standard_beta works with a numeric matrix", {
  
  rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
  
  R <- cbind(
    Asset1 = c(0.02, -0.01, 0.03, -0.02, 0.01),
    Asset2 = c(0.01, -0.02, 0.02, -0.01, 0.03)
  )
  
  result <- standard_beta(R, rm)
  
  expected <- vapply(
    seq_len(ncol(R)),
    function(j) cov(R[, j], rm) / var(rm),
    numeric(1)
  )
  
  names(expected) <- colnames(R)
  
  expect_type(result, "double")
  expect_length(result, 2)
  expect_named(result, colnames(R))
  expect_equal(result, expected)
})


test_that("standard_beta works with a matrix without column names", {
  
  rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
  
  R <- cbind(
    c(0.02, -0.01, 0.03, -0.02, 0.01),
    c(0.01, -0.02, 0.02, -0.01, 0.03)
  )
  
  result <- standard_beta(R, rm)
  
  expect_type(result, "double")
  expect_length(result, 2)
  expect_null(names(result))
})


test_that("standard_beta works with multicolumn xts objects", {
  
  dates <- as.Date("2024-01-01") + 0:4
  
  rm <- xts::xts(
    c(0.01, -0.02, 0.02, -0.01, 0.01),
    order.by = dates
  )
  
  R <- xts::xts(
    cbind(
      Asset1 = c(0.02, -0.01, 0.03, -0.02, 0.01),
      Asset2 = c(0.01, -0.02, 0.02, -0.01, 0.03)
    ),
    order.by = dates
  )
  
  result <- standard_beta(R, rm)
  
  expected <- vapply(
    seq_len(ncol(R)),
    function(j) {
      cov(as.numeric(R[, j]), as.numeric(rm)) /
        var(as.numeric(rm))
    },
    numeric(1)
  )
  
  names(expected) <- colnames(R)
  
  expect_equal(result, expected)
})


test_that("standard_beta rejects incompatible input dimensions", {
  
  rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
  
  R <- matrix(
    rnorm(20),
    nrow = 5,
    ncol = 4
  )
  
  expect_error(
    standard_beta(R, c(0.01, 0.02)),
    "same number of observations"
  )
})


test_that("standard_beta rejects multicolumn market returns", {
  
  R <- matrix(
    rnorm(10),
    nrow = 5,
    ncol = 2
  )
  
  rm <- cbind(
    Market1 = rnorm(5),
    Market2 = rnorm(5)
  )
  
  expect_error(
    standard_beta(R, rm),
    "exactly one return series"
  )
})


test_that("standard_beta works with multicolumn zoo objects", {
  
  dates <- as.Date("2024-01-01") + 0:4
  
  rm <- zoo::zoo(
    c(0.01, -0.02, 0.02, -0.01, 0.01),
    order.by = dates
  )
  
  R <- zoo::zoo(
    cbind(
      Asset1 = c(0.02, -0.01, 0.03, -0.02, 0.01),
      Asset2 = c(0.01, -0.02, 0.02, -0.01, 0.03)
    ),
    order.by = dates
  )
  
  result <- standard_beta(R, rm)
  
  expected <- vapply(
    seq_len(NCOL(R)),
    function(j) {
      cov(
        zoo::coredata(R)[, j],
        zoo::coredata(rm)
      ) / var(zoo::coredata(rm))
    },
    numeric(1)
  )
  
  names(expected) <- colnames(R)
  
  
  expect_equal(result, expected)
})


test_that("standard_beta rejects xts objects with different indexes", {
  
  dates_r <- as.Date("2024-01-01") + 0:4
  dates_rm <- as.Date("2024-01-02") + 0:4
  
  R <- xts::xts(
    cbind(
      Asset1 = rnorm(5),
      Asset2 = rnorm(5)
    ),
    order.by = dates_r
  )
  
  rm <- xts::xts(
    rnorm(5),
    order.by = dates_rm
  )
  
  expect_error(
    standard_beta(R, rm),
    "identical indexes"
  )
})


test_that("standard_beta rejects zoo objects with different indexes", {
  
  dates_r <- as.Date("2024-01-01") + 0:4
  dates_rm <- as.Date("2024-01-02") + 0:4
  
  R <- zoo::zoo(
    cbind(
      Asset1 = rnorm(5),
      Asset2 = rnorm(5)
    ),
    order.by = dates_r
  )
  
  rm <- zoo::zoo(
    rnorm(5),
    order.by = dates_rm
  )
  
  expect_error(
    standard_beta(R, rm),
    "identical indexes"
  )
})