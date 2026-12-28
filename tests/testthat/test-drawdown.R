
test_that("drawdown calculates absolute drawdowns using cumulative sums", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    drawdown(r),
    c(0, 0.02, 0, 0.04, 0.02)
  )
})

test_that("drawdown calculates absolute drawdowns using compounded returns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expected <- c(0, 0.021, 0, 0.0423948, 0.0220453)
  
  expect_equal(
    drawdown(r, compounded = TRUE),
    expected,
    tolerance = 1e-7
  )
})

test_that("drawdown includes the initial value by default", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    drawdown(r),
    c(0.10, 0.20, 0.15)
  )
  
  expect_equal(
    drawdown(r, include_initial = TRUE),
    c(0.10, 0.20, 0.15)
  )
})

test_that("drawdown can exclude the initial value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    drawdown(r, include_initial = FALSE),
    c(0, 0.10, 0.05)
  )
})

test_that("drawdown resets after reaching a new peak", {
  r <- c(0.05, -0.02, 0.03, -0.01)
  
  expect_equal(
    drawdown(r),
    c(0, 0.02, 0, 0.01)
  )
})

test_that("drawdown returns zero for strictly increasing cumulative returns", {
  r <- c(0.01, 0.02, 0.03)
  
  expect_equal(
    drawdown(r),
    c(0, 0, 0)
  )
})

test_that("drawdown handles a single observation", {
  expect_equal(
    drawdown(-0.10),
    0.10
  )
  
  expect_equal(
    drawdown(-0.10, include_initial = FALSE),
    0
  )
  
  expect_equal(
    drawdown(0.10),
    0
  )
})

test_that("drawdown handles compounded returns with both initial conventions", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    drawdown(r, compounded = TRUE),
    c(0.10, 0.19, 0.1495),
    tolerance = 1e-10
  )
  
  expect_equal(
    drawdown(r, compounded = TRUE, include_initial = FALSE),
    c(0, 0.09, 0.0495),
    tolerance = 1e-10
  )
})

test_that("drawdown preserves the index of xts objects", {
  skip_if_not_installed("xts")
  
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(
    c(0.05, -0.02, 0.03, -0.04, 0.02),
    order.by = dates
  )
  
  result <- drawdown(r)
  
  expect_s3_class(result, "xts")
  expect_equal(
    as.character(zoo::index(result)),
    as.character(dates)
  )
  expect_equal(
    as.numeric(result),
    c(0, 0.02, 0, 0.04, 0.02)
  )
})

test_that("drawdown preserves the index of zoo objects", {
  skip_if_not_installed("zoo")
  
  dates <- as.Date("2024-01-01") + 0:2
  
  r <- zoo::zoo(
    c(-0.10, -0.10, 0.05),
    order.by = dates
  )
  
  result <- drawdown(r)
  
  expect_s3_class(result, "zoo")
  expect_equal(
    as.character(zoo::index(result)),
    as.character(dates)
  )
  expect_equal(
    as.numeric(result),
    c(0.10, 0.20, 0.15)
  )
})

test_that("drawdown validates include_initial", {
  r <- c(0.01, -0.02)
  
  expect_error(
    drawdown(r, include_initial = 1),
    "'include_initial' must be TRUE or FALSE."
  )
  
  expect_error(
    drawdown(r, include_initial = NA),
    "'include_initial' must be TRUE or FALSE."
  )
  
  expect_error(
    drawdown(r, include_initial = c(TRUE, FALSE)),
    "'include_initial' must be TRUE or FALSE."
  )
})

test_that("drawdown validates compounded", {
  r <- c(0.01, -0.02)
  
  expect_error(
    drawdown(r, compounded = 1),
    "'compounded' must be TRUE or FALSE."
  )
  
  expect_error(
    drawdown(r, compounded = NA),
    "'compounded' must be TRUE or FALSE."
  )
})

test_that("drawdown rejects invalid return data", {
  expect_error(
    drawdown(c(0.01, NA)),
    "'r' must contain only finite values."
  )
  
  expect_error(
    drawdown(c(0.01, Inf)),
    "'r' must contain only finite values."
  )
  
  expect_error(
    drawdown(numeric(0)),
    "'r' must contain non-empty numeric data."
  )
  
  expect_error(
    drawdown("returns"),
    "'r' must be a numeric vector, xts or zoo object."
  )
})

test_that("drawdown rejects returns less than or equal to -1 when compounded", {
  expect_error(
    drawdown(c(-1, 0.05), compounded = TRUE),
    "Returns must be greater than -1 when compounded = TRUE."
  )
})
