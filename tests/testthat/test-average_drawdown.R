
test_that("average_drawdown calculates the mean absolute drawdown", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    average_drawdown(r),
    0.016
  )
})

test_that("average_drawdown works with compounded returns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    average_drawdown(r, compounded = TRUE),
    mean(c(0, 0.021, 0, 0.0423948, 0.0220453)),
    tolerance = 1e-7
  )
})

test_that("average_drawdown includes zero drawdowns", {
  r <- c(0.01, 0.02, 0.03, 0.01)
  
  expect_equal(
    average_drawdown(r),
    0
  )
})

test_that("average_drawdown includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    average_drawdown(r),
    0.15,
    tolerance = 1e-7
  )
})

test_that("average_drawdown can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    average_drawdown(r, include_initial = FALSE),
    0.05,
    tolerance = 1e-7
  )
})

test_that("average_drawdown works with xts objects", {
  skip_if_not_installed("xts")
  
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(
    c(0.05, -0.02, 0.03, -0.04, 0.02),
    order.by = dates
  )
  
  expect_equal(
    average_drawdown(r),
    0.016
  )
})
