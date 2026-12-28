
test_that("max_drawdown returns the maximum absolute drawdown", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    max_drawdown(r),
    0.04
  )
})

test_that("max_drawdown works with compounded returns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    max_drawdown(r, compounded = TRUE),
    0.0423948,
    tolerance = 1e-7
  )
})

test_that("max_drawdown returns zero when there are no drawdowns", {
  r <- c(0.01, 0.02, 0.03, 0.01)
  
  expect_equal(
    max_drawdown(r),
    0
  )
})

test_that("max_drawdown includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    max_drawdown(r),
    0.20,
    tolerance = 1e-7
  )
})

test_that("max_drawdown can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    max_drawdown(r, include_initial = FALSE),
    0.10,
    tolerance = 1e-7
  )
})

test_that("max_drawdown works with xts objects", {
  skip_if_not_installed("xts")
  
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(
    c(0.05, -0.02, 0.03, -0.04, 0.02),
    order.by = dates
  )
  
  expect_equal(
    max_drawdown(r),
    0.04
  )
})
