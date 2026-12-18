
test_that("max_drawdown_pct returns the maximum percentage drawdown", {
  r <- c(0.10, 0.05, -0.08, -0.04, 0.03)
  
  expect_equal(
    max_drawdown_pct(r),
    0.1168,
    tolerance = 1e-7
  )
})

test_that("max_drawdown_pct includes losses from the initial investment value", {
  r <- c(-0.10, 0.05, 0.02)
  
  expect_equal(
    max_drawdown_pct(r),
    0.10,
    tolerance = 1e-7
  )
})

test_that("max_drawdown_pct returns zero when there are no drawdowns", {
  r <- c(0.01, 0.02, 0.03, 0.01)
  
  expect_equal(
    max_drawdown_pct(r),
    0
  )
})

test_that("max_drawdown_pct works with xts objects", {
  skip_if_not_installed("xts")
  
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(
    c(0.10, 0.05, -0.08, -0.04, 0.03),
    order.by = dates
  )
  
  expect_equal(
    max_drawdown_pct(r),
    0.1168,
    tolerance = 1e-7
  )
})
