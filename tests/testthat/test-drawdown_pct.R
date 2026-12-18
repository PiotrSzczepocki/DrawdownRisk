
test_that("drawdown_pct calculates percentage drawdowns", {
  r <- c(0.10, 0.05, -0.08, -0.04, 0.03)
  
  expected <- c(0, 0, 0.08, 0.1168, 0.090304)
  
  expect_equal(
    drawdown_pct(r),
    expected,
    tolerance = 1e-7
  )
})

test_that("drawdown_pct includes the initial investment value", {
  r <- c(-0.10, 0.05, 0.02)
  
  expected <- c(0.10, 0.055, 0.0361)
  
  expect_equal(
    drawdown_pct(r),
    expected,
    tolerance = 1e-7
  )
})

test_that("drawdown_pct returns zero when wealth reaches new peaks", {
  r <- c(0.01, 0.02, 0.03, 0.01)
  
  expect_equal(
    drawdown_pct(r),
    rep(0, 4)
  )
})

test_that("drawdown_pct preserves the index of xts objects", {
  skip_if_not_installed("xts")
  
  dates <- as.Date("2024-01-01") + 0:4
  
  r <- xts::xts(
    c(0.10, 0.05, -0.08, -0.04, 0.03),
    order.by = dates
  )
  
  result <- drawdown_pct(r)
  
  expect_s3_class(result, "xts")
  
  expect_equal(
    as.character(zoo::index(result)),
    as.character(dates)
  )
  
  expect_equal(
    as.numeric(result),
    c(0, 0, 0.08, 0.1168, 0.090304),
    tolerance = 1e-7
  )
})

test_that("drawdown_pct rejects returns equal to or below minus one", {
  expect_error(drawdown_pct(c(0.05, -1)), "greater than -1")
  expect_error(drawdown_pct(c(0.05, -1.1)), "greater than -1")
})
