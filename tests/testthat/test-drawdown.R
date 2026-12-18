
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

test_that("drawdown resets after reaching a new peak", {
  r <- c(0.05, -0.02, 0.03, -0.01)
  
  expect_equal(
    drawdown(r),
    c(0, 0.02, 0, 0.01)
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
