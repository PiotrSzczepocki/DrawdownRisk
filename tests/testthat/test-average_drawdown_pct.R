test_that("average_drawdown_pct returns the correct value", {
  
  r <- c(0.10, -0.10, 0.10)
  
  expected <- mean(c(
    0,
    0.10,
    1 - (1.1 * 0.9 * 1.1) / 1.1
  ))
  
  expect_equal(
    average_drawdown_pct(r),
    expected
  )
  
})


test_that("average_drawdown_pct includes zero drawdowns", {
  
  r <- c(0.10, -0.10, 0.10)
  
  dd <- drawdown_pct(r)
  
  expect_equal(
    average_drawdown_pct(r),
    mean(dd)
  )
  
  expect_equal(
    average_drawdown_pct(r),
    mean(c(0, 0.10, 0.01))
  )
  
})


test_that("average_drawdown_pct works with xts objects", {
  
  r <- xts::xts(
    c(0.10, -0.10, 0.10),
    order.by = as.Date("2020-01-01") + 0:2
  )
  
  expect_equal(
    average_drawdown_pct(r),
    average_drawdown_pct(as.numeric(r))
  )
  
})


test_that("average_drawdown_pct works with zoo objects", {
  
  r <- zoo::zoo(
    c(0.10, -0.10, 0.10),
    order.by = as.Date("2020-01-01") + 0:2
  )
  
  expect_equal(
    average_drawdown_pct(r),
    average_drawdown_pct(as.numeric(r))
  )
  
})


test_that("average_drawdown_pct rejects invalid inputs", {
  
  expect_error(average_drawdown_pct("abc"))
  expect_error(average_drawdown_pct(numeric(0)))
  expect_error(average_drawdown_pct(c(0.05, NA)))
  expect_error(average_drawdown_pct(c(0.05, Inf)))
  expect_error(average_drawdown_pct(c(0.05, -1)))
  
})