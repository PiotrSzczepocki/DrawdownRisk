
test_that("cdar with alpha = 0 equals average drawdown", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    cdar(r, alpha = 0),
    average_drawdown(r)
  )
})

test_that("cdar with alpha = 1 equals maximum drawdown", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    cdar(r, alpha = 1),
    max_drawdown(r)
  )
})

test_that("cdar calculates the average of the largest drawdowns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  # Drawdowns: 0, 0.02, 0, 0.04, 0.02
  # The largest 50% have total weight 2.5.
  # CDaR = (0.04 + 0.02 + 0.5 * 0.02) / 2.5
  
  expect_equal(
    cdar(r, alpha = 0.5),
    0.028
  )
})

test_that("cdar handles fractional tail observations", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  # For alpha = 0.6, the tail size is 2 observations.
  # CDaR = (0.04 + 0.02) / 2.
  
  expect_equal(
    cdar(r, alpha = 0.6),
    0.03
  )
})


test_that("cdar is consistent with uncompounded drawdowns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  dd <- drawdown(r)
  
  expect_equal(
    cdar(r, alpha = 0),
    mean(as.numeric(dd))
  )
  
  expect_equal(
    cdar(r, alpha = 1),
    max_drawdown(r)
  )
})



test_that("cdar works with compounded returns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  dd <- drawdown(r, compounded = TRUE)
  
  expect_equal(
    cdar(r, alpha = 0, compounded = TRUE),
    mean(as.numeric(dd))
  )
  
  expect_equal(
    cdar(r, alpha = 1, compounded = TRUE),
    max_drawdown(r, compounded = TRUE)
  )
  
  expect_equal(
    cdar(r, alpha = 0.5, compounded = TRUE),
    0.02997604,
    tolerance = 1e-7
  )
})