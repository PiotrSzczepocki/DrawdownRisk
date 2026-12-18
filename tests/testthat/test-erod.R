
test_that("erod with epsilon = 0 equals average drawdown", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    erod(r, epsilon = 0),
    average_drawdown(r)
  )
})

test_that("erod calculates expected regret for a positive threshold", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  # Drawdowns: 0, 0.02, 0, 0.04, 0.02
  # epsilon = 0.01
  # ERoD = (0 + 0.01 + 0 + 0.03 + 0.01) / 5
  
  expect_equal(
    erod(r, epsilon = 0.01),
    0.01
  )
})

test_that("erod returns zero when epsilon exceeds all drawdowns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_equal(
    erod(r, epsilon = 0.05),
    0
  )
})

test_that("erod validates epsilon", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  
  expect_error(erod(r, epsilon = -0.01))
  expect_error(erod(r, epsilon = NA_real_))
  expect_error(erod(r, epsilon = Inf))
  expect_error(erod(r, epsilon = c(0.01, 0.02)))
})




test_that("erod works with compounded drawdowns", {
  r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
  dd <- drawdown(r, compounded = TRUE)
  
  expect_equal(
    erod(r, epsilon = 0, compounded = TRUE),
    mean(as.numeric(dd))
  )
  
  expect_equal(
    erod(r, epsilon = 0.01, compounded = TRUE),
    mean(pmax(as.numeric(dd) - 0.01, 0))
  )
})