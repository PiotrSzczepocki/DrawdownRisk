
test_that("u_ratio calculates the correct value", {
  r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
  
  expect_equal(u_ratio(r), 7)
})

test_that("u_ratio returns NA when there are no drawdowns", {
  r <- c(0.01, 0.02, 0.03)
  
  expect_true(is.na(u_ratio(r)))
})

test_that("u_ratio works with compounded returns", {
  r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
  
  expected <- mean(r) *
    average_drawdown_length(r, compounded = TRUE) /
    average_drawdown(r, compounded = TRUE)
  
  expect_equal(
    u_ratio(r, compounded = TRUE),
    expected
  )
})

test_that("u_ratio includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    u_ratio(r),
    -1,
    tolerance = 1e-7
  )
})

test_that("u_ratio can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    u_ratio(r, include_initial = FALSE),
    -2,
    tolerance = 1e-7
  )
})
