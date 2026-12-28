test_that("average_drawdown_length returns zero when there are no drawdowns", {
  r <- c(0.01, 0.02, 0.03)
  
  expect_equal(average_drawdown_length(r), 0)
})

test_that("average_drawdown_length calculates one completed episode", {
  r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
  
  expect_equal(average_drawdown_length(r), 3)
})

test_that("average_drawdown_length calculates multiple episodes", {
  r <- c(0.10, -0.02, 0.03, -0.04, 0.05, -0.02, 0.03)
  
  expect_equal(average_drawdown_length(r), 2)
})

test_that("average_drawdown_length includes unfinished episodes", {
  r <- c(0.10, -0.02, -0.02, 0.01)
  
  expect_equal(average_drawdown_length(r), 3)
})


test_that("average_drawdown_length includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    average_drawdown_length(r),
    3
  )
})

test_that("average_drawdown_length can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    average_drawdown_length(r, include_initial = FALSE),
    2
  )
})


test_that("average_drawdown_length works with compounded returns", {
  r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
  
  dd <- drawdown(r, compounded = TRUE)
  
  expect_equal(
    average_drawdown_length(r, compounded = TRUE),
    3
  )
})