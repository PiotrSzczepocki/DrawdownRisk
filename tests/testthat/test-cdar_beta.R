test_that("cdar_beta returns the correct value", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    2
  )
})

test_that("cdar_beta handles alpha boundaries", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(cdar_beta(r, rm, alpha = 0), 2)
  expect_equal(cdar_beta(r, rm, alpha = 1), 2)
})

test_that("cdar_beta handles ties at the tail boundary", {
  r <- c(0.10, -0.02, 0.03, -0.04)
  rm <- c(0.10, -0.05, 0.00, -0.05)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    0.2333333333,
    tolerance = 1e-8
  )
})

test_that("cdar_beta works with compounded returns", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  result <- cdar_beta(r, rm, alpha = 0.5, compounded = TRUE)
  
  expect_true(is.numeric(result))
  expect_length(result, 1)
  expect_true(is.finite(result))
})



test_that("cdar_beta includes the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    cdar_beta(r, rm, alpha = 0.5),
    2,
    tolerance = 1e-7
  )
})

test_that("cdar_beta can exclude the initial investment value", {
  r  <- c(-0.10, -0.10, 0.05)
  rm <- c(-0.05, -0.05, 0.025)
  
  expect_equal(
    cdar_beta(
      r, rm,
      alpha = 0.5,
      include_initial = FALSE
    ),
    2,
    tolerance = 1e-7
  )
})
