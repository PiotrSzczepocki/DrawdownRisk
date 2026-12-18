test_that("erod_beta returns the correct value", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0),
    2
  )
})

test_that("erod_beta applies the epsilon threshold", {
  r <- c(0.20, -0.10, 0.04, -0.08)
  rm <- c(0.10, -0.05, 0.02, -0.04)
  
  expect_equal(
    erod_beta(r, rm, epsilon = 0.06),
    2
  )
})

test_that("erod_beta returns NA when market drawdowns are zero", {
  r <- c(0.10, 0.05, 0.03)
  rm <- c(0.02, 0.03, 0.04)
  
  expect_true(is.na(erod_beta(r, rm)))
})