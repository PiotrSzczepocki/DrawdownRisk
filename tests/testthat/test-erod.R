test_that("erod includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(erod(r, epsilon = 0), 0.15)
  expect_equal(erod(r, epsilon = 0.10), 0.05)
})

test_that("erod can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    erod(r, epsilon = 0, include_initial = FALSE),
    0.05
  )
  
  expect_equal(
    erod(r, epsilon = 0.10, include_initial = FALSE),
    0
  )
})