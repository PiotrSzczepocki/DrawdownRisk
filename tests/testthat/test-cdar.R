
test_that("cdar includes the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    cdar(r, alpha = 0),
    0.15,
    tolerance = 1e-7
  )
  
  expect_equal(
    cdar(r, alpha = 1),
    0.20,
    tolerance = 1e-7
  )
})

test_that("cdar can exclude the initial investment value", {
  r <- c(-0.10, -0.10, 0.05)
  
  expect_equal(
    cdar(r, alpha = 0, include_initial = FALSE),
    0.05,
    tolerance = 1e-7
  )
  
  expect_equal(
    cdar(r, alpha = 1, include_initial = FALSE),
    0.10,
    tolerance = 1e-7
  )
})
