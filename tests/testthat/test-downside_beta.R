
test_that("downside_beta calculates conditional beta correctly", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  expect_equal(
    downside_beta(r, rm, "conditional", "mean"),
    1.21052631578947,
    tolerance = 1e-10
  )
  
  expect_equal(
    downside_beta(r, rm, "conditional", "zero"),
    1.21052631578947,
    tolerance = 1e-10
  )
  
  expect_equal(
    downside_beta(r, rm, "conditional", "risk_free", rf = 0.005),
    1.21052631578947,
    tolerance = 1e-10
  )
})


test_that("downside_beta calculates LPM beta correctly", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  expect_equal(
    downside_beta(r, rm, "lpm", "mean"),
    1.173489,
    tolerance = 1e-6
  )
  
  expect_equal(
    downside_beta(r, rm, "lpm", "zero"),
    1.34782608695652,
    tolerance = 1e-10
  )
  
  expect_equal(
    downside_beta(r, rm, "lpm", "risk_free", rf = 0.005),
    1.317181,
    tolerance = 1e-6
  )
})



test_that("downside_beta handles multiple assets correctly", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  R <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = rm
  )
  
  beta <- downside_beta(R, rm, "conditional", "zero")
  
  expect_type(beta, "double")
  expect_length(beta, 3)
  expect_named(beta, c("Asset_A", "Asset_B", "Asset_C"))
  
  expect_equal(
    unname(beta[1]),
    1.21052631578947,
    tolerance = 1e-10
  )
  
  expect_equal(
    unname(beta[2]),
    2 * unname(beta[1]),
    tolerance = 1e-10
  )
  
  expect_equal(
    unname(beta[3]),
    1,
    tolerance = 1e-10
  )
  
  beta_lpm <- downside_beta(R, rm, "lpm", "zero")
  
  expect_equal(
    unname(beta_lpm[2]),
    2 * unname(beta_lpm[1]),
    tolerance = 1e-10
  )
  
  expect_equal(
    unname(beta_lpm[3]),
    1,
    tolerance = 1e-10
  )
})



test_that("downside_beta supports xts and zoo objects", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  dates <- seq.Date(
    from = as.Date("2020-01-01"),
    by = "day",
    length.out = length(r)
  )
  
  R <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = rm
  )
  
  R_xts <- xts::xts(R, order.by = dates)
  rm_xts <- xts::xts(rm, order.by = dates)
  
  R_zoo <- zoo::zoo(R, order.by = dates)
  rm_zoo <- zoo::zoo(rm, order.by = dates)
  
  beta_matrix <- downside_beta(R, rm, "conditional", "zero")
  beta_xts <- downside_beta(R_xts, rm_xts, "conditional", "zero")
  beta_zoo <- downside_beta(R_zoo, rm_zoo, "conditional", "zero")
  
  expect_equal(beta_xts, beta_matrix)
  expect_equal(beta_zoo, beta_matrix)
})


test_that("downside_beta rejects mismatched indexes", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  dates <- seq.Date(
    from = as.Date("2020-01-01"),
    by = "day",
    length.out = length(r)
  )
  
  R_xts <- xts::xts(r, order.by = dates)
  rm_xts <- xts::xts(rm, order.by = dates + 1)
  
  expect_error(
    downside_beta(R_xts, rm_xts),
    "identical indexes"
  )
})


test_that("downside_beta handles edge cases", {
  
  # No observations below threshold
  r <- c(0.01, 0.02, 0.03)
  rm <- c(0.01, 0.02, 0.03)
  
  expect_true(is.na(
    downside_beta(r, rm, "conditional", "risk_free", rf = -0.01)
  ))
  
  expect_true(is.na(
    downside_beta(r, rm, "lpm", "risk_free", rf = -0.01)
  ))
  
  # Only one observation below threshold
  r <- c(0.01, 0.02, 0.03)
  rm <- c(-0.01, 0.02, 0.03)
  
  expect_true(is.na(
    downside_beta(r, rm, "conditional", "zero")
  ))
  
  # Zero variance in selected market observations
  r <- c(0.01, 0.02, 0.03, 0.04)
  rm <- c(-0.02, -0.02, 0.01, 0.02)
  
  expect_true(is.na(
    downside_beta(r, rm, "conditional", "zero")
  ))
  
  # Zero LPM denominator
  r <- c(0.01, 0.02, 0.03)
  rm <- c(0.01, 0.02, 0.03)
  
  expect_true(is.na(
    downside_beta(r, rm, "lpm", "risk_free", rf = -0.01)
  ))
  
  # Asset identical to market
  r <- c(-0.04, 0.02, -0.03, 0.05, 0.01)
  rm <- r
  
  expect_equal(
    downside_beta(r, rm, "conditional", "zero"),
    1
  )
  
  expect_equal(
    downside_beta(r, rm, "lpm", "zero"),
    1
  )
})


test_that("downside_beta validates method and threshold", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  expect_error(
    downside_beta(r, rm, method = "wrong"),
    "arg"
  )
  
  expect_error(
    downside_beta(r, rm, threshold = "wrong"),
    "arg"
  )
})


test_that("downside_beta validates rf", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  expect_error(downside_beta(r, rm, rf = c(0.01, 0.02)))
  expect_error(downside_beta(r, rm, rf = NA_real_))
  expect_error(downside_beta(r, rm, rf = Inf))
  expect_error(downside_beta(r, rm, rf = "0.01"))
})


test_that("downside_beta validates input dimensions and values", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
  
  expect_error(downside_beta(r, cbind(rm, rm)))
  expect_error(downside_beta(r, rm[-1]))
  expect_error(downside_beta(c(r, NA), c(rm, NA)))
  expect_error(downside_beta(c(r, Inf), c(rm, 0)))
})
