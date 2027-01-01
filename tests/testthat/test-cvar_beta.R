
test_that("cvar_beta returns correct reference values", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  expect_equal(
    cvar_beta(r, rm, alpha = 0.80),
    1.22449,
    tolerance = 1e-5
  )
  
  expect_equal(
    cvar_beta(r, rm, alpha = 0.70),
    1.220472,
    tolerance = 1e-5
  )
  
  expect_equal(
    cvar_beta(r, rm, alpha = 0.90),
    1.271186,
    tolerance = 1e-5
  )
  
  expect_equal(
    cvar_beta(r, rm, alpha = 0.95),
    1.271186,
    tolerance = 1e-5
  )
})


test_that("cvar_beta handles multiple assets", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  R <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = rm
  )
  
  result <- cvar_beta(R, rm, alpha = 0.80)
  
  expect_equal(
    unname(result),
    c(1.22449, 2.44898, 1),
    tolerance = 1e-5
  )
  
  expect_named(
    result,
    c("Asset_A", "Asset_B", "Asset_C")
  )
})


test_that("cvar_beta handles ties at the VaR threshold", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm_ties <- c(-0.05, -0.05, -0.05, -0.02, 0.01,
               0.02, 0.03, 0.04, 0.05, 0.06)
  
  R_ties <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = rm_ties
  )
  
  result <- cvar_beta(R_ties, rm_ties, alpha = 0.80)
  
  expect_equal(
    unname(result),
    c(-0.0308642, -0.0617284, 1),
    tolerance = 1e-6
  )
})


test_that("cvar_beta returns one for the market itself", {
  
  rm <- c(-0.05, -0.05, -0.05, -0.02, 0.01,
          0.02, 0.03, 0.04, 0.05, 0.06)
  
  alphas <- c(0.70, 0.80, 0.90, 0.95, 0.99)
  
  result <- sapply(
    alphas,
    function(a) cvar_beta(rm, rm, alpha = a)
  )
  
  expect_equal(
    as.numeric(result),
    rep(1, length(alphas))
  )
})


test_that("cvar_beta validates alpha", {
  
  r <- c(0.01, -0.02, 0.03, -0.01)
  rm <- c(0.02, -0.03, 0.01, -0.02)
  
  expect_error(cvar_beta(r, rm, alpha = 0))
  expect_error(cvar_beta(r, rm, alpha = 1))
  expect_error(cvar_beta(r, rm, alpha = -0.5))
  expect_error(cvar_beta(r, rm, alpha = 1.5))
  expect_error(cvar_beta(r, rm, alpha = NA_real_))
  expect_error(cvar_beta(r, rm, alpha = Inf))
  expect_error(cvar_beta(r, rm, alpha = c(0.90, 0.95)))
  expect_error(cvar_beta(r, rm, alpha = "0.95"))
})


test_that("cvar_beta validates input types", {
  
  r <- c(0.01, -0.02, 0.03, -0.01)
  rm <- c(0.02, -0.03, 0.01, -0.02)
  
  expect_error(cvar_beta("invalid", rm))
  expect_error(cvar_beta(r, "invalid"))
  expect_error(cvar_beta(list(1, 2, 3, 4), rm))
})


test_that("cvar_beta validates input dimensions and lengths", {
  
  r <- c(0.01, -0.02, 0.03, -0.01)
  rm <- c(0.02, -0.03, 0.01, -0.02)
  
  # Different number of observations
  expect_error(cvar_beta(r[-1], rm))
  
  # Market returns must contain exactly one series
  expect_error(cvar_beta(r, matrix(rm, ncol = 2)))
  
  # Multiple asset columns are allowed
  R <- matrix(1:8, nrow = 4)
  
  expect_no_error(
    cvar_beta(R, rm)
  )
})

test_that("cvar_beta rejects non-finite observations", {
  
  r <- c(0.01, -0.02, 0.03, -0.01)
  rm <- c(0.02, -0.03, 0.01, -0.02)
  
  expect_error(cvar_beta(c(NA_real_, r[-1]), rm))
  expect_error(cvar_beta(c(NaN, r[-1]), rm))
  expect_error(cvar_beta(c(Inf, r[-1]), rm))
  expect_error(cvar_beta(c(-Inf, r[-1]), rm))
  expect_error(cvar_beta(r, c(NA_real_, rm[-1])))
})


test_that("cvar_beta returns NA for a constant market series", {
  
  r <- c(0.01, -0.02, 0.03, -0.01)
  rm_constant <- rep(0.01, length(r))
  
  expect_true(
    is.na(cvar_beta(r, rm_constant))
  )
})


test_that("cvar_beta handles a single-column matrix", {
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  vector_result <- cvar_beta(r, rm, alpha = 0.90)
  matrix_result <- cvar_beta(
    matrix(r, ncol = 1),
    rm,
    alpha = 0.90
  )
  
  expect_equal(matrix_result, vector_result)
})


test_that("cvar_beta handles xts and zoo objects", {
  
  skip_if_not_installed("xts")
  skip_if_not_installed("zoo")
  
  r <- c(0.02, -0.04, 0.01, -0.08, 0.05,
         -0.02, 0.03, -0.01, -0.05, 0.04)
  
  rm <- c(0.03, -0.03, 0.02, -0.06, 0.04,
          -0.01, 0.05, -0.02, -0.04, 0.01)
  
  dates <- as.Date("2020-01-01") + seq_along(r)
  
  r_xts <- xts::xts(r, order.by = dates)
  rm_xts <- xts::xts(rm, order.by = dates)
  
  expect_equal(
    cvar_beta(r_xts, rm_xts),
    cvar_beta(r, rm)
  )
  
  r_zoo <- zoo::zoo(r, order.by = dates)
  rm_zoo <- zoo::zoo(rm, order.by = dates)
  
  expect_equal(
    cvar_beta(r_zoo, rm_zoo),
    cvar_beta(r, rm)
  )
})


test_that("cvar_beta rejects mismatched time indexes", {
  
  skip_if_not_installed("xts")
  
  r <- c(0.02, -0.04, 0.01, -0.08)
  rm <- c(0.03, -0.03, 0.02, -0.06)
  
  dates_r <- as.Date("2020-01-01") + 0:3
  dates_rm <- as.Date("2020-01-02") + 0:3
  
  r_xts <- xts::xts(r, order.by = dates_r)
  rm_xts <- xts::xts(rm, order.by = dates_rm)
  
  expect_error(cvar_beta(r_xts, rm_xts))
})
