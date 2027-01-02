
test_that("annualized_volatility calculates correct values", {
  
  r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
  
  expect_equal(
    annualized_volatility(r),
    sd(r) * sqrt(252)
  )
  
  expect_equal(
    annualized_volatility(r, scale = 12),
    sd(r) * sqrt(12)
  )
  
  expect_equal(
    annualized_volatility(r, scale = 52),
    sd(r) * sqrt(52)
  )
})


test_that("annualized_volatility handles different scales", {
  
  r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
  
  daily <- annualized_volatility(r, scale = 252)
  weekly <- annualized_volatility(r, scale = 52)
  monthly <- annualized_volatility(r, scale = 12)
  
  expect_gt(daily, weekly)
  expect_gt(weekly, monthly)
})


test_that("annualized_volatility handles multiple assets", {
  
  r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
  
  R <- cbind(
    Asset_A = r,
    Asset_B = 2 * r,
    Asset_C = -r
  )
  
  beta <- annualized_volatility(R)
  
  expect_length(beta, 3)
  expect_named(beta, c("Asset_A", "Asset_B", "Asset_C"))
  
  expect_equal(
    unname(beta["Asset_B"]),
    2 * unname(beta["Asset_A"])
  )
  
  expect_equal(
    unname(beta["Asset_C"]),
    unname(beta["Asset_A"])
  )
})


test_that("annualized_volatility handles single-column matrices", {
  
  r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
  
  R <- cbind(Asset_A = r)
  
  expect_equal(
    annualized_volatility(R),
    annualized_volatility(r)
  )
})


test_that("annualized_volatility handles xts and zoo inputs", {
  
  r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
  
  dates <- seq.Date(
    from = as.Date("2020-01-01"),
    by = "day",
    length.out = length(r)
  )
  
  r_xts <- xts::xts(r, order.by = dates)
  r_zoo <- zoo::zoo(r, order.by = dates)
  
  beta_numeric <- annualized_volatility(r)
  
  expect_equal(
    annualized_volatility(r_xts),
    beta_numeric
  )
  
  expect_equal(
    annualized_volatility(r_zoo),
    beta_numeric
  )
})


test_that("annualized_volatility returns zero for constant returns", {
  
  r <- rep(0.01, 100)
  
  expect_equal(
    annualized_volatility(r),
    0
  )
})


test_that("annualized_volatility validates scale", {
  
  r <- rnorm(100)
  
  expect_error(annualized_volatility(r, scale = 0))
  expect_error(annualized_volatility(r, scale = -252))
  expect_error(annualized_volatility(r, scale = NA))
  expect_error(annualized_volatility(r, scale = Inf))
  expect_error(annualized_volatility(r, scale = c(12, 252)))
  expect_error(annualized_volatility(r, scale = "252"))
})


test_that("annualized_volatility validates return inputs", {
  
  r <- rnorm(100)
  
  r_na <- r
  r_na[10] <- NA
  
  r_nan <- r
  r_nan[10] <- NaN
  
  r_inf <- r
  r_inf[10] <- Inf
  
  expect_error(annualized_volatility(r_na))
  expect_error(annualized_volatility(r_nan))
  expect_error(annualized_volatility(r_inf))
})


test_that("annualized_volatility validates input dimensions", {
  
  expect_error(annualized_volatility(numeric(0)))
  expect_error(annualized_volatility(rnorm(1)))
  
  R_empty <- matrix(numeric(0), nrow = 0, ncol = 2)
  
  expect_error(annualized_volatility(R_empty))
  
  expect_error(
    annualized_volatility(data.frame(x = rnorm(10)))
  )
})
