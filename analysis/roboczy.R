r <- c(0.10, 0.05, -0.08, -0.04, 0.03)

dd_uncompounded <- drawdown(r)

dd_compounded <- drawdown(r, compounded = TRUE)

dd_uncompounded
dd_compounded


library(xts)
library(zoo)

r <- c(0.10, 0.05, -0.08, -0.04, 0.03)

dates <- as.Date("2025-01-01") + 0:4

r_xts <- xts(r, order.by = dates)
r_zoo <- zoo(r, order.by = dates)

dd_numeric <- drawdown(r, compounded = TRUE) 

dd_xts <- drawdown(r_xts, compounded = TRUE) 
dd_zoo <- drawdown(r_zoo, compounded = TRUE) 


all.equal(as.numeric(dd_numeric), as.numeric(dd_xts))
all.equal(as.numeric(dd_numeric), as.numeric(dd_zoo))

# Check date index
identical(index(dd_xts), index(r_xts))
identical(index(dd_zoo), index(r_zoo))


r <- c(0.10, 0.05, -0.08, -0.04, 0.03)

max_drawdown(r)
average_drawdown(r)

max_drawdown(r, compounded = TRUE)
average_drawdown(r, compounded = TRUE)

max_drawdown(r_xts)
average_drawdown(r_xts)

max_drawdown(r_zoo)
average_drawdown(r_zoo)

 
devtools::load_all() 
r <- c(0.10, 0.05, -0.08, -0.04, 0.03)

cdar(r, alpha = 0)
cdar(r, alpha = 0.5)
cdar(r, alpha = 0.6)
cdar(r, alpha = 0.8)
cdar(r, alpha = 1)


alphas <- seq(0, 1, by = 0.1)

cdar_values <- sapply(alphas, function(a) {
  cdar(r, alpha = a)
})

data.frame(
  alpha = alphas,
  cdar = cdar_values
)




r <- c(0.10, 0.05, -0.08, -0.04, 0.03)

erod(r, epsilon = 0)
erod(r, epsilon = 0.05)
erod(r, epsilon = 0.08)
erod(r, epsilon = 0.10)
erod(r, epsilon = 0.20)




r <- c(0.10, 0.05, -0.08, 0.03, -0.04)

rm <- c(0.10, 0.02, -0.05, 0.03, -0.02)

components <- .drawdown_beta_components(r, rm)

components$peak_index
components$asset_loss
components$market_loss


data.frame(
  period = seq_along(r),
  asset_cumulative = cumsum(r),
  market_cumulative = cumsum(rm),
  peak_index = components$peak_index,
  asset_loss = components$asset_loss,
  market_loss = components$market_loss
)


erod_beta(r, rm, epsilon = 0.02)


rm_tie <- c(0.10, 0.02, -0.05, 0.05, -0.02)

components_tie <- .drawdown_beta_components(r, rm_tie)

components_tie$peak_index


market_loss <- components$market_loss
asset_loss <- components$asset_loss

q <- 2.5

ord <- order(market_loss, decreasing = TRUE)

weights <- numeric(length(market_loss))
weights[ord[1:2]] <- 1
weights[ord[3]] <- 0.5

beta_cdar <- sum(weights * asset_loss) /
  sum(weights * market_loss)

beta_cdar


devtools::load_all()

cdar_beta(r, rm, alpha = 0.5)

cdar_beta(r, rm, alpha = 0)
cdar_beta(r, rm, alpha = 1)

rm_boundary <- c(0.10, 0.02, -0.05, 0, -0.02)

cdar_beta(r, rm_boundary, alpha = 0.5)



devtools::load_all()

r_test <- c(0.10, 0.05, -0.08, -0.04, 0.03)

drawdown_pct(r_test)


dates <- as.Date("2025-01-01") + 0:4

r_xts <- xts::xts(r_test, order.by = dates)

dd_pct_xts <- drawdown_pct(r_xts)

dd_pct_xts
colnames(dd_pct_xts)
identical(zoo::index(dd_pct_xts), zoo::index(r_xts))
