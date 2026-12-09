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