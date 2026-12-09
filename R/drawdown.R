
drawdown <- function(r, compounded = FALSE) {
  
  # Check input
  if (!is.numeric(r) && !xts::is.xts(r) && !zoo::is.zoo(r)) {
    stop("'r' must be a numeric vector, xts or zoo object.")
  }
  
  # Extract data
  if (xts::is.xts(r) || zoo::is.zoo(r)) {
    r_values <- zoo::coredata(r)
  } else {
    r_values <- r
  }
  
  if (!is.numeric(r_values) || length(r_values) == 0) {
    stop("'r' must contain non-empty numeric data.")
  }
  
  if (any(!is.finite(r_values))) {
    stop("'r' must contain only finite values.")
  }
  
  if (compounded && any(r_values <= -1)) {
    stop("Returns must be greater than -1 when compounded = TRUE.")
  }
  
  # Calculate cumulative returns
  if (compounded) {
    w <- cumprod(1 + r_values) - 1
  } else {
    w <- cumsum(r_values)
  }
  
  # Calculate drawdown
  dd <- cummax(w) - w
  
  # Restore original object structure
  if (xts::is.xts(r)) {
    dd <- xts::xts(
      matrix(dd, ncol = 1),
      order.by = zoo::index(r)
    )
    colnames(dd) <- "drawdown"
    
  } else if (zoo::is.zoo(r)) {
    dd <- zoo::zoo(
      matrix(dd, ncol = 1),
      order.by = zoo::index(r)
    )
    colnames(dd) <- "drawdown"
  }
  
  return(dd)
}
