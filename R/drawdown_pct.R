
#' Calculate Percentage Drawdown
#'
#' @param r Numeric vector, xts or zoo object of simple returns.
#'
#' @return Percentage drawdown series.
#' @export

drawdown_pct <- function(r) {
  
  # Check input
  if (!is.numeric(r) && !xts::is.xts(r) && !zoo::is.zoo(r)) {
    stop("'r' must be a numeric vector, xts or zoo object.")
  }
  
  # Extract data
  if (xts::is.xts(r) || zoo::is.zoo(r)) {
    if (NCOL(r) != 1) {
      stop("'r' must contain only one return series.")
    }
    r_values <- zoo::coredata(r)
  } else {
    if (!is.null(dim(r))) {
      stop("'r' must be a numeric vector.")
    }
    r_values <- r
  }
  
  if (!is.numeric(r_values) || length(r_values) == 0) {
    stop("'r' must contain non-empty numeric data.")
  }
  
  r_values <- as.numeric(r_values)
  
  if (any(!is.finite(r_values))) {
    stop("'r' must contain only finite values.")
  }
  
  if (any(r_values <= -1)) {
    stop("Returns must be greater than -1.")
  }
  
  # Calculate wealth index
  wealth <- c(1, cumprod(1 + r_values))
  
  # Calculate percentage drawdown
  dd <- 1 - wealth / cummax(wealth)
  
  # Remove initial observation and restore index
  dd <- dd[-1]
  
  if (xts::is.xts(r)) {
    dd <- xts::xts(
      matrix(dd, ncol = 1),
      order.by = zoo::index(r)
    )
    colnames(dd) <- "drawdown_pct"
    
  } else if (zoo::is.zoo(r)) {
    dd <- zoo::zoo(
      matrix(dd, ncol = 1),
      order.by = zoo::index(r)
    )
    colnames(dd) <- "drawdown_pct"
  }
  
  return(dd)
}
