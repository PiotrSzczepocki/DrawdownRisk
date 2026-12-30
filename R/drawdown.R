#' Calculate drawdown
#'
#' Calculates the drawdown series from a vector of returns.
#'
#' @param r Numeric vector, xts or zoo object containing returns.
#' @param compounded Logical. If TRUE, returns are compounded geometrically.
#'   If FALSE, returns are accumulated arithmetically.
#' @param include_initial Logical. If TRUE, the initial wealth level of zero
#'   is included when calculating the running maximum. If FALSE, the running
#'   maximum is calculated only from observed wealth values.
#'
#' @return A numeric vector, xts or zoo object containing drawdown values.
#'
#' @examples
#' r <- c(0.10, -0.05, -0.10, 0.08)
#' drawdown(r)
#'
#' drawdown(r, compounded = TRUE)
#'
#' drawdown(r, include_initial = FALSE)
#'
#' @export
drawdown <- function(r, compounded = FALSE,
                     include_initial = TRUE) {
  
  # Check input type
  if (!is.numeric(r) &&
      !xts::is.xts(r) &&
      !zoo::is.zoo(r)) {
    stop("'r' must be a numeric vector, xts or zoo object.")
  }
  
  # Check compounded
  if (!is.logical(compounded) ||
      length(compounded) != 1 ||
      is.na(compounded)) {
    stop("'compounded' must be TRUE or FALSE.")
  }
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  
  # Extract data
  is_ts <- xts::is.xts(r) || zoo::is.zoo(r)
  
  if (is_ts) {
    r_values <- zoo::coredata(r)
  } else {
    r_values <- r
  }
  
  if (!is.numeric(r_values) ||
      length(r_values) == 0 ||
      (length(dim(r_values)) == 2 && NCOL(r_values) != 1) ||
      length(dim(r_values)) > 2) {
    stop("'r' must contain non-empty numeric data.")
  }
  
  # Convert to numeric vector
  r_values <- as.numeric(r_values)
  
  # Check finite values
  if (any(!is.finite(r_values))) {
    stop("'r' must contain only finite values.")
  }
  
  # Check compounded returns
  if (compounded && any(r_values <= -1)) {
    stop("Returns must be greater than -1 when compounded = TRUE.")
  }
  
  # Calculate drawdown using C++
  dd <- drawdown_cpp(
    r = r_values,
    compounded = compounded,
    include_initial = include_initial
  )
  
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
