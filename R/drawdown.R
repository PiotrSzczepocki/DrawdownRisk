
#' Calculate Absolute Drawdowns
#'
#' Calculates the absolute drawdown series from a vector of returns.
#' Drawdowns are defined as the difference between the running maximum
#' of cumulative returns and the current cumulative return.
#'
#' The cumulative return series can be calculated using either
#' uncompounded or compounded returns.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of returns.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#'
#' @return An object containing the absolute drawdown series.
#'   If `r` is a numeric vector, a numeric vector is returned.
#'   If `r` is an xts or zoo object, the returned object preserves
#'   the original time index and has a column named `"drawdown"`.
#'
#' @details
#' Let \eqn{w_t} denote the cumulative return at time \eqn{t}.
#' The absolute drawdown is defined as:
#'
#' \deqn{d_t = \max_{1 \leq s \leq t} w_s - w_t.}
#'
#' For `compounded = FALSE`:
#' \deqn{w_t = \sum_{j=1}^{t} r_j.}
#'
#' For `compounded = TRUE`:
#' \deqn{w_t = \prod_{j=1}^{t}(1+r_j)-1.}
#'
#' Note that the initial value \eqn{w_0=0} is not included when
#' calculating the running maximum.
#'
#' @examples
#' # Uncompounded absolute drawdowns
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#' drawdown(r)
#'
#' # Compounded absolute drawdowns
#' drawdown(r, compounded = TRUE)
#'
#' @export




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
