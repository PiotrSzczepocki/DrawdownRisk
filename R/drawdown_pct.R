
#' Calculate Percentage Drawdowns
#'
#' Calculates the percentage drawdown series from a vector of simple
#' returns. Percentage drawdowns measure the relative decline in the
#' investment value from its running maximum.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of simple returns.
#'
#' @return An object containing the percentage drawdown series.
#'   If `r` is a numeric vector, a numeric vector is returned.
#'   If `r` is an xts or zoo object, the returned object preserves
#'   the original time index and has a column named `"drawdown_pct"`.
#'   Values are expressed as proportions, not percentages.
#'
#' @details
#' Let \eqn{W_t} denote the cumulative investment value at time
#' \eqn{t}, calculated from simple returns:
#'
#' \deqn{W_t = \prod_{j=1}^{t}(1+r_j), \quad W_0=1.}
#'
#' The percentage drawdown is defined as:
#'
#' \deqn{DD_t^{pct} = 1 - \frac{W_t}{\max_{0 \leq s \leq t} W_s}.}
#'
#' The initial investment value \eqn{W_0=1} is included when
#' calculating the running maximum. Consequently, the function
#' captures losses occurring immediately at the beginning of the
#' sample.
#'
#' Unlike [drawdown()], this function always uses geometric
#' compounding and calculates relative rather than absolute
#' drawdowns.
#'
#' @examples
#' r <- c(0.10, 0.05, -0.08, -0.04, 0.03)
#'
#' # Calculate percentage drawdowns
#' dd <- drawdown_pct(r)
#'
#' # Calculate the maximum percentage drawdown
#' max(dd)
#'
#' @seealso [drawdown()], [max_drawdown_pct()]
#'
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
