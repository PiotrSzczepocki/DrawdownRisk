
#' Calculate Average Absolute Drawdown
#'
#' Calculates the average absolute drawdown from a vector of returns.
#' The average drawdown is defined as the arithmetic mean of all
#' absolute drawdown observations.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of returns.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#'
#' @return A numeric value representing the average absolute drawdown.
#'
#' @details
#' Let \eqn{d_t} denote the absolute drawdown at time \eqn{t}.
#' The average absolute drawdown is defined as:
#'
#' \deqn{AveDD = \frac{1}{T}\sum_{t=1}^{T}d_t.}
#'
#' The drawdown series is calculated using [drawdown()], with the
#' same choice of compounded or uncompounded cumulative returns.
#'
#' @examples
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#'
#' # Average absolute drawdown using cumulative sums
#' average_drawdown(r)
#'
#' # Average absolute drawdown using geometric compounding
#' average_drawdown(r, compounded = TRUE)
#'
#' @seealso [drawdown()], [max_drawdown()]
#'
#' @export

average_drawdown <- function(r, compounded = FALSE) {
  
  dd <- drawdown(r, compounded = compounded)
  
  return(mean(as.numeric(dd)))
}
