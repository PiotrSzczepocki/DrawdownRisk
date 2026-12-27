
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
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   cumulative return value of zero is included when calculating
#'   drawdowns. If `FALSE`, only observed cumulative returns are
#'   considered.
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
#' same choices of compounded returns and initial value treatment.
#'
#' @examples
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#'
#' average_drawdown(r)
#' average_drawdown(r, compounded = TRUE)
#' average_drawdown(r, include_initial = FALSE)
#'
#' @seealso [drawdown()], [max_drawdown()]
#'
#' @export

average_drawdown <- function(r, compounded = FALSE,
                             include_initial = TRUE) {
  
  dd <- drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  )
  
  return(mean(as.numeric(dd)))
}
