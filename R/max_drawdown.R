
#' Calculate Maximum Absolute Drawdown
#'
#' Calculates the maximum absolute drawdown from a vector of returns.
#' The maximum drawdown is defined as the largest value in the
#' absolute drawdown series.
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
#' @return A numeric value representing the maximum absolute drawdown.
#'
#' @details
#' Let \eqn{d_t} denote the absolute drawdown at time \eqn{t}.
#' The maximum absolute drawdown is defined as:
#'
#' \deqn{MaxDD = \max_{1 \leq t \leq T} d_t.}
#'
#' The drawdown series is calculated using [drawdown()], with the
#' same choices of compounded returns and initial value treatment.
#'
#' @examples
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#'
#' max_drawdown(r)
#' max_drawdown(r, compounded = TRUE)
#' max_drawdown(r, include_initial = FALSE)
#'
#' @seealso [drawdown()], [max_drawdown_pct()]
#'
#' @export

max_drawdown <- function(r, compounded = FALSE,
                         include_initial = TRUE) {
  
  dd <- drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  )
  
  return(max(as.numeric(dd)))
}
