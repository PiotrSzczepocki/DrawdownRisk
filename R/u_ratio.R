
#' U-ratio
#'
#' Calculates the U-ratio as the ratio of average daily return
#' to average daily drawdown divided by average drawdown length.
#'
#' @param r Numeric vector of returns.
#' @param compounded Logical. If TRUE, cumulative returns are compounded.
#'   If FALSE, cumulative returns are calculated as sums.
#' @param include_initial Logical. If TRUE (default), the initial
#'   cumulative return value of zero is included when identifying
#'   drawdowns. If FALSE, only observed cumulative returns are
#'   considered.
#'
#' @return U-ratio.
#'
#' @examples
#' r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
#' u_ratio(r)
#' u_ratio(r, include_initial = FALSE)
#'
#' @seealso [average_drawdown()], [average_drawdown_length()]
#'
#' @export

u_ratio <- function(r, compounded = FALSE,
                    include_initial = TRUE) {
  
  avg_return <- mean(r)
  
  avg_dd <- average_drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  )
  
  avg_length <- average_drawdown_length(
    r,
    compounded = compounded,
    include_initial = include_initial
  )
  
  if (avg_dd == 0) {
    return(NA_real_)
  }
  
  return(avg_return * avg_length / avg_dd)
}
