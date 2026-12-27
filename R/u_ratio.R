#' U-ratio
#'
#' Calculates the U-ratio as the ratio of average daily return
#' to average daily drawdown divided by average drawdown length.
#'
#' @param r Numeric vector of returns.
#' @param compounded Logical. If TRUE, cumulative returns are compounded.
#'   If FALSE, cumulative returns are calculated as sums.
#'
#' @return U-ratio.
#'
#' @examples
#' r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
#' u_ratio(r)
#'
#' @export
u_ratio <- function(r, compounded = FALSE) {
  
  avg_return <- mean(r)
  
  avg_dd <- average_drawdown(r, compounded = compounded)
  
  avg_length <- average_drawdown_length(
    r,
    compounded = compounded
  )
  
  if (avg_dd == 0) {
    return(NA_real_)
  }
  
  return(avg_return * avg_length / avg_dd)
}