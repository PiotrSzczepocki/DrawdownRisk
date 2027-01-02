#' Calculate Average Percentage Drawdown
#'
#' Calculates the average percentage drawdown from a vector of
#' simple returns.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of simple returns.
#'
#' @return A numeric value representing the average percentage drawdown,
#'   expressed as a proportion (e.g. 0.10 represents 10%).
#'
#' @details
#' Let \eqn{DD_t^{pct}} denote the percentage drawdown at time
#' \eqn{t}. The average percentage drawdown is defined as:
#'
#' \deqn{AveDD^{pct} = \frac{1}{T}\sum_{t=1}^{T}DD_t^{pct}.}
#'
#' The average is calculated over all observations, including periods
#' when the drawdown is zero.
#'
#' Percentage drawdowns are calculated using [drawdown_pct()].
#'
#' @examples
#' r <- c(0.10, 0.05, -0.08, -0.04, 0.03)
#'
#' average_drawdown_pct(r)
#'
#' @seealso [drawdown_pct()], [max_drawdown_pct()],
#'   [average_drawdown()]
#'
#' @export

average_drawdown_pct <- function(r) {
  
  dd <- drawdown_pct(r)
  
  mean(as.numeric(dd))
  
}