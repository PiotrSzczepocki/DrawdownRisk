
#' Calculate Maximum Percentage Drawdown
#'
#' Calculates the maximum percentage drawdown from a vector of
#' simple returns. The maximum percentage drawdown is the largest
#' relative decline in investment value from its running maximum.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of simple returns.
#'
#' @return A numeric value representing the maximum percentage drawdown,
#'   expressed as a proportion (e.g. 0.25 represents 25%).
#'
#' @details
#' Let \eqn{DD_t^{pct}} denote the percentage drawdown at time
#' \eqn{t}. The maximum percentage drawdown is defined as:
#'
#' \deqn{MaxDD^{pct} = \max_{1 \leq t \leq T} DD_t^{pct}.}
#'
#' The percentage drawdown series is calculated using
#' [drawdown_pct()], including the initial investment value
#' \eqn{W_0=1} when determining the running maximum.
#'
#' @examples
#' r <- c(0.10, 0.05, -0.08, -0.04, 0.03)
#'
#' # Maximum percentage drawdown
#' max_drawdown_pct(r)
#'
#' @seealso [drawdown_pct()], [max_drawdown()]
#'
#' @export


max_drawdown_pct <- function(r) {
  dd <- drawdown_pct(r)
  return(max(as.numeric(dd)))
}