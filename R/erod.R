
#' Calculate Expected Regret of Drawdown (ERoD)
#'
#' Calculates the Expected Regret of Drawdown (ERoD) from a vector
#' of returns. ERoD measures the average excess of absolute drawdowns
#' over a specified threshold.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of returns.
#' @param epsilon Non-negative numeric value specifying the drawdown
#'   threshold. The default is 0.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   investment value is included when calculating drawdowns.
#'   If `FALSE`, drawdowns are calculated using only observed values.
#'
#' @return A numeric value representing the Expected Regret of Drawdown.
#'
#' @details
#' Let \eqn{d_t} denote the absolute drawdown at time \eqn{t},
#' and let \eqn{\epsilon} denote the specified threshold.
#' ERoD is defined as:
#'
#' \deqn{
#' ERoD_{\epsilon} =
#' \frac{1}{T}\sum_{t=1}^{T}(d_t-\epsilon)^+,
#' }
#'
#' where \eqn{(x)^+ = \max(x,0)} and \eqn{T} is the number
#' of observations.
#'
#' The measure represents the average excess drawdown above the
#' threshold across the entire sample. Observations with drawdowns
#' below or equal to the threshold contribute zero to the measure.
#' Therefore, ERoD is not the conditional average of drawdowns
#' exceeding the threshold.
#'
#' When \eqn{\epsilon=0}, ERoD equals the average absolute drawdown.
#'
#' The drawdown series is calculated using [drawdown()], with the
#' same choice of compounded returns and initial investment value.
#'
#' @examples
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#'
#' # ERoD with zero threshold
#' erod(r)
#'
#' # ERoD with a positive threshold
#' erod(r, epsilon = 0.02)
#'
#' # ERoD using geometrically compounded returns
#' erod(r, epsilon = 0.02, compounded = TRUE)
#'
#' # ERoD excluding the initial investment value
#' erod(r, include_initial = FALSE)
#'
#' @seealso [drawdown()], [average_drawdown()], [cdar()]
#'
#' @references
#' Ding, R. and Uryasev, S. (2022).
#' Drawdown Beta and Portfolio Optimization.
#' *Quantitative Finance*, 22(7), 1265-1276.
#' DOI: \doi{10.1080/14697688.2022.2037698}
#'
#' @export

erod <- function(r, epsilon = 0, compounded = FALSE,
                 include_initial = TRUE) {
  
  # Check epsilon
  if (!is.numeric(epsilon) || length(epsilon) != 1 ||
      !is.finite(epsilon) || epsilon < 0) {
    stop("'epsilon' must be a non-negative number.")
  }
  
  # Calculate drawdowns
  dd <- as.numeric(drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  ))
  
  # Calculate ERoD
  return(mean(pmax(dd - epsilon, 0)))
}
