
#' Calculate Conditional Drawdown-at-Risk (CDaR)
#'
#' Calculates the Conditional Drawdown-at-Risk (CDaR) from a vector
#' of returns. CDaR is defined as the average of the largest drawdowns
#' in the upper tail of the drawdown distribution.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   a single series of returns.
#' @param alpha Numeric value between 0 and 1 specifying the confidence
#'   level used to determine the upper tail of the drawdown distribution.
#'   The default is 0.9.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   cumulative return value of zero is included when calculating
#'   drawdowns. If `FALSE`, only observed cumulative returns are
#'   considered.
#'
#' @return A numeric value representing the Conditional Drawdown-at-Risk.
#'
#' @details
#' Let \eqn{d_t} denote the absolute drawdown at time \eqn{t}.
#' CDaR is calculated as the average of the largest
#' \eqn{(1-\alpha)T} drawdowns, where \eqn{T} is the number of
#' observations.
#'
#' The CDaR measure can be expressed as:
#'
#' \deqn{
#' CDaR_{\alpha} =
#' \min_{\zeta \in \mathbb{R}}
#' \left\{
#' \zeta + \frac{1}{(1-\alpha)T}
#' \sum_{t=1}^{T}(d_t-\zeta)^+
#' \right\},
#' }
#'
#' where \eqn{(x)^+ = \max(x,0)} and \eqn{\zeta} is an
#' auxiliary threshold parameter.
#'
#' The implementation sorts drawdowns in decreasing order and
#' calculates the average of the upper tail. If the number of
#' observations in the tail is not an integer, the boundary
#' observation is included with a fractional weight.
#'
#' Special cases:
#' \itemize{
#'   \item If \eqn{\alpha=0}, CDaR equals the average drawdown.
#'   \item If \eqn{\alpha=1}, CDaR equals the maximum drawdown.
#' }
#'
#' The drawdown series is calculated using [drawdown()], with the
#' same choices of compounded returns and initial value treatment.
#'
#' @examples
#' r <- c(0.05, -0.02, 0.03, -0.04, 0.02)
#'
#' cdar(r, alpha = 0.9)
#' cdar(r, alpha = 0.5)
#' cdar(r, alpha = 0.9, compounded = TRUE)
#' cdar(r, alpha = 0.9, include_initial = FALSE)
#'
#' @seealso [drawdown()], [max_drawdown()], [average_drawdown()]
#'
#' @references
#' Chekhlov, A., Uryasev, S., and Zabarankin, M. (2005).
#' Drawdown Measure in Portfolio Optimization.
#' *International Journal of Theoretical and Applied Finance*,
#' 8(1), 13-58.
#'
#' @export

cdar_R <- function(r, alpha = 0.9, compounded = FALSE,
                 include_initial = TRUE) {
  
  # Check alpha
  if (!is.numeric(alpha) || length(alpha) != 1 ||
      !is.finite(alpha) || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single number between 0 and 1.")
  }
  
  # Calculate drawdowns
  dd <- as.numeric(drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  ))
  
  # Special cases
  if (alpha == 0) {
    return(mean(dd))
  }
  
  if (alpha == 1) {
    return(max(dd))
  }
  
  # Sort drawdowns in decreasing order
  dd_sorted <- sort(dd, decreasing = TRUE)
  
  # Number of observations in the upper tail
  tail_n <- (1 - alpha) * length(dd)
  
  # Full and fractional observations
  n_full <- floor(tail_n)
  fraction <- tail_n - n_full
  
  # Sum of the largest drawdowns
  tail_sum <- 0
  
  if (n_full > 0) {
    tail_sum <- sum(dd_sorted[seq_len(n_full)])
  }
  
  if (fraction > 0) {
    tail_sum <- tail_sum +
      fraction * dd_sorted[n_full + 1]
  }
  
  # Calculate CDaR
  return(tail_sum / tail_n)
}
