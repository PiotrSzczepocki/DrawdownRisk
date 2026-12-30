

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

cdar <- function(r, alpha = 0.9, compounded = FALSE,
                 include_initial = TRUE) {
  
  # Check alpha
  if (!is.numeric(alpha) || length(alpha) != 1 ||
      !is.finite(alpha) || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single number between 0 and 1.")
  }
  
  # Check input type
  if (!is.numeric(r) &&
      !xts::is.xts(r) &&
      !zoo::is.zoo(r)) {
    stop("'r' must be a numeric vector, xts or zoo object.")
  }
  
  # Check compounded
  if (!is.logical(compounded) ||
      length(compounded) != 1 ||
      is.na(compounded)) {
    stop("'compounded' must be TRUE or FALSE.")
  }
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  
  # Extract data
  if (xts::is.xts(r) || zoo::is.zoo(r)) {
    r_values <- zoo::coredata(r)
  } else {
    r_values <- r
  }
  
  # Check dimensions and data
  if (!is.numeric(r_values) ||
      length(r_values) == 0 ||
      (length(dim(r_values)) == 2 && NCOL(r_values) != 1) ||
      length(dim(r_values)) > 2) {
    stop("'r' must contain non-empty numeric data.")
  }
  
  # Convert to numeric vector
  r_values <- as.numeric(r_values)
  
  # Check finite values
  if (any(!is.finite(r_values))) {
    stop("'r' must contain only finite values.")
  }
  
  # Check compounded returns
  if (compounded && any(r_values <= -1)) {
    stop("Returns must be greater than -1 when compounded = TRUE.")
  }
  
  # Calculate CDaR using C++
  cdar_cpp(
    r = r_values,
    alpha = alpha,
    compounded = compounded,
    include_initial = include_initial
  )
}