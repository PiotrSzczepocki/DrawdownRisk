
#' Calculate Expected Regret of Drawdown Beta
#'
#' Calculates the Expected Regret of Drawdown (ERoD) Beta coefficient
#' for an asset relative to a market benchmark. The coefficient
#' compares asset and market losses during periods when the market
#' drawdown reaches or exceeds a specified threshold.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   asset returns.
#' @param rm A numeric vector, an xts object, or a zoo object containing
#'   market benchmark returns.
#' @param epsilon Non-negative numeric value specifying the market
#'   drawdown threshold used to select periods. The default is
#'   \eqn{10^{-6}}.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   cumulative return value of zero is included as a potential
#'   market peak. If `FALSE`, peak identification starts from the
#'   first observed cumulative return.
#'
#' @return A numeric value representing the ERoD Beta coefficient.
#'   Returns `NA` if the sum of selected market losses is zero.
#'
#' @details
#' Let \eqn{d_t^M} denote the absolute market drawdown at time \eqn{t},
#' and let \eqn{L_t^i} and \eqn{L_t^M} denote the asset and market
#' losses, respectively, measured relative to the most recent market
#' peak.
#'
#' The ERoD Beta coefficient is defined as:
#'
#' \deqn{
#' \beta_{\mathrm{ERoD}_{\epsilon}}^i =
#' \frac{
#' \sum_{t=1}^{T} I(d_t^M \geq \epsilon)L_t^i
#' }{
#' \sum_{t=1}^{T} I(d_t^M \geq \epsilon)L_t^M
#' }.
#' }
#'
#' Here, \eqn{I(\cdot)} is the indicator function and
#' \eqn{\epsilon} is the market drawdown threshold.
#'
#' Both asset and market losses are measured relative to the same
#' market peak. The selected periods are determined exclusively
#' by the market drawdown.
#'
#' If the denominator is zero, the function returns `NA`.
#'
#' The cumulative return paths and drawdown components are calculated
#' using the internal drawdown beta calculation helper, with the
#' selected method of cumulative return calculation.
#'
#' @examples
#' r <- c(0.02, -0.03, 0.01, -0.04, 0.02)
#' rm <- c(0.01, -0.02, 0.01, -0.03, 0.01)
#'
#' # ERoD Beta with the default threshold
#' erod_beta(r, rm)
#'
#' # ERoD Beta with a zero threshold
#' erod_beta(r, rm, epsilon = 0)
#'
#' # ERoD Beta using geometrically compounded returns
#' erod_beta(r, rm, epsilon = 1e-6, compounded = TRUE)
#'
#' @seealso [erod()], [cdar_beta()], [cdar()]
#'
#' @references
#' Ding, R. and Uryasev, S. (2022).
#' Drawdown Beta and Portfolio Optimization.
#' *Quantitative Finance*, 22(7), 1265-1276.
#' DOI: \doi{10.1080/14697688.2022.2037698}
#'
#' @export

erod_beta <- function(r, rm, epsilon = 1e-6,
                      compounded = FALSE,
                      include_initial = TRUE) {
  
  # Check epsilon
  if (!is.numeric(epsilon) || length(epsilon) != 1 ||
      !is.finite(epsilon) || epsilon < 0) {
    stop("'epsilon' must be a non-negative number.")
  }
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  
  # Calculate drawdown beta components
  components <- .drawdown_beta_components(
    r, rm,
    compounded = compounded,
    include_initial = include_initial
  )
  
  # Select periods based on market drawdown
  selected <- components$market_loss >= epsilon
  
  # Check denominator
  denominator <- sum(components$market_loss[selected])
  
  if (denominator == 0) {
    return(NA_real_)
  }
  
  # Calculate ERoD Beta
  numerator <- sum(components$asset_loss[selected])
  
  return(numerator / denominator)
}
