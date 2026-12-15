
#' Calculate Conditional Drawdown-at-Risk Beta
#'
#' Calculates the Conditional Drawdown-at-Risk (CDaR) Beta coefficient
#' for an asset relative to a market benchmark. The coefficient compares
#' asset and market losses during periods associated with the largest
#' market drawdowns.
#'
#' @param r A numeric vector, an xts object, or a zoo object containing
#'   asset returns.
#' @param rm A numeric vector, an xts object, or a zoo object containing
#'   market benchmark returns.
#' @param alpha Numeric confidence level between 0 and 1 specifying
#'   the fraction of the largest market drawdowns to be included.
#'   The default is 0.9, corresponding to the largest 10 percent
#'   of market drawdowns.
#' @param compounded Logical. If `FALSE` (default), cumulative returns
#'   are calculated as the cumulative sum of returns. If `TRUE`,
#'   cumulative returns are calculated using geometric compounding.
#'
#' @return A numeric value representing the CDaR Beta coefficient.
#'   Returns `NA` if the weighted sum of market losses is zero.
#'
#' @details
#' Let \eqn{L_t^i} and \eqn{L_t^M} denote the asset and market losses,
#' respectively, measured relative to the most recent market peak.
#'
#' The CDaR Beta coefficient is defined as:
#'
#' \deqn{
#' \beta_{\mathrm{CDaR}_{\alpha}}^i =
#' \frac{\sum_{t=1}^{T}\omega_t L_t^i}
#' {\sum_{t=1}^{T}\omega_t L_t^M},
#' }
#'
#' where \eqn{\omega_t} are observation weights determined by the
#' upper tail of the market drawdown distribution.
#'
#' For \eqn{0 \leq \alpha < 1}, the total weight assigned to the
#' observations is \eqn{(1-\alpha)T}. Observations with market
#' drawdowns strictly above the tail boundary receive weight 1.
#' The remaining weight is assigned to observations at the boundary.
#'
#' If several observations have the same market drawdown at the
#' boundary, the remaining weight is distributed equally among them.
#' This ensures that the total weight is preserved, including when
#' the number of observations in the upper tail is not an integer.
#'
#' Asset and market losses are measured relative to the same
#' market peak. The selection of observations is based exclusively
#' on market drawdowns.
#'
#' Special cases:
#' \itemize{
#'   \item If \eqn{\alpha=0}, all observations receive weight 1.
#'   \item If \eqn{\alpha=1}, only observations corresponding to
#'   the maximum market drawdown receive weight, distributed equally
#'   among tied maximum drawdowns.
#' }
#'
#' The cumulative return paths and drawdown components are calculated
#' using the internal drawdown beta calculation helper.
#'
#' If the weighted sum of market losses is zero, the function returns
#' `NA`.
#'
#' @examples
#' r <- c(0.02, -0.03, 0.01, -0.04, 0.02)
#' rm <- c(0.01, -0.02, 0.01, -0.03, 0.01)
#'
#' # CDaR Beta using the largest 10 percent of market drawdowns
#' cdar_beta(r, rm, alpha = 0.9)
#'
#' # CDaR Beta using the largest 50 percent of market drawdowns
#' cdar_beta(r, rm, alpha = 0.5)
#'
#' # CDaR Beta using geometrically compounded returns
#' cdar_beta(r, rm, alpha = 0.9, compounded = TRUE)
#'
#' @seealso [erod_beta()], [cdar()], [erod()]
#'
#' @references
#' Ding, R. and Uryasev, S. (2022).
#' Drawdown Beta and Portfolio Optimization.
#' *Quantitative Finance*, 22(7), 1265-1276.
#' DOI: \doi{10.1080/14697688.2022.2037698}
#'
#' @export


cdar_beta <- function(r, rm, alpha = 0.9,
                      compounded = FALSE) {
  
  # Check alpha
  if (!is.numeric(alpha) || length(alpha) != 1 ||
      !is.finite(alpha) || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single number between 0 and 1.")
  }
  
  # Calculate drawdown beta components
  components <- .drawdown_beta_components(
    r, rm, compounded = compounded
  )
  
  asset_loss <- components$asset_loss
  market_loss <- components$market_loss
  
  T <- length(market_loss)
  
  # Calculate observation weights
  weights <- numeric(T)
  
  if (alpha == 1) {
    
    # Select the largest market drawdown(s)
    max_dd <- max(market_loss)
    selected <- market_loss == max_dd
    
    # Treat tied maximum drawdowns equally
    weights[selected] <- 1 / sum(selected)
    
  } else {
    
    # Number of observations in the tail
    q <- (1 - alpha) * T
    
    # Determine the boundary drawdown
    sorted_dd <- sort(market_loss, decreasing = TRUE)
    cutoff <- sorted_dd[ceiling(q)]
    
    # Identify observations above and at the boundary
    above <- market_loss > cutoff
    at_boundary <- market_loss == cutoff
    
    n_above <- sum(above)
    n_boundary <- sum(at_boundary)
    
    # Assign weights
    weights[above] <- 1
    
    boundary_weight <- (q - n_above) / n_boundary
    boundary_weight <- max(0, min(1, boundary_weight))
    
    weights[at_boundary] <- boundary_weight
  }
  
  # Calculate numerator and denominator
  numerator <- sum(weights * asset_loss)
  denominator <- sum(weights * market_loss)
  
  if (denominator == 0) {
    return(NA_real_)
  }
  
  return(numerator / denominator)
}