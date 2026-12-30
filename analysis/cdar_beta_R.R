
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
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   cumulative return value of zero is included when identifying
#'   market peaks. If `FALSE`, peak identification starts from the
#'   first observation.
#' @param tail_method Character string specifying the method used
#'   to determine the upper tail of market drawdowns.
#'   `"fractional"` (default) includes a fractional weight at the
#'   tail boundary, while `"floor"` uses
#'   `floor((1-alpha)*T)` observations.
#'
#' @return A numeric value representing the CDaR Beta coefficient.
#'   Returns `NA` if the weighted sum of market losses is zero or
#'   if `tail_method = "floor"` selects no observations.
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
#' For the fractional method, the total weight assigned to the
#' observations is \eqn{(1-\alpha)T}. The largest drawdowns receive
#' weight 1, and the remaining weight is assigned to observations
#' at the tail boundary. If several observations have the same
#' drawdown at the boundary, the remaining weight is distributed
#' equally among them.
#'
#' For the floor method, the total weight assigned to the observations
#' is \eqn{\lfloor(1-\alpha)T\rfloor}. The largest drawdowns receive
#' weight 1, with any remaining weight distributed equally among
#' observations tied at the boundary.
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
#' If the weighted sum of market losses is zero, the function
#' returns `NA`. The floor method also returns `NA` if it selects
#' no observations.
#'
#' @examples
#' r <- c(0.02, -0.03, 0.01, -0.04, 0.02)
#' rm <- c(0.01, -0.02, 0.01, -0.03, 0.01)
#'
#' # CDaR Beta using the fractional method
#' cdar_beta(r, rm, alpha = 0.9)
#'
#' # CDaR Beta using the floor method
#' cdar_beta(r, rm, alpha = 0.9, tail_method = "floor")
#'
#' # CDaR Beta without including the initial value
#' cdar_beta(r, rm, alpha = 0.9, include_initial = FALSE)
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

cdar_beta_R <- function(r, rm, alpha = 0.9,
                      compounded = FALSE,
                      include_initial = TRUE,
                      tail_method = "fractional") {
  
  # Check alpha
  if (!is.numeric(alpha) || length(alpha) != 1 ||
      !is.finite(alpha) || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single number between 0 and 1.")
  }
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  
  # Check tail_method
  if (!is.character(tail_method) ||
      length(tail_method) != 1 ||
      is.na(tail_method) ||
      !tail_method %in% c("fractional", "floor")) {
    stop("'tail_method' must be either 'fractional' or 'floor'.")
  }
  
  # Calculate drawdown beta components
  components <- .drawdown_beta_components(
    r, rm,
    compounded = compounded,
    include_initial = include_initial
  )
  
  asset_loss <- components$asset_loss
  market_loss <- components$market_loss
  
  T <- length(market_loss)
  
  # Calculate observation weights
  weights <- numeric(T)
  
  if (alpha == 0) {
    
    # Include all observations
    weights[] <- 1
    
  } else if (alpha == 1) {
    
    # Select the largest market drawdown(s)
    max_dd <- max(market_loss)
    selected <- market_loss == max_dd
    
    # Treat tied maximum drawdowns equally
    weights[selected] <- 1 / sum(selected)
    
  } else {
    
    # Number of observations in the tail
    q <- (1 - alpha) * T
    
    if (tail_method == "floor") {
      
      # Number of observations included in the tail
      m <- floor(q)
      
      # No observations selected
      if (m == 0) {
        return(NA_real_)
      }
      
      # Determine the boundary drawdown
      sorted_dd <- sort(market_loss, decreasing = TRUE)
      cutoff <- sorted_dd[m]
      
      above <- market_loss > cutoff
      at_boundary <- market_loss == cutoff
      
      n_above <- sum(above)
      n_boundary <- sum(at_boundary)
      
      # Assign weights
      weights[above] <- 1
      
      boundary_weight <- (m - n_above) / n_boundary
      weights[at_boundary] <- boundary_weight
      
    } else {
      
      # Fractional treatment
      m <- floor(q)
      
      if (m == 0) {
        
        # All tail weight is assigned to the maximum drawdown(s)
        cutoff <- max(market_loss)
        
        at_boundary <- market_loss == cutoff
        weights[at_boundary] <- q / sum(at_boundary)
        
      } else {
        
        # Determine the boundary drawdown
        sorted_dd <- sort(market_loss, decreasing = TRUE)
        cutoff <- sorted_dd[m + 1]
        
        above <- market_loss > cutoff
        at_boundary <- market_loss == cutoff
        
        n_above <- sum(above)
        n_boundary <- sum(at_boundary)
        
        # Assign weights
        weights[above] <- 1
        
        boundary_weight <- (q - n_above) / n_boundary
        weights[at_boundary] <- boundary_weight
      }
    }
  }
  
  # Calculate numerator and denominator
  numerator <- sum(weights * asset_loss)
  denominator <- sum(weights * market_loss)
  
  # Check denominator
  if (denominator == 0) {
    return(NA_real_)
  }
  
  # Calculate CDaR Beta
  return(numerator / denominator)
}
