#' Calculate CDaR Beta
#'
#' @param r Numeric vector, xts or zoo object of asset returns.
#' @param rm Numeric vector, xts or zoo object of market returns.
#' @param alpha Confidence level between 0 and 1.
#' @param compounded Logical. If TRUE, use compounded cumulative returns.
#'
#' @return CDaR Beta coefficient.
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