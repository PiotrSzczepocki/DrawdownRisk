
erod_beta <- function(r, rm, epsilon = 1e-6,
                      compounded = FALSE) {
  
  # Check epsilon
  if (!is.numeric(epsilon) || length(epsilon) != 1 ||
      !is.finite(epsilon) || epsilon < 0) {
    stop("'epsilon' must be a non-negative number.")
  }
  
  # Calculate drawdown beta components
  components <- .drawdown_beta_components(
    r, rm, compounded = compounded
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
