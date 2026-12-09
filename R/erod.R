
erod <- function(r, epsilon = 0, compounded = FALSE) {
  
  # Check epsilon
  if (!is.numeric(epsilon) || length(epsilon) != 1 ||
      !is.finite(epsilon) || epsilon < 0) {
    stop("'epsilon' must be a non-negative number.")
  }
  
  # Calculate drawdowns
  dd <- as.numeric(drawdown(r, compounded = compounded))
  
  # Calculate ERoD
  return(mean(pmax(dd - epsilon, 0)))
}
