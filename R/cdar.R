
cdar <- function(r, alpha = 0.9, compounded = FALSE) {
  
  # Check alpha
  if (!is.numeric(alpha) || length(alpha) != 1 ||
      !is.finite(alpha) || alpha < 0 || alpha > 1) {
    stop("'alpha' must be a single number between 0 and 1.")
  }
  
  # Calculate drawdowns
  dd <- as.numeric(drawdown(r, compounded = compounded))
  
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
