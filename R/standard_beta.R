#' Standard Beta
#'
#' Calculates the standard beta coefficient as the covariance
#' between asset and market returns divided by the variance
#' of market returns.
#'
#' @param r Numeric vector, xts or zoo object containing asset returns.
#' @param rm Numeric vector, xts or zoo object containing market returns.
#'
#' @return A numeric value representing the standard beta coefficient.
#'
#' @examples
#' r <- c(0.02, -0.01, 0.03, -0.02, 0.01)
#' rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
#' standard_beta(r, rm)
#'
#' @export
standard_beta <- function(r, rm) {
  
  # Check input types
  valid_r <- is.numeric(r) ||
    xts::is.xts(r) ||
    zoo::is.zoo(r)
  
  valid_rm <- is.numeric(rm) ||
    xts::is.xts(rm) ||
    zoo::is.zoo(rm)
  
  if (!valid_r || !valid_rm) {
    stop("Both r and rm must be numeric vectors, xts or zoo objects.")
  }
  
  # Extract values
  r_values <- if (xts::is.xts(r) || zoo::is.zoo(r)) {
    as.numeric(zoo::coredata(r))
  } else {
    as.numeric(r)
  }
  
  rm_values <- if (xts::is.xts(rm) || zoo::is.zoo(rm)) {
    as.numeric(zoo::coredata(rm))
  } else {
    as.numeric(rm)
  }
  
  # Check that inputs are single-column series
  if (length(r_values) != NROW(r) ||
      length(rm_values) != NROW(rm)) {
    stop("Both inputs must contain exactly one column.")
  }
  
  # Check equal lengths
  if (length(r_values) != length(rm_values)) {
    stop("Asset and market returns must have the same length.")
  }
  
  # Check missing and infinite values
  if (any(!is.finite(r_values)) || any(!is.finite(rm_values))) {
    stop("Inputs must not contain NA, NaN or infinite values.")
  }
  
  # Check index compatibility
  if ((xts::is.xts(r) || zoo::is.zoo(r)) &&
      (xts::is.xts(rm) || zoo::is.zoo(rm))) {
    
    if (!identical(zoo::index(r), zoo::index(rm))) {
      stop("Asset and market series must have identical indexes.")
    }
  }
  
  # Check market variance
  if (stats::var(rm_values) == 0) {
    stop("Market returns must have positive variance.")
  }
  
  # Calculate beta
  beta <- stats::cov(r_values, rm_values) /
    stats::var(rm_values)
  
  return(beta)
}