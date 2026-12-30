#' Standard Beta
#'
#' Calculates the standard beta coefficient as the covariance
#' between asset and market returns divided by the variance
#' of market returns.
#'
#' The function supports both a single asset return series and
#' multiple asset return series supplied as a numeric matrix,
#' xts or zoo object. When multiple asset series are provided,
#' beta coefficients are calculated simultaneously using
#' matrix operations.
#'
#' @param r Numeric vector, numeric matrix, xts or zoo object
#' containing asset returns. Each column represents a separate
#' asset when multiple series are supplied.
#' @param rm Numeric vector, xts or zoo object containing
#' market returns. Must contain exactly one return series.
#'
#' @return A numeric value representing the standard beta
#' coefficient for a single asset. For multiple assets,
#' a named numeric vector of beta coefficients is returned,
#' with names corresponding to the columns of \code{r}
#' when available.
#'
#' @examples
#' # Single asset
#' r <- c(0.02, -0.01, 0.03, -0.02, 0.01)
#' rm <- c(0.01, -0.02, 0.02, -0.01, 0.01)
#' standard_beta(r, rm)
#'
#' # Multiple assets
#' R <- cbind(
#'   Asset1 = r,
#'   Asset2 = c(0.01, -0.02, 0.02, -0.01, 0.03)
#' )
#' standard_beta(R, rm)
#'
#' @export
standard_beta <- function(r, rm) {
  
  # Check input types
  valid_r <- is.numeric(r) ||
    is.matrix(r) ||
    xts::is.xts(r) ||
    zoo::is.zoo(r)
  
  valid_rm <- is.numeric(rm) ||
    xts::is.xts(rm) ||
    zoo::is.zoo(rm)
  
  if (!valid_r || !valid_rm) {
    stop(
      "Both inputs must be numeric vectors, a numeric matrix, ",
      "xts or zoo objects."
    )
  }
  
  # Extract asset returns
  if (xts::is.xts(r) || zoo::is.zoo(r)) {
    R <- zoo::coredata(r)
  } else {
    R <- r
  }
  
  # Convert asset returns to matrix
  if (is.null(dim(R))) {
    R <- matrix(R, ncol = 1)
  }
  
  if (!is.numeric(R) || length(dim(R)) != 2) {
    stop("'r' must contain numeric return series.")
  }
  
  # Extract market returns
  rm_values <- if (xts::is.xts(rm) || zoo::is.zoo(rm)) {
    as.numeric(zoo::coredata(rm))
  } else {
    as.numeric(rm)
  }
  
  # Check that market returns are a single series
  if (length(rm_values) != NROW(rm)) {
    stop("'rm' must contain exactly one return series.")
  }
  
  # Check equal number of observations
  if (NROW(R) != length(rm_values)) {
    stop("Asset and market returns must have the same number of observations.")
  }
  
  # Check missing and infinite values
  if (any(!is.finite(R)) || any(!is.finite(rm_values))) {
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
  rm_centered <- rm_values - mean(rm_values)
  denominator <- sum(rm_centered^2)
  
  if (denominator == 0) {
    stop("Market returns must have positive variance.")
  }
  
  # Calculate beta for all assets simultaneously
  R_centered_product <- crossprod(R, rm_centered)
  
  beta <- drop(R_centered_product) / denominator
  
  # Preserve asset names
  asset_names <- colnames(R)
  
  if (!is.null(asset_names)) {
    names(beta) <- asset_names
  }
  
  # Return a scalar for a single asset
  if (NCOL(R) == 1) {
    return(as.numeric(beta))
  }
  
  return(beta)
}
