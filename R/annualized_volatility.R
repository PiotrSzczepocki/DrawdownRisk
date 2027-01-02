
#' Calculate Annualized Volatility
#'
#' Calculates annualized volatility as the standard deviation of returns
#' multiplied by the square root of the annualization factor.
#'
#' @param r Numeric vector, matrix, xts or zoo object containing returns.
#'   Multiple return series can be supplied as columns.
#' @param scale Number of periods per year. Defaults to 252 for daily data.
#'
#' @return A numeric value for a single return series or a named numeric
#'   vector for multiple return series.
#'
#' @details
#' The annualized volatility is calculated as:
#'
#' \deqn{
#' \sigma_{ann} = sd(r) \sqrt{scale}
#' }
#'
#' The standard deviation is calculated using the sample standard
#' deviation with denominator n - 1.
#'
#' The function accepts both simple and logarithmic returns.
#' No conversion between return types is performed.
#'
#' @examples
#' r <- c(0.01, -0.02, 0.015, -0.005, 0.02)
#'
#' annualized_volatility(r)
#' annualized_volatility(r, scale = 12)
#'
#' @export
annualized_volatility <- function(r, scale = 252) {
  
  # Check scale
  if (!is.numeric(scale) ||
      length(scale) != 1 ||
      !is.finite(scale) ||
      scale <= 0) {
    stop("'scale' must be a single positive finite numeric value.")
  }
  
  # Check input type
  valid_r <- is.numeric(r) ||
    is.matrix(r) ||
    xts::is.xts(r) ||
    zoo::is.zoo(r)
  
  if (!valid_r) {
    stop("'r' must be a numeric vector, matrix, xts or zoo object.")
  }
  
  # Extract returns
  if (xts::is.xts(r) || zoo::is.zoo(r)) {
    R <- zoo::coredata(r)
  } else {
    R <- r
  }
  
  if (is.null(dim(R))) {
    R <- matrix(R, ncol = 1)
  }
  
  if (!is.numeric(R) ||
      length(dim(R)) != 2 ||
      NCOL(R) == 0) {
    stop("'r' must contain numeric return series.")
  }
  
  if (NROW(R) < 2) {
    stop("'r' must contain at least two observations.")
  }
  
  if (any(!is.finite(R))) {
    stop("Inputs must not contain NA, NaN or infinite values.")
  }
  
  # Calculate annualized volatility
  volatility <- apply(R, 2, stats::sd) * sqrt(scale)
  
  # Preserve asset names
  asset_names <- colnames(R)
  
  if (!is.null(asset_names)) {
    names(volatility) <- asset_names
  }
  
  if (NCOL(R) == 1) {
    return(as.numeric(volatility))
  }
  
  return(volatility)
}
