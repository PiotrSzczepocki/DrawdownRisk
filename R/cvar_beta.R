
#' Calculate CVaR beta coefficients
#'
#' Calculates CVaR beta coefficients using a lower-tail risk identifier
#' based on the empirical distribution of market returns.
#'
#' @param r Numeric vector, matrix, xts or zoo object containing asset returns.
#'   Multiple asset return series can be supplied as columns.
#' @param rm Numeric vector, xts or zoo object containing market returns.
#'   Exactly one market return series must be supplied.
#' @param alpha Confidence level. Must be a single numeric value
#'   strictly between 0 and 1. The default is 0.95.
#'
#' @return A numeric value for a single asset or a named numeric vector
#'   for multiple assets.
#'
#' @details
#' The CVaR beta coefficient measures the sensitivity of an asset to
#' market losses in the lower tail of the market return distribution.
#'
#' The coefficient is based on the CVaR deviation measure introduced
#' by Rockafellar, Uryasev and Zabarankin (2006). It is calculated as
#' the ratio of the asset's expected deviation from its mean, weighted
#' by a market risk identifier, to the corresponding market deviation:
#'
#' \deqn{
#' \beta_i^{CVaR} =
#' \frac{E[(E(r_i)-r_i)Q^*]}
#' {E[(E(r_m)-r_m)Q^*]}
#' }
#'
#' where Q* is a risk identifier associated with the CVaR deviation
#' of market returns.
#'
#' The function uses the confidence-level convention, where alpha
#' represents the confidence level and the lower-tail probability is
#' equal to 1 - alpha. For example, alpha = 0.95 corresponds to
#' the worst 5 percent of market returns.
#'
#' In the empirical implementation, observations strictly below the
#' empirical VaR threshold receive full weights, while observations
#' at the threshold receive equal fractional weights. This ensures
#' that the total weight assigned to the lower tail corresponds exactly
#' to (1 - alpha) times the sample size, including when this quantity
#' is not an integer or when ties occur at the VaR threshold.
#'
#' The resulting weights are normalized to sum to one. The beta
#' coefficient is then calculated using the weighted deviations
#' of asset and market returns from their respective sample means.
#'
#' When there are no observations with positive market deviation
#' in the selected lower tail, the function returns NA.
#'
#' The empirical construction follows the general risk-identifier
#' formulation in Equation (77) of Rockafellar, Uryasev and
#' Zabarankin (2006). Equation (78) provides a simplified conditional
#' expectation representation when the market return distribution
#' has no probability mass at the VaR threshold.
#'
#' @examples
#' r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
#' rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
#'
#' cvar_beta(r, rm, alpha = 0.95)
#'
#' @references
#' Rockafellar, R. T., Uryasev, S., and Zabarankin, M. (2006).
#' Optimality conditions in portfolio analysis with general deviation measures.
#' Mathematical Programming, 108, 515-540.
#'
#' @export

cvar_beta <- function(r, rm, alpha = 0.95) {
  
  # Check alpha
  if (!is.numeric(alpha) ||
      length(alpha) != 1 ||
      !is.finite(alpha) ||
      alpha <= 0 ||
      alpha >= 1) {
    stop("'alpha' must be a single finite numeric value between 0 and 1.")
  }
  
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
      "Both inputs must be numeric vectors, a numeric matrix, xts or zoo objects."
    )
  }
  
  # Extract asset returns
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
  
  # Extract market returns
  if (xts::is.xts(rm) || zoo::is.zoo(rm)) {
    rm_values <- as.numeric(zoo::coredata(rm))
  } else {
    rm_values <- as.numeric(rm)
  }
  
  if (length(rm_values) != NROW(rm)) {
    stop("'rm' must contain exactly one return series.")
  }
  
  if (NROW(R) != length(rm_values)) {
    stop(
      "Asset and market returns must have the same number of observations."
    )
  }
  
  if (any(!is.finite(R)) || any(!is.finite(rm_values))) {
    stop("Inputs must not contain NA, NaN or infinite values.")
  }
  
  # Check indexes
  if ((xts::is.xts(r) || zoo::is.zoo(r)) &&
      (xts::is.xts(rm) || zoo::is.zoo(rm))) {
    
    if (!identical(zoo::index(r), zoo::index(rm))) {
      stop(
        "Asset and market series must have identical indexes."
      )
    }
  }
  
  # Number of observations in the lower tail
  n_obs <- length(rm_values)
  q <- (1 - alpha) * n_obs
  m <- floor(q)
  
  # Empirical VaR threshold
  sorted_rm <- sort(rm_values)
  var_index <- ceiling(q)
  var_threshold <- sorted_rm[var_index]
  
  # Identify observations below and at the boundary
  below <- rm_values < var_threshold
  at_boundary <- rm_values == var_threshold
  
  n_below <- sum(below)
  n_boundary <- sum(at_boundary)
  
  # Fractional weight assigned to boundary observations
  boundary_weight <- (q - n_below) / n_boundary
  
  # Construct risk-identifier weights
  weights <- numeric(n_obs)
  
  weights[below] <- 1
  weights[at_boundary] <- boundary_weight
  
  # Normalize weights
  weights <- weights / sum(weights)
  
  # Calculate CVaR beta
  mean_assets <- colMeans(R)
  mean_market <- mean(rm_values)
  
  numerator <- mean_assets - as.numeric(crossprod(weights, R))
  denominator <- mean_market - sum(weights * rm_values)
  
  if (!is.finite(denominator) || denominator <= 0) {
    beta <- rep(NA_real_, NCOL(R))
  } else {
    beta <- numerator / denominator
  }
  
  # Preserve asset names
  asset_names <- colnames(R)
  
  if (!is.null(asset_names)) {
    names(beta) <- asset_names
  }
  
  if (NCOL(R) == 1) {
    return(as.numeric(beta))
  }
  
  return(beta)
}
