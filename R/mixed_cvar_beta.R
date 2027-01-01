
#' Calculate Mixed CVaR beta coefficients
#'
#' Calculates Mixed CVaR beta coefficients using a weighted combination
#' of lower-tail risk identifiers associated with different CVaR levels.
#'
#' @param r Numeric vector, matrix, xts or zoo object containing asset returns.
#'   Multiple asset return series can be supplied as columns.
#' @param rm Numeric vector, xts or zoo object containing market returns.
#'   Exactly one market return series must be supplied.
#' @param alphas Numeric vector of confidence levels, each strictly between
#'   0 and 1. The default is c(0.90, 0.95, 0.99).
#' @param weights Numeric vector of positive weights corresponding to
#'   the confidence levels in alphas. Must sum to 1.
#'   If NULL, equal weights are used.
#'
#' @return A numeric value for a single asset or a named numeric vector
#'   for multiple assets.
#'
#' @details
#' Mixed CVaR beta is based on a weighted combination of CVaR risk
#' identifiers corresponding to different confidence levels.
#'
#' The combined risk identifier is defined as:
#'
#' \deqn{
#' Q^* = \sum_{k=1}^{m} \lambda_k Q_k^*
#' }
#'
#' where lambda_k are positive weights summing to one and Q_k^*
#' are risk identifiers associated with the individual CVaR levels.
#'
#' The coefficient is calculated as:
#'
#' \deqn{
#' \beta_i^{MCVaR} =
#' \frac{E[(E(r_i)-r_i)Q^*]}
#' {E[(E(r_m)-r_m)Q^*]}
#' }
#'
#' The function uses the confidence-level convention, where alpha
#' represents the confidence level and the lower-tail probability
#' is equal to 1 - alpha.
#'
#' For each confidence level, observations strictly below the empirical
#' VaR threshold receive full weights, while observations at the threshold
#' receive equal fractional weights. The resulting risk identifiers are
#' normalized before being combined.
#'
#' @examples
#' r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
#' rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
#'
#' mixed_cvar_beta(r, rm)
#'
#' @references
#' Rockafellar, R. T., Uryasev, S., and Zabarankin, M. (2006).
#' Optimality conditions in portfolio analysis with general deviation measures.
#' Mathematical Programming, 108, 515-540.
#'
#' @export
mixed_cvar_beta <- function(
    r,
    rm,
    alphas = c(0.90, 0.95, 0.99),
    weights = NULL
) {
  
  # Check alphas
  if (!is.numeric(alphas) ||
      length(alphas) == 0 ||
      any(!is.finite(alphas)) ||
      any(alphas <= 0 | alphas >= 1)) {
    stop("'alphas' must be a non-empty numeric vector with values between 0 and 1.")
  }
  
  if (anyDuplicated(alphas)) {
    stop("'alphas' must not contain duplicated values.")
  }
  
  # Check weights
  if (is.null(weights)) {
    weights <- rep(1 / length(alphas), length(alphas))
  } else {
    
    if (!is.numeric(weights) ||
        length(weights) != length(alphas) ||
        any(!is.finite(weights)) ||
        any(weights <= 0)) {
      stop(
        "'weights' must be a positive numeric vector ",
        "with the same length as 'alphas'."
      )
    }
    
    if (!isTRUE(all.equal(sum(weights), 1))) {
      stop("'weights' must sum to 1.")
    }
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
  
  # Construct combined risk identifier
  n_obs <- length(rm_values)
  combined_weights <- numeric(n_obs)
  
  for (k in seq_along(alphas)) {
    
    q <- (1 - alphas[k]) * n_obs
    
    # Empirical VaR threshold
    sorted_rm <- sort(rm_values)
    var_index <- ceiling(q)
    var_threshold <- sorted_rm[var_index]
    
    # Identify observations below and at the boundary
    below <- rm_values < var_threshold
    at_boundary <- rm_values == var_threshold
    
    n_below <- sum(below)
    n_boundary <- sum(at_boundary)
    
    # Fractional boundary weight
    boundary_weight <- (q - n_below) / n_boundary
    
    # Construct risk identifier
    q_k <- numeric(n_obs)
    
    q_k[below] <- 1
    q_k[at_boundary] <- boundary_weight
    
    # Normalize risk identifier
    q_k <- q_k / sum(q_k)
    
    # Add weighted risk identifier
    combined_weights <- combined_weights + weights[k] * q_k
  }
  
  # Calculate Mixed CVaR beta
  mean_assets <- colMeans(R)
  mean_market <- mean(rm_values)
  
  numerator <- mean_assets -
    as.numeric(crossprod(combined_weights, R))
  
  denominator <- mean_market -
    sum(combined_weights * rm_values)
  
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
