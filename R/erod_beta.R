#' Calculate Expected Regret of Drawdown Beta
#'
#' Calculates the Expected Regret of Drawdown (ERoD) Beta coefficient
#' for one or multiple assets relative to a market benchmark.
#'
#' @param r Numeric vector, numeric matrix, xts or zoo object
#'   containing asset returns. Each column represents a separate asset.
#' @param rm Numeric vector, xts or zoo object containing market returns.
#'   Must contain exactly one return series.
#' @param epsilon Non-negative numeric value specifying the market
#'   drawdown threshold. Default is 1e-6.
#' @param compounded Logical. If FALSE (default), cumulative returns
#'   are calculated as cumulative sums. If TRUE, geometric compounding
#'   is used.
#' @param include_initial Logical. If TRUE (default), the initial
#'   cumulative return value of zero is included as a potential
#'   market peak.
#'
#' @return A numeric value for one asset, or a named numeric vector
#'   for multiple assets.
#'
#' @export
erod_beta <- function(r, rm, epsilon = 1e-6,
                      compounded = FALSE,
                      include_initial = TRUE) {
  
  # Check epsilon
  if (!is.numeric(epsilon) || length(epsilon) != 1 ||
      !is.finite(epsilon) || epsilon < 0) {
    stop("'epsilon' must be a non-negative number.")
  }
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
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
    stop("Both inputs must be numeric vectors, a numeric matrix, ",
         "xts or zoo objects.")
  }
  
  # Extract asset returns
  R <- if (xts::is.xts(r) || zoo::is.zoo(r)) {
    zoo::coredata(r)
  } else {
    r
  }
  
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
  
  if (length(rm_values) != NROW(rm)) {
    stop("'rm' must contain exactly one return series.")
  }
  
  if (NROW(R) != length(rm_values)) {
    stop("Asset and market returns must have the same number of observations.")
  }
  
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
  
  # Calculate ERoD Beta for each asset
  beta <- numeric(NCOL(R))
  
  for (j in seq_len(NCOL(R))) {
    
    components <- .drawdown_beta_components(
      r = R[, j],
      rm = rm_values,
      compounded = compounded,
      include_initial = include_initial
    )
    
    selected <- components$market_loss >= epsilon
    
    denominator <- sum(components$market_loss[selected])
    
    if (denominator == 0) {
      beta[j] <- NA_real_
    } else {
      numerator <- sum(components$asset_loss[selected])
      beta[j] <- numerator / denominator
    }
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
