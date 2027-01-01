
#' Calculate downside beta coefficients
#'
#' Calculates downside beta coefficients using either a conditional
#' covariance approach or a lower partial moment (LPM) approach.
#'
#' @param r Numeric vector, matrix, xts or zoo object containing asset returns.
#'   Multiple asset return series can be supplied as columns.
#' @param rm Numeric vector, xts or zoo object containing market returns.
#'   Exactly one market return series must be supplied.
#' @param method Character string specifying the estimation method:
#'   \code{"conditional"} or \code{"lpm"}.
#' @param threshold Character string specifying the downside threshold:
#'   \code{"mean"}, \code{"zero"} or \code{"risk_free"}.
#' @param rf Numeric scalar representing the risk-free rate. It must have
#'   the same frequency as the input returns.
#'
#' @return A numeric value for a single asset or a named numeric vector
#'   for multiple assets.
#'
#' @details
#' The conditional method calculates the standard beta using observations
#' for which market returns are less than or equal to the selected threshold.
#'
#' The LPM method calculates beta using lower partial moments. For the
#' mean threshold, both asset and market returns are centered around
#' their respective sample means. For zero and risk-free thresholds,
#' both returns are measured relative to the selected threshold.
#'
#' @examples
#' r <- c(0.02, -0.04, 0.01, -0.08, 0.05, -0.02)
#' rm <- c(0.03, -0.03, 0.02, -0.06, 0.04, -0.01)
#'
#' downside_beta(r, rm, method = "conditional", threshold = "zero")
#' downside_beta(r, rm, method = "lpm", threshold = "mean")
#'
#' @references
#' Harlow, W. V., and Rao, R. K. S. (1989).
#' Asset pricing in a generalized mean-lower partial moment framework.
#' Journal of Financial and Quantitative Analysis, 24(3), 285-311.
#'
#' @importFrom stats cov var

downside_beta_R <- function(
    r,
    rm,
    method = c("conditional", "lpm"),
    threshold = c("mean", "zero", "risk_free"),
    rf = 0
) {
  
  # Check method
  method <- match.arg(method)
  
  # Check threshold
  threshold <- match.arg(threshold)
  
  # Check rf
  if (!is.numeric(rf) ||
      length(rf) != 1 ||
      !is.finite(rf)) {
    stop("'rf' must be a single finite numeric value.")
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
  
  # Determine market threshold
  c_value <- switch(
    threshold,
    mean = mean(rm_values),
    zero = 0,
    risk_free = rf
  )
  
  # Calculate beta for one asset
  calculate_beta <- function(asset_returns) {
    
    if (method == "conditional") {
      
      selected <- rm_values <= c_value
      
      if (sum(selected) < 2) {
        return(NA_real_)
      }
      
      market_var <- var(rm_values[selected])
      
      if (!is.finite(market_var) || market_var == 0) {
        return(NA_real_)
      }
      
      return(
        cov(
          asset_returns[selected],
          rm_values[selected]
        ) / market_var
      )
    }
    
    # LPM method
    market_component <- pmin(rm_values - c_value, 0)
    
    denominator <- sum(market_component^2)
    
    if (!is.finite(denominator) || denominator == 0) {
      return(NA_real_)
    }
    
    if (threshold == "mean") {
      asset_component <- asset_returns - mean(asset_returns)
    } else {
      asset_component <- asset_returns - c_value
    }
    
    numerator <- sum(asset_component * market_component)
    
    return(numerator / denominator)
  }
  
  # Calculate beta for all assets
  beta <- vapply(
    seq_len(NCOL(R)),
    function(j) calculate_beta(R[, j]),
    numeric(1)
  )
  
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
