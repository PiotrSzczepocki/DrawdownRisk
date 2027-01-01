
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
#' @importFrom stats cov var
#' @export
downside_beta <- function(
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
  
  # Preserve asset names
  asset_names <- colnames(R)
  
  # Determine market threshold
  c_value <- switch(
    threshold,
    mean = mean(rm_values),
    zero = 0,
    risk_free = rf
  )
  
  # Calculate beta coefficients
  if (method == "conditional") {
    
    # Select observations below or equal to the threshold
    selected <- rm_values <= c_value
    
    if (sum(selected) < 2) {
      beta <- rep(NA_real_, NCOL(R))
      
    } else {
      
      # Center market returns within the selected sample
      rm_selected <- rm_values[selected]
      rm_centered <- rm_selected - mean(rm_selected)
      
      denominator <- sum(rm_centered^2)
      
      if (!is.finite(denominator) || denominator == 0) {
        beta <- rep(NA_real_, NCOL(R))
        
      } else {
        
        # Use crossprod to calculate all asset-market covariances
        # simultaneously. Centering asset returns is unnecessary
        # because the centered market returns sum to zero.
        market_component <- numeric(length(rm_values))
        market_component[selected] <- rm_centered
        
        numerator <- crossprod(R, market_component)
        
        beta <- as.numeric(numerator) / denominator
      }
    }
    
  } else {
    
    # LPM method
    market_component <- pmin(rm_values - c_value, 0)
    
    denominator <- sum(market_component^2)
    
    if (!is.finite(denominator) || denominator == 0) {
      beta <- rep(NA_real_, NCOL(R))
      
    } else {
      
      # Calculate all asset-market products simultaneously
      numerator <- as.numeric(crossprod(R, market_component))
      
      # Center asset returns around their own means for the
      # mean-based threshold, or around the selected threshold
      # for zero and risk-free thresholds.
      if (threshold == "mean") {
        numerator <- numerator -
          colMeans(R) * sum(market_component)
      } else {
        numerator <- numerator -
          c_value * sum(market_component)
      }
      
      beta <- numerator / denominator
    }
  }
  
  # Preserve asset names
  if (!is.null(asset_names)) {
    names(beta) <- asset_names
  }
  
  # Return a scalar for a single asset
  if (NCOL(R) == 1) {
    return(as.numeric(beta))
  }
  
  return(beta)
}
