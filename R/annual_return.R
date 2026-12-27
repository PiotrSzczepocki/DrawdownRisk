
#' Annualized Compounded Return
#'
#' Calculates the annualized compounded return for simple or
#' logarithmic returns.
#'
#' @param r Numeric vector, xts or zoo object containing returns.
#' @param scale Number of observations per year. Defaults to 252
#'   for daily data.
#' @param type Return type: "simple" or "log".
#'
#' @return A numeric value representing the annualized return.
#'
#' @examples
#' r <- c(0.01, -0.02, 0.03, 0.01, -0.01)
#' annual_return(r, scale = 252, type = "simple")
#' annual_return(r, scale = 252, type = "log")
#'
#' @export
annual_return <- function(r, scale = 252, type = "simple") {
  
  type <- match.arg(type, c("simple", "log"))
  
  # Check input type
  valid_r <- is.numeric(r) ||
    xts::is.xts(r) ||
    zoo::is.zoo(r)
  
  if (!valid_r) {
    stop("r must be a numeric vector, xts or zoo object.")
  }
  
  # Extract values
  r_values <- if (xts::is.xts(r) || zoo::is.zoo(r)) {
    as.numeric(zoo::coredata(r))
  } else {
    as.numeric(r)
  }
  
  # Check that input is a single-column series
  if (length(r_values) != NROW(r)) {
    stop("r must contain exactly one column.")
  }
  
  # Check length
  if (length(r_values) == 0) {
    stop("r must not be empty.")
  }
  
  # Check scale
  if (!is.numeric(scale) || length(scale) != 1 ||
      !is.finite(scale) || scale <= 0) {
    stop("scale must be a positive finite number.")
  }
  
  # Check missing and infinite values
  if (any(!is.finite(r_values))) {
    stop("r must not contain NA, NaN or infinite values.")
  }
  
  # Calculate annualized return
  if (type == "simple") {
    
    if (any(r_values <= -1)) {
      stop("Simple returns must be greater than -1.")
    }
    
    annualized_return <- prod(1 + r_values)^(scale / length(r_values)) - 1
    
  } else {
    
    annualized_return <- exp(sum(r_values) * scale / length(r_values)) - 1
    
  }
  
  return(annualized_return)
}
