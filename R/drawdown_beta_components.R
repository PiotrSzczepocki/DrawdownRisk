#include <functional>
.drawdown_beta_components <- function(r, rm,
                                      compounded = FALSE,
                                      include_initial = TRUE) {
  
  # Validate compounded
  if (!is.logical(compounded) ||
      length(compounded) != 1 ||
      is.na(compounded)) {
    stop("'compounded' must be TRUE or FALSE.")
  }
  # Validate include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  # Extract return values
  get_returns <- function(x, name) {
    
    if (xts::is.xts(x) || zoo::is.zoo(x)) {
      if (NCOL(x) != 1) {
        stop("'", name, "' must contain only one return series.")
      }
      return(as.numeric(zoo::coredata(x)))
    }
    
    if (!is.numeric(x) || !is.null(dim(x))) {
      stop("'", name, "' must be a numeric vector, xts or zoo object.")
    }
    
    as.numeric(x)
  }
  
  r_values <- get_returns(r, "r")
  rm_values <- get_returns(rm, "rm")
  
  # Check lengths and observations
  if (length(r_values) != length(rm_values)) {
    stop("'r' and 'rm' must have the same length.")
  }
  
  if (length(r_values) == 0 ||
      any(!is.finite(r_values)) ||
      any(!is.finite(rm_values))) {
    stop("Returns must be non-empty and finite.")
  }
  
  # Check date alignment
  is_ts_r <- xts::is.xts(r) || zoo::is.zoo(r)
  is_ts_rm <- xts::is.xts(rm) || zoo::is.zoo(rm)
  
  if (is_ts_r && is_ts_rm &&
      !identical(zoo::index(r), zoo::index(rm))) {
    stop("'r' and 'rm' must have identical time indexes.")
  }
  
  # Check compounded returns
  if (compounded &&
      (any(r_values <= -1) || any(rm_values <= -1))) {
    stop("Returns must be greater than -1 when compounded = TRUE.")
  }
  
  # Calculate components in C++
  drawdown_beta_components_cpp(
    r = r_values,
    rm = rm_values,
    compounded = compounded,
    include_initial = include_initial
  )
}
