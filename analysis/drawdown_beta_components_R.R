.drawdown_beta_components_R  <- function(r, rm,
                                      compounded = FALSE,
                                      include_initial = TRUE) {
  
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
  
  # Check include_initial
  if (!is.logical(include_initial) ||
      length(include_initial) != 1 ||
      is.na(include_initial)) {
    stop("'include_initial' must be TRUE or FALSE.")
  }
  
  # Calculate cumulative returns
  if (compounded) {
    w <- cumprod(1 + r_values) - 1
    wm <- cumprod(1 + rm_values) - 1
  } else {
    w <- cumsum(r_values)
    wm <- cumsum(rm_values)
  }
  
  # Include initial zero
  if (include_initial) {
    w <- c(0, w)
    wm <- c(0, wm)
  }
  
  # Calculate losses relative to the latest market peak
  T <- length(r_values)
  
  peak_index <- integer(T)
  asset_loss <- numeric(T)
  market_loss <- numeric(T)
  
  current_peak <- if (include_initial) wm[1] else -Inf
  current_peak_index <- 1
  
  for (t in seq_len(T)) {
    
    current_index <- if (include_initial) t + 1 else t
    
    if (wm[current_index] >= current_peak) {
      current_peak <- wm[current_index]
      current_peak_index <- current_index
    }
    
    peak_index[t] <- current_peak_index
    
    asset_loss[t] <- w[current_peak_index] - w[current_index]
    market_loss[t] <- wm[current_peak_index] - wm[current_index]
  }
  
  return(list(
    asset_loss = asset_loss,
    market_loss = market_loss,
    peak_index = peak_index
  ))
}

