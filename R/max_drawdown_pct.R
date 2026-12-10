#' Calculate Maximum Percentage Drawdown
#'
#' @param r Numeric vector, xts or zoo object of simple returns.
#'
#' @return Maximum percentage drawdown.
#' @export

max_drawdown_pct <- function(r) {
  dd <- drawdown_pct(r)
  return(max(as.numeric(dd)))
}