
#' Average Length of Drawdown
#'
#' Calculates the average duration of drawdown episodes.
#' A drawdown episode starts at the first observation with a positive
#' drawdown and ends when the drawdown returns to zero.
#' The recovery observation is included in the episode length.
#' An unfinished episode at the end of the sample is also included.
#'
#' @param r Numeric vector of simple or logarithmic returns.
#' @param compounded Logical. If TRUE, cumulative returns are compounded.
#'   If FALSE, cumulative returns are calculated as sums.
#' @param include_initial Logical. If `TRUE` (default), the initial
#'   cumulative return value of zero is included when identifying
#'   drawdown episodes. If `FALSE`, peak identification starts from
#'   the first observation.
#'
#' @return Average length of drawdown episodes, measured in observations.
#'   Returns 0 if no drawdown episodes occur.
#'
#' @examples
#' r <- c(0.10, -0.02, -0.02, 0.05, 0.03)
#' average_drawdown_length(r)
#'
#' @export

average_drawdown_length <- function(r, compounded = FALSE,
                                    include_initial = TRUE){
  
  # Calculate drawdowns
  dd <- as.numeric(drawdown(
    r,
    compounded = compounded,
    include_initial = include_initial
  ))
  
  # Check for empty input
  if (length(dd) == 0) {
    return(0)
  }
  
  # Identify observations with positive drawdown
  underwater <- dd > 0
  
  # Identify the beginning of each drawdown episode
  starts <- which(
    underwater & !c(FALSE, underwater[-length(underwater)])
  )
  
  # No drawdown episodes
  if (length(starts) == 0) {
    return(0)
  }
  
  # Identify the end of each drawdown episode
  ends <- which(
    !underwater & c(FALSE, underwater[-length(underwater)])
  )
  
  # Include an unfinished episode at the end of the sample
  if (length(ends) < length(starts)) {
    ends <- c(ends, length(dd))
  }
  
  # Calculate episode lengths
  lengths <- ends - starts + 1
  
  # Return average drawdown length
  return(mean(lengths))
}
