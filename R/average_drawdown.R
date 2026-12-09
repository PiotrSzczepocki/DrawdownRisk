
average_drawdown <- function(r, compounded = FALSE) {
  
  dd <- drawdown(r, compounded = compounded)
  
  return(mean(as.numeric(dd)))
}
