
max_drawdown <- function(r, compounded = FALSE) {
  
  dd <- drawdown(r, compounded = compounded)
  
  return(max(as.numeric(dd)))
}