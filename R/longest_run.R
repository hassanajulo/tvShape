longest_run <- function(flag) {
  
  r <- rle(flag)
  
  if (!any(r$values)) return(0)
  
  max(r$lengths[r$values])
  
}