prop_in_persistent_episodes <- function(flag, k = 3) {
  
  flag <- flag %in% TRUE
  
  if (!any(flag)) return(NA_real_)
  
  r <- rle(flag)
  
  sum(r$lengths[r$values & r$lengths >= k]) / sum(flag)
  
}