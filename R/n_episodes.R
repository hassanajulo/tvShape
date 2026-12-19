n_episodes <- function(flag) {
  
  r <- rle(flag)
  
  sum(r$values)
  
}