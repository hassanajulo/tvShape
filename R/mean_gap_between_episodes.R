mean_gap_between_episodes <- function(flag) {
  
  r <- rle(flag %in% TRUE)      
  n <- length(r$values)
  
  gap_runs <- which(!r$values & seq_len(n) > 1 & seq_len(n) < n)
  
  if (length(gap_runs) == 0) return(NA_real_)
  mean(r$lengths[gap_runs])
  
}