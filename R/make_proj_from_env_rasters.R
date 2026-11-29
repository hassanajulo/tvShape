make_proj_from_env_rasters <- function(rasters) {
  
  long <- lapply(names(rasters), function(v) {
    
    r  <- rasters[[v]]
    
    df <- as.data.frame(r, xy = TRUE, na.rm = FALSE)
    
    names(df) <- c("x", "y", gsub("\\D", "", names(r)))
    
    tidyr::pivot_longer(df, cols = -c(x, y), names_to = "period", values_to = v)
    
  })
  
  out <- Reduce(function(a, b) dplyr::full_join(a, b, by = c("x", "y", "period")), long)
  
  out <- tidyr::drop_na(out)
  
  out$pseudo_period <- match(out$period, sort(unique(out$period)))
  
  out
  
}
