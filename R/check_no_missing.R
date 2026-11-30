check_no_missing <- function(df, cols, name) {
  
  n_na <- vapply(df[, cols, drop = FALSE], function(v) sum(is.na(v)), integer(1))
  
  n_na <- n_na[n_na > 0]
  
  if (length(n_na) > 0) {
    
    stop(sprintf("%s contains missing values: %s", name, paste0(names(n_na), " (", n_na, ")", collapse = ", ")), call. = FALSE)
  
    }
  
}