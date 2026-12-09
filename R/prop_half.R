prop_half <- function(flag, half = c("first", "second")) {
  
  half <- match.arg(half)
  
  flag <- flag %in% TRUE  
  
  n    <- length(flag)
  
  pos  <- seq_len(n)
  
  in_half <- if (half == "first") pos <= floor(n / 2) else pos > ceiling(n / 2)
  
  if (!any(in_half)) return(NA_real_)
  
  mean(flag[in_half])
  
}