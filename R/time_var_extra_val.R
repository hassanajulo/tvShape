source(here("R", "check_no_missing.R"))
source(here("R", "mean_gap_between_episodes.R"))
source(here("R", "prop_half.R"))
source(here("R", "prop_in_persistent_episodes.R"))

time_var_extra_val <- function(calib = NULL, proj = NULL, env_conds = NULL, calib_period = NULL, proj_period = NULL, proj_x = NULL, proj_y = NULL, framework = NULL, shape_threshold = 1, severe_multiplier = 2, persistent_k = 3, critical_periods = NULL, distance = NULL) {

  if (is.null(calib) || !is.data.frame(calib) || nrow(calib) == 0) {
    stop("calib must be a non-empty data frame.")
  }
  
  if (is.null(proj) || !is.data.frame(proj) || nrow(proj) == 0) {
    stop("proj must be a non-empty data frame.")
  }
  
  if (length(env_conds) == 0) {
    stop("env_conds must be provided.")
  }
  
  check_no_missing(calib, c(env_conds), "calib")
  
  check_no_missing(proj,  c(env_conds, "x", "y"), "proj")
  
  missing_calib <- setdiff(env_conds, colnames(calib))
  missing_proj  <- setdiff(env_conds, colnames(proj))
  
  if (length(missing_calib) > 0) {
    stop("env_conds not found in calib: ", paste(missing_calib, collapse = ", "))
  }
  
  if (length(missing_proj) > 0) {
    stop("env_conds not found in proj: ", paste(missing_proj, collapse = ", "))
  }
  
  if (!all(c("x", "y") %in% colnames(proj))) {
    stop("proj must contain 'x' and 'y' columns.")
  }
  
  if (!all(c("x", "y") %in% colnames(calib))) {
    stop("calib must contain 'x' and 'y' columns.")
  }
  
  if (!isTRUE(distance %in% c("euclidean", "mahalanobis"))){
    stop("distance must be 'euclidean' or 'mahalanobis'.")
  }
  
  if (!is.numeric(shape_threshold) || length(shape_threshold) != 1 || is.na(shape_threshold)) {
    stop("shape_threshold must be a single number.")
  }
  
  if (!is.numeric(severe_multiplier) || length(severe_multiplier) != 1 || is.na(severe_multiplier) || severe_multiplier <= 1) {
    stop("severe_multiplier must be a single number greater than 1.")
  }
  
  if (!isTRUE(framework %in% c("pooled-calibration", "period-matched"))){
    stop("framework must be 'pooled-calibration' or 'period-matched'.")
  }
  
  if (is.null(calib_period)){
    stop("calib_period must be provided.")
  }
  
  if (is.null(proj_period)){
    stop("proj_period must be provided.")
  }
  
  if (anyNA(calib_period)){
    stop("calib_period must not contain NA values.")
  }
  
  if (anyNA(proj_period)) {
    stop("proj_period must not contain NA values.")
  }
  
  if (is.null(proj_x)){
    stop("proj_x must be provided.")
  }
  
  if (is.null(proj_y)){
    stop("proj_y must be provided.")
  }
  
  if (anyNA(proj_x)){
    stop("proj_x must not contain NA values.")
  }
  
  if (anyNA(proj_y)) {
    stop("proj_y must not contain NA values.")
  }
  
  if (!is.numeric(persistent_k) || length(persistent_k) != 1 || is.na(persistent_k) || persistent_k < 1) {
    stop("persistent_k must be a single number >= 1.")
  }
  
  calib <- calib %>% mutate(pseudo_period = calib[[calib_period]])
  proj <- proj %>% mutate(pseudo_period = proj[[calib_period]])
  proj <- proj %>% mutate(x = proj[[proj_x]])
  proj <- proj %>% mutate(y = proj[[proj_y]])
  
  bad_periods <- character(0)
  
  if (framework == "period-matched") {
    
    calib_split <- split(calib, as.character(calib$pseudo_period))
    periods     <- unique(as.character(proj$pseudo_period))
    p_vars      <- length(env_conds)
    
    no_data <- character(0)
    errors  <- character(0)
    
    for (p in periods) {
      calib_p <- calib_split[[p]]
      
      tr <- if (is.null(calib_p)) NULL else stats::na.omit(calib_p[, env_conds, drop = FALSE])
      if (is.null(tr) || nrow(tr) == 0) {
        no_data <- c(no_data, p)
        next
      }
      
      nonfinite <- names(tr)[vapply(tr, function(v) any(!is.finite(v)), logical(1))]
      if (length(nonfinite) > 0) {
        errors <- c(errors, sprintf("  - %s: non-finite values (Inf/-Inf) in %s", p, paste(nonfinite, collapse = ", ")))
        next
      }
      
      sds     <- vapply(tr, stats::sd, numeric(1))
      zero_sd <- names(sds)[is.na(sds) | sds < 1e-8]
      if (length(zero_sd) > 0) {
        errors <- c(errors, sprintf("  - %s: zero variance in %s", p, paste(zero_sd, collapse = ", ")))
        next
      }
      
      if (distance == "mahalanobis") {
        cm <- suppressWarnings(stats::cor(tr))
        if (anyNA(cm) || any(!is.finite(cm))) {
          errors <- c(errors, sprintf("  - %s: correlation matrix could not be computed (NA/NaN)", p))
        } else if (qr(cm)$rank < p_vars) {
          errors <- c(errors, sprintf(
            "  - %s: singular covariance (%d complete rows, %d variables; collinear or too few rows)",
            p, nrow(tr), p_vars))
        }
      }
    }
    
    if (length(errors) > 0) {
      stop("Calibration data cannot be used for the following period(s):\n",
           paste(errors, collapse = "\n"), call. = FALSE)
    }
    
    bad_periods <- no_data
    
    if (length(no_data) > 0) {
      warning(sprintf(
        "%d of %d period(s) have no calibration data and will return NA (flagged as extrapolating): %s",
        length(no_data), length(periods), paste(no_data, collapse = ", ")
      ), call. = FALSE)
    }
  }
  
  if (framework == "pooled-calibration"){
    
    shape_result <- extra_eval(
      training_data = calib[ , env_conds], 
      projection_data = proj[ , env_conds],
      pr_ab = env_conds[1],
      metric = distance
    )
    
    shape_result$extrapolation_index <- shape_result$extrapolation
    shape_result <- shape_result %>% select(extrapolation_index)
    
  }else if(framework == "period-matched"){
    
    calib_by_period <- split(calib, calib$pseudo_period)
    
    proj$.orig_row <- seq_len(nrow(proj))
    proj_by_period <- split(proj, proj$pseudo_period)
    
    shape_by_period <- lapply(names(proj_by_period), function(m) {
      
      proj_p  <- proj_by_period[[p]]
      calib_p <- calib_by_period[[p]]
      
      if (is.null(calib_p)) {
        return(data.frame(.orig_row = proj_p$.orig_row, extrapolation_index = NA_real_))
      }
      
      shape_p <- extra_eval(
        training_data = calib_p[ , env_conds], 
        projection_data = proj_p[ , env_conds],
        pr_ab = env_conds[1],
        metric = distance
      )
      
      data.frame(
        .orig_row = proj_p$.orig_row,
        extrapolation_index = shape_p$extrapolation
      )
      
    })
    
    shape_result <- bind_rows(shape_by_period) %>% arrange(.orig_row)
    
  }else{
    
    stop(sprintf("framework needs to be specified: pooled-calibration or period-matched"))
    
  }
  
  df <- proj
  df$extrapolation_index <- shape_result$extrapolation_index
  df$.orig_row <- NULL
  df$extrap_flag <- df$extrapolation_index > shape_threshold
  
  if (framework == "period-matched"){
    df <- df %>% mutate(
      extrap_flag = case_when(
        is.na(extrapolation_index) ~ TRUE,
        extrap_flag == TRUE ~ TRUE,
        extrap_flag == FALSE ~ FALSE
      )
    )
  }
  
  df$critical_ped <- if (!is.null(critical_periods)) df$pseudo_period %in% critical_periods else NA
  
  df <- df %>% arrange(x, y, pseudo_period)
  
  longest_run <- function(flag) {
    r <- rle(flag)
    if (!any(r$values)) return(0)
    max(r$lengths[r$values])
  }
  
  n_episodes <- function(flag) {
    r <- rle(flag)
    sum(r$values)
  }
  
  per_cell <- df %>%
    group_by(x, y) %>%
    summarise(
      n_periods                  = sum(!is.na(extrapolation_index)),
      prop_periods_extrapolating = mean(extrap_flag),
      prop_periods_severe        = mean(extrapolation_index > severe_multiplier * shape_threshold, na.rm = TRUE),
      prop_extrap_first_half     = prop_half(extrap_flag, "first"),
      prop_extrap_second_half    = prop_half(extrap_flag, "second"),
      change_in_prop_extrap      = prop_extrap_second_half - prop_extrap_first_half,
      mean_extrap                = mean(extrapolation_index, na.rm = TRUE),
      p95_extrap                 = quantile(extrapolation_index, 0.95, na.rm = TRUE),
      extrap_degree_periods      = sum(pmax(extrapolation_index - shape_threshold, 0), na.rm = TRUE),
      mean_margin_to_threshold   = mean(extrapolation_index - shape_threshold, na.rm = TRUE),
      first_extrap_period        = if (any(extrap_flag %in% TRUE)) min(pseudo_period[extrap_flag %in% TRUE]) else NA_integer_,
      period_of_max              = if (any(!is.na(extrapolation_index))) pseudo_period[which.max(extrapolation_index)] else NA_integer_,
      longest_extrapolating_run  = longest_run(extrap_flag),
      n_episodes                 = n_episodes(extrap_flag),
      mean_episode_length        = { r <- rle(extrap_flag %in% TRUE); if (any(r$values)) mean(r$lengths[r$values]) else 0 },
      mean_gap_length = mean_gap_between_episodes(extrap_flag),
      prop_extrap_persistent = prop_in_persistent_episodes(extrap_flag, k = persistent_k),
      volatility_metric          = mean(abs(diff(extrapolation_index)), na.rm = TRUE),
      .groups = "drop"
    )
  
  if (!is.null(critical_periods)) {
    timing <- df %>%
      group_by(x, y) %>%
      summarise(
        prop_critical_extrapolating = mean(extrap_flag[critical_ped]),
        mean_extrap_critical = mean(extrapolation_index[critical_ped], na.rm = TRUE),
        .groups = "drop"
      )
    per_cell <- left_join(per_cell, timing, by = c("x", "y"))
  }
  
  list(
    per_cell_summary = per_cell,
    values = df
  )
  
}
