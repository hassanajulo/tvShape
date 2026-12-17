rm(list = ls())

library(here)
library(spmoran)
library(spdep)
library(ggplot2)
library(MASS)
library(mgcv)
library(fuzzySim)
library(terra)
library(dplyr)
library(tidyr)
library(flexsdm)
library(remotes)

source(here("R", "make_proj_from_env_rasters.R"))
source(here("R", "time_var_extra_val.R"))

var_1 <- terra::rast(here("data", "terraclimate_ppt_monthly_2019_2022.tif"))
var_2 <- terra::rast(here("data", "terraclimate_tmax_monthly_2019_2022.tif"))
var_3 <- terra::rast(here("data", "terraclimate_vpd_monthly_2019_2022.tif"))

proj <- make_proj_from_env_rasters(list(var_1 = var_1, var_2 = var_2, var_3 = var_3))

proj$pseudo_period <- as.integer(substr(proj$period, 5, 6))

set.seed(123)
calib <- proj %>% dplyr::slice_sample(n = 1000)

nigeria <- vect(here("data", "nigeria_boundary.gpkg"))

calib_v <- vect(
  calib,
  geom = c("x", "y"),
  crs = "EPSG:4326"
)

plot(
  nigeria,
  main = ""
)

plot(
  calib_v,
  "period",
  type = "classes",
  add = TRUE,
  pch = 16
)

x <- colnames(proj)[1]
y <- colnames(proj)[2]
env_c <- colnames(proj)[4:6]
calib_p <- colnames(calib)[7]
proj_p <- colnames(proj)[7]
f_w_1 <- "pooled-calibration"
f_w_2 <- "period-matched"
s_t = 1
c_p = c(1,4,6,8)
d = "mahalanobis"

start_time <- Sys.time()
result_pooled <- time_var_extra_val(calib = calib, proj = proj, env_conds = env_c, calib_period = calib_p, proj_period = proj_p, proj_x = x, proj_y = y, framework = f_w_1, shape_threshold = s_t, critical_periods = c_p, distance = d)
end_time <- Sys.time()
elapsed_time <- end_time - start_time
print(elapsed_time)

start_time <- Sys.time()
result_period <- time_var_extra_val(calib = calib, proj = proj, env_conds = env_c, calib_period = calib_p, proj_period = proj_p, proj_x = x, proj_y = y, framework = f_w_2, shape_threshold = s_t, critical_periods = c_p, distance = d)
end_time <- Sys.time()
elapsed_time <- end_time - start_time
print(elapsed_time)

sha <- result_pooled$per_cell_summary
sha_p <- result_period$per_cell_summary

df <- result_pooled$values
df_p <- result_period$values

metrics_to_plot <- names(result_pooled$per_cell_summary)[4:length(names(result_pooled$per_cell_summary))]

plots <- lapply(metrics_to_plot, function(m){
  sha %>%
    ggplot(aes(x = x, y = y, fill = .data[[m]])) +
    geom_raster() +
    scale_fill_viridis_c() +
    coord_equal() +
    labs(title = m) + 
    theme_classic()
})

plots

p_plots <- lapply(metrics_to_plot, function(m) {
  sha_p %>%
    ggplot(aes(x = x, y = y, fill = .data[[m]])) +
    geom_raster() +
    scale_fill_viridis_c() +
    coord_equal() +
    labs(title = m) +
    theme_classic()
})

p_plots
