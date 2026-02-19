
for(model in c("NorESM2-MM", "ACCESS-CM2", "MPI-ESM1-2-LR")){
  
  # RH ----------------------------------------------------------------------
  
  rh = min(terra::rast(paste0("input/proj/hurs_", model, "_ssp245_2050s_monthly_means_decade.nc")))
  rh = resample(x = rh,
                y = elev,
                method = "average")
  rh = rh / 100
  
  # PRECIPITATION -----------------------------------------------------------
  
  pr = min(terra::rast(paste0("input/proj/pr_", model, "_ssp245_2050s_monthly_means_decade.nc")))
  pr = resample(x = pr,
                y = elev,
                method = "average")
  
  # WIND -------------------------------------------------------------------
  
  wind = mean(terra::rast(paste0("input/proj/sfcWind_", model, "_ssp245_2050s_monthly_means_decade.nc")))
  wind = resample(x = wind,
                  y = elev,
                  method = "average")
  
  # ALL PREDICTORS ----------------------------------------------------------
  
  var_predictors_2050 = c(rh,
                          pr,
                          wind,
                          elev,
                          hpop,
                          ndvi)
  
  names(var_predictors_2050) = c("RH_min",
                                 "Prec_min",
                                 "Wind",
                                 "Elev",
                                 "HPop",
                                 "NDVI")
  
  var_predictors_2050 = crop(var_predictors_2050,
                             ext(-180, 180,-60,75))
  
  assign(paste0("var_pred_", model), var_predictors_2050)
  
  
  # plot_pred = ggplot() +
  #   geom_spatraster(data = var_predictors) +
  #   facet_wrap(~lyr) +
  #   scale_fill_grass_b(palette = "viridis")
  
  # COLLINEARITY ------------------------------------------------------------
  # plot_coll_2050 = model.matrix(~ 0 + ., data = var_predictors_2050) %>%
  #   cor(use = "pairwise.complete.obs") %>%
  #   ggcorrplot(show.diag = FALSE,
  #              type = "lower",
  #              lab = TRUE,
  #              lab_size = 2)
  
}

var_predictors_2050 = mean(`var_pred_ACCESS-CM2`, 
                           `var_pred_MPI-ESM1-2-LR`,
                           `var_pred_NorESM2-MM`)

rm(wind,
   hpop,
   rh,
   pr,
   ndvi)

