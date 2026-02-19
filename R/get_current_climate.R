
# RH ----------------------------------------------------------------------

for(i in 1:12){
  
  # calculate RH from water pressure and temperature
  v = terra::rast(paste0("input/wc2.1_10m_vapr/wc2.1_10m_vapr_", sprintf("%02d", i),".tif"))
  t = terra::rast(paste0("input/wc2.1_10m_tavg/wc2.1_10m_tavg_", sprintf("%02d", i),".tif"))
  
  # using the Arden Buck equation, T in C, P in kPa
  cp = 0.61121 * exp((18.678 - t / 234.5) * (t / (257.14 + t)))
  cm = 0.61115 * exp((23.036 - t / 333.7) * (t / (279.82 + t)))
  
  cp[t<0] = cm[t<0]
  
  rh = v / cp
  
  rh[rh>1] = 1
  
  if(i == 1){
    rhy = rh
  } else {
    rhy = c(rhy, rh)
  }
  
  if(i == 1){
    textr = t
  } else {
    textr = c(textr, t)
  }
  
}

# PRECIPITATION -----------------------------------------------------------

for(i in 1:12){
  
  prec = terra::rast(paste0("input/wc2.1_10m_prec/wc2.1_10m_prec_", sprintf("%02d", i),".tif"))
  
  if(i == 1){
    precy = prec
  } else {
    precy = c(precy, prec)
  }
  
}

# WIND -------------------------------------------------------------------

for(i in 1:12){
  
  wind = terra::rast(paste0("input/wc2.1_10m_wind/wc2.1_10m_wind_", sprintf("%02d", i),".tif"))
  
  if(i == 1){
    windy = wind
  } else {
    windy = c(windy, wind)
  }
  
}

# ELEVATION ---------------------------------------------------------------

elev = terra::rast("input/wc2.1_10m_elev/wc2.1_10m_elev.tif")


# VEGETATION INDEX --------------------------------------------------------

ndvi1 = terra::rast("input/ndvi/ndvi3g_geo_v1_2_2022_0106.nc4")[[1:12]]
ndvi2 = terra::rast("input/ndvi/ndvi3g_geo_v1_2_2022_0712.nc4")[[1:12]]

ndvi = mean(c(ndvi1, ndvi2))

ndvi = resample(x = ndvi,
                y = elev,
                method = "bilinear")

# HUMAN POPULATION --------------------------------------------------------

hpop = terra::rast("input/gpw-v4-population-density-adjusted-to-2015-unwpp-country-totals-rev11_2020_2pt5_min_tif/gpw_v4_population_density_adjusted_to_2015_unwpp_country_totals_rev11_2020_2pt5_min.tif")

hpop = resample(x = hpop,
                y = elev,
                method = "average")

hpop = log(hpop + 1)

# ALL PREDICTORS ----------------------------------------------------------

var_predictors = c(min(rhy),
                   mean(rhy),
                   min(precy),
                   mean(precy),
                   mean(windy),
                   elev,
                   hpop,
                   min(textr),
                   max(textr),
                   ndvi)

names(var_predictors) = c("RH_min",
                          "RH_ave",
                          "Prec_min",
                          "Prec_ave",
                          "Wind",
                          "Elev",
                          "HPop",
                          "Tmin",
                          "Tmax",
                          "NDVI")

var_predictors = crop(var_predictors,
                      ext(-180, 180,-60,75))


# plot_pred = ggplot() +
#   geom_spatraster(data = var_predictors) +
#   facet_wrap(~lyr) +
#   scale_fill_grass_b(palette = "viridis")

# COLLINEARITY ------------------------------------------------------------

# model.matrix(~ 0 + ., data = fastDummies::dummy_cols(df_pred)) %>%
plot_coll = model.matrix(~ 0 + ., data = var_predictors) %>%
  cor(use = "pairwise.complete.obs") %>%
  ggcorrplot(show.diag = FALSE,
             type = "lower",
             lab = TRUE,
             lab_size = 2)

var_predictors = var_predictors %>%
  select(-c(RH_ave, Prec_ave, Tmax))

rm(windy,
   wind,
   v,
   t,
   rhy,
   rh,
   prec,
   precy,
   ndvi1,
   ndvi2,
   cm,
   cp)
