
# prepare files -----------------------------------------------------------
# repeat this step for each of the three models and each of the climate var

# stack the yearly data files to one decade
for(year in 2050:2059){
  
  t = terra::rast(paste0("tasmin_day_NorESM2-MM_ssp245_r1i1p1f1_gn_", year, "_v2.0.nc"))
  if(year == 2050){
    tave = t
  } else {
    tave = c(tave, t)
  }
}

# calculate monthly mean (sum for pr) of the decade
months = format(time(tave), "%m")
monthly_means_decade = tapp(tave, months, mean)# use sum for pr
names(monthly_means_decade) = month.abb

# for pr, kg m⁻² s⁻¹ to mm/day
#  monthly_means_decade  = monthly_means_decade * 8640

# for temps, K to deg C
# monthly_means_decade  = monthly_means_decade - 273.15

monthly_means_decade

writeCDF(
  monthly_means_decade,
  filename = "input/proj/tasmin_NorESM2-MM_2050s_monthly_means_decade.nc",
  varname = "tasmin",          # or pr, hurs, sfcWind, tasmin
  varunit = "deg C",         # mm/day, %, m/s, deg C
  longname = "Monthly mean over decade",
  overwrite = TRUE
)


