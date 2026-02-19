

# PROBIT ------------------------------------------------------------------

df_temp_max = rast("input/wc2.1_10m_bio/wc2.1_10m_bio_5.tif")
df_temp_min = rast("input/wc2.1_10m_bio/wc2.1_10m_bio_6.tif")

# Survival
probit = readxl::read_excel("input/probit_analysis_202506.xlsx") %>%
  filter(Probit == "LT90"#, Genotype == "Female"
         )

t_min_sur = probit %>% 
  filter(Extremities == "Low temperature",
         Outcome == "Mortality") %>%
  pull(Temperature) %>%
  max()

t_max_sur = probit %>% 
  filter(Extremities == "High temperature",
         Outcome == "Mortality") %>%
  pull(Temperature)  %>%
  min()

t_min_ste = probit %>% 
  filter(Extremities == "Low temperature",
         Outcome == "Sterility") %>%
  pull(Temperature) %>%
  max()

t_max_ste = probit %>% 
  filter(Extremities == "High temperature",
         Outcome == "Sterility") %>%
  pull(Temperature) %>%
  min()

t_mask = mean(textr) / mean(textr)

t_mask[df_temp_min < t_min_ste] = -1
t_mask[df_temp_min < t_min_sur] = -2
t_mask[df_temp_max > t_max_ste] = 2
t_mask[df_temp_max > t_max_sur] = 3


t_mask_lt90 = crop(t_mask,
                  ext(-180, 180,-60,75))

plot_prob_mask_lt90 = ggplot() +
  geom_spatraster_contour_filled(data = t_mask_lt90, breaks = c(-2.5,-1.5,-0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  theme_ukhsa() +
  labs(title = "LT90 temperature niche Ae. aegypti",
       fill = NULL)

# future ones:

for(model in c("NorESM2-MM", "ACCESS-CM2", "MPI-ESM1-2-LR")){
  
  df_temp_max_fut = max(rast(paste0("input/proj/tasmax_", model, "_ssp245_2050s_monthly_means_decade.nc"))) %>%
    resample(y = elev,
             method = "average")
  df_temp_min_fut = min(rast(paste0("input/proj/tasmin_", model, "_ssp245_2050s_monthly_means_decade.nc"))) %>%
    resample(y = elev,
             method = "average")
  
  assign(paste0("df_temp_max_", model), df_temp_max_fut)
  assign(paste0("df_temp_min_", model), df_temp_min_fut)
  
  t_mask_fut = mean(df_temp_max_fut) / mean(df_temp_max_fut)
  
  t_mask_fut[df_temp_min_fut < t_min_ste] = -1
  t_mask_fut[df_temp_min_fut < t_min_sur] = -2
  t_mask_fut[df_temp_max_fut > t_max_ste] = 2
  t_mask_fut[df_temp_max_fut > t_max_sur] = 3
  
  
  t_mask_fut_lt90 = crop(t_mask_fut,
                         ext(-180, 180 ,-60,75))
  
  plot_prob_mask_lt90_fut = ggplot() +
    geom_spatraster_contour_filled(data = t_mask_fut_lt90, 
                                   breaks = c(-2.5,-1.5,-0.5,1.5,2.5,3.5)) +
    scale_fill_manual(values = c("blue", "lightblue", "forestgreen","pink","red"),
                      labels = c("Too cold to survive", 
                                 "Too cold to reproduce",
                                 "Suitable",
                                 "Too hot to reproduce",
                                 "Too hot to survive")) +
    theme_ukhsa() +
    labs(title = "LT90 temperature niche Ae. aegypti 2050s",
         fill = NULL)
  
  assign(paste0("t_mask_lt90_", model), t_mask_fut_lt90)
  assign(paste0("plot_prob_mask_lt90_", model), plot_prob_mask_lt90_fut)
  
}


df_temp_max_fut = mean(`df_temp_max_NorESM2-MM`, `df_temp_max_ACCESS-CM2`, `df_temp_max_MPI-ESM1-2-LR`)
df_temp_min_fut = mean(`df_temp_min_NorESM2-MM`, `df_temp_min_ACCESS-CM2`, `df_temp_min_MPI-ESM1-2-LR`)

t_mask_fut = mean(df_temp_max_fut) / mean(df_temp_max_fut)

t_mask_fut[df_temp_min_fut < t_min_ste] = -1
t_mask_fut[df_temp_min_fut < t_min_sur] = -2
t_mask_fut[df_temp_max_fut > t_max_ste] = 2
t_mask_fut[df_temp_max_fut > t_max_sur] = 3


t_mask_fut_lt90 = crop(t_mask_fut,
                       ext(-180, 180 ,-60,75))

plot_prob_mask_lt90_fut = ggplot() +
  geom_spatraster_contour_filled(data = t_mask_fut_lt90, 
                                 breaks = c(-2.5,-1.5,-0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  theme_ukhsa() +
  labs(title = "LT90 temperature niche Ae. aegypti 2050s",
       fill = NULL)

rm(df_temp_max,
   df_temp_min,
   probit,
   t_mask,
   textr)
