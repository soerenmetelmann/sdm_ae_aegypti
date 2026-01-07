
# NO TEMPERATURE ----------------------------------------------------------

var_predictors_no_temp = var_predictors %>%
  select(-Tmin)

# Format Data with pseudo-absences
data_ppa = BIOMOD_FormatingData(resp.var = rep(1, dim(aedes_XY)[1]), 
                                expl.var = var_predictors_no_temp,
                                resp.xy = aedes_XY,
                                resp.name = myRespName, 
                                PA.nb.absences = dim(aedes_XY)[1],
                                PA.nb.rep = 3,
                                PA.strategy = "disk",
                                PA.dist.min = 2,
                                filter.raster = TRUE)

# Model single models
models_ind = BIOMOD_Modeling(bm.format = data_ppa,
                             modeling.id = 'AllModels',
                             models = c('RF', 'GBM', 'MAXENT'),#, 'GLM'
                             CV.strategy = 'random',
                             CV.nb.rep = 2,
                             CV.perc = 0.7,
                             OPT.strategy = 'bigboss',
                             metric.eval = c('AUCprg'),
                             var.import = 3,
                             seed.val = 0)

#Plot boxplot of variables importance
plot_imp = bm_PlotVarImpBoxplot(models_ind,
                                group.by = c('expl.var', 'algo', 'algo'))
plot_resp = bm_PlotResponseCurves(models_ind,
                                  models.chosen = c("aedes_allData_allRun_GBM",
                                                    "aedes_allData_allRun_MAXENT",
                                                    "aedes_allData_allRun_RF"))

# bm_PlotEvalBoxplot(models_ind)

models_ens = BIOMOD_EnsembleModeling(bm.mod = models_ind,
                                     models.chosen = 'all',
                                     em.by = 'all',
                                     em.algo = c('EMmean'),#, 'EMca'),
                                     metric.select = c('AUCprg'),
                                     metric.select.thresh = 0.7,
                                     metric.eval = c('AUCprg'),
                                     var.import = 3,
                                     seed.val = 0)

# optimal cutoff for threshold
thresh = get_evaluations(models_ens)[["cutoff"]]

# bm_PlotResponseCurves(bm.out = models_ens,
#                       models.chosen = get_built_models(models_ens),
#                       fixed.var = 'median')


projection_current = BIOMOD_EnsembleForecasting(bm.em = models_ens,
                                                proj.name = 'current_notemp',
                                                new.env = var_predictors_no_temp,
                                                models.chosen = 'all',
                                                metric.binary = 'all',
                                                metric.filter = 'all')
# projection_current
# plot(projection_current)

projection_2050s = BIOMOD_EnsembleForecasting(bm.em = models_ens,
                                              proj.name = 'future',
                                              new.env = var_predictors_2050,
                                              models.chosen = 'all',
                                              metric.binary = 'all',
                                              metric.filter = 'all')

plot_var_cur = plot(var_predictors_no_temp)
plot_var_fut = plot(var_predictors_2050)


# plot current ------------------------------------------------------------

proj_current = classify(get_predictions(projection_current), 
                        rcl = matrix(c(-Inf  , thresh, 0,  # < thresh → 0
                                       thresh, Inf   , 1), # > thresh → 1
                                     ncol = 3, byrow = TRUE))
# plot_sdyn = ggplot() +
#   geom_spatraster_contour_filled(data = proj_current, breaks = c(-1,0.5,2)) +
#   scale_fill_manual(values = c("grey", "forestgreen"),
#                     labels = c("Not in ecological niche",
#                                "Suitable")) +
#   theme_ukhsa() +
#   labs(title = "Temperature-independent ecological niche Ae. aegypti",
#        fill = NULL)

proj_current_masked = proj_current * t_mask_lt90

plot_current = ggplot() + 
  geom_spatraster_contour_filled(data = proj_current_masked,
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  theme_ukhsa() +
  labs(title = "Current temperature-independent niche constrained with LT90 thresholds",
       fill = NULL,
       colour = NULL,
       x = NULL,
       y = NULL) +
  scale_colour_manual(values = c("gold")) +
  geom_point(data = aedes_XY, 
             aes(x = X_WGS84, y = Y_WGS84, colour = "Presence"),
             size = 0.5, 
             shape = 1) + 
  geom_rect(aes(xmin = -12, xmax = 38, ymin = 34, ymax = 59), #50:25
            colour = "black", fill = NA) + 
  geom_rect(aes(xmin = -128, xmax = -58, ymin = 12, ymax = 47), #70:35
            colour = "black", fill = NA) + 
  geom_rect(aes(xmin = 62, xmax = 152, ymin = 0, ymax = 45), #90:45
            colour = "black", fill = NA)

plot_current_eu = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_current_masked, ext(-12, 38, 34, 59)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  scale_colour_manual(values = c("gold")) +
  geom_point(data = aedes_XY %>%
               filter(X_WGS84 <= 38,
                      X_WGS84 >= -12,
                      Y_WGS84 >= 34), 
             aes(x = X_WGS84, y = Y_WGS84, colour = "Presence"),
             size = 1.5, 
             shape = 1) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))


plot_current_NA = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_current_masked, ext(-128, -58, 12, 47)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  scale_colour_manual(values = c("gold")) +
  geom_point(data = aedes_XY %>%
               filter(X_WGS84 <= -58,
                      X_WGS84 >= -128,
                      Y_WGS84 >= 12,
                      Y_WGS84 <= 47), 
             aes(x = X_WGS84, y = Y_WGS84, colour = "Presence"),
             size = 1.5, 
             shape = 1) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))


plot_current_asia = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_current_masked, ext(62, 152, 0, 45)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  scale_colour_manual(values = c("gold")) +
  geom_point(data = aedes_XY %>%
               filter(X_WGS84 >= 62,
                      X_WGS84 <= 152,
                      Y_WGS84 >= 0), 
             aes(x = X_WGS84, y = Y_WGS84, colour = "Presence"),
             size = 1.5, 
             shape = 1) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))

plot_comb_current = ggdraw() +
  draw_plot(plot_current, x = 0, y = .4, width = 1, height = .6) +
  draw_plot(plot_current_NA, x = 0, y = 0, width = .333, height = .4) +
  draw_plot(plot_current_eu, x = 0.333, y = 0, width = .333, height = .4) +
  draw_plot(plot_current_asia, x = 0.666, y = 0, width = .333, height = .4) +
  draw_plot_label(label = c("A", "B", "C", "D"), size = 15,
                  x = c(0, 0, 0.333, 0.666), y = c(1, 0.4, 0.4, 0.4))


# plot 20502 --------------------------------------------------------------

proj_2050s = classify(get_predictions(projection_2050s), 
                      rcl = matrix(c(-Inf  , thresh, 0,  # < thresh → 0
                                     thresh, Inf   , 1), # > thresh → 1
                                   ncol = 3, byrow = TRUE))
# plot_2050s = ggplot() +
#   geom_spatraster_contour_filled(data = proj_2050s, breaks = c(-1,0.5,2)) +
#   scale_fill_manual(values = c("grey", "forestgreen"),
#                     labels = c("Not in ecological niche",
#                                "Suitable")) +
#   theme_ukhsa() +
#   labs(title = "Temperature-independent ecological niche Ae. aegypti 2050",
#        fill = NULL)

proj_future_masked  = proj_2050s * t_mask_fut_lt90

plot_future = ggplot() +
  geom_spatraster_contour_filled(data = proj_future_masked, breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red"),
                    labels = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive")) +
  theme_ukhsa() +
  labs(title = "2050s temperature-independent niche constrained with LT90 thresholds",
       fill = NULL) +
  geom_rect(aes(xmin = -10, xmax = 40, ymin = 35, ymax = 60), #50:25
          colour = "black", fill = NA) + 
  geom_rect(aes(xmin = -130, xmax = -60, ymin = 10, ymax = 45), #70:35
            colour = "black", fill = NA) + 
  geom_rect(aes(xmin = 65, xmax = 155, ymin = 0, ymax = 45), #90:45
            colour = "black", fill = NA)

plot_future_eu = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_future_masked, ext(-10, 40, 35, 60)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red")) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))

plot_future_NA = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_future_masked, ext(-130, -60, 10, 45)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red")) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))

plot_future_asia = ggplot() +
  geom_spatraster_contour_filled(data = crop(proj_future_masked, ext(65, 155, 0, 45)), 
                                 breaks = c(-2.5,-1.5,-0.5,0.5,1.5,2.5,3.5)) +
  scale_fill_manual(values = c("blue", "lightblue", "grey", "forestgreen","pink","red")) +
  theme_ukhsa() +
  labs(x = NULL,
       y = NULL) +
  theme(legend.position = "none",
        axis.line = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))


plot_comb_future = ggdraw() +
  draw_plot(plot_future, x = 0, y = .4, width = 1, height = .6) +
  draw_plot(plot_future_NA, x = 0, y = 0, width = .333, height = .4) +
  draw_plot(plot_future_eu, x = 0.333, y = 0, width = .333, height = .4) +
  draw_plot(plot_future_asia, x = 0.666, y = 0, width = .333, height = .4) +
  draw_plot_label(label = c("A", "B", "C", "D"), size = 15,
                  x = c(0, 0, 0.333, 0.666), y = c(1, 0.4, 0.4, 0.4))

ggsave(filename = "plot_com_current.tiff",
       plot = plot_comb_current,
       device = "tiff", 
       width = 180, 
       units = "mm",
       dpi = 300)

ggsave(filename = "plot_com_future.tiff",
       plot = plot_comb_future,
       device = "tiff", 
       width = 180, 
       units = "mm",
       dpi = 300)


# Classify occurrence points ----------------------------------------------

bio_data = get_formal_data(models_ind)
pres_df  = bio_data@coord[!is.na(bio_data@data.species), , drop = FALSE]  # presence coordinates
pseudo_absences = bio_data@coord[is.na(bio_data@data.species), , drop = FALSE]
cells = cellFromXY(proj_current_masked, pres_df[,c("x", "y")])
vals  = proj_current_masked[cells]
counts = table(vals)#, levels = c(-2,-1,0,1,2,3)))
props  = counts / sum(counts)

tab1 = data.frame(category = c("Too cold to survive", 
                               "Too cold to reproduce",
                               "Not in ecological niche",
                               "Suitable",
                               "Too hot to reproduce",
                               "Too hot to survive"), 
                  proportion = paste0(round(as.numeric(props)*100,1), "%"),
                  count = as.integer(counts))

# Calculate F1 scores -----------------------------------------------------

# Calculate F1 with ecological niche modelling prediction alone
# extract cat for all evaluation points (not only presence points)
coords = data_ppa@coord
resp = data_ppa@data.species
presences = coords[resp == 1, , drop = FALSE]
pseudo_absences = coords[is.na(resp), , drop = FALSE]
eval_coords = rbind(presences, pseudo_absences)
eval_obs = c(rep(1, nrow(presences)), rep(0, nrow(pseudo_absences)))
pred_vals = terra::extract(get_predictions(projection_current), eval_coords)[,2]
pred_bin = ifelse(pred_vals >= thresh, 1, 0)
F1 = F1_Score(y_true = eval_obs, y_pred = pred_bin, positive = "1")
F1

# Recompute F1, after classifying some areas as too hot/too cold
vals_pres = terra::extract(proj_current_masked, pres_df)[,2]
vals_pa = terra::extract(proj_current_masked, pseudo_absences)[,2]
eval_obs = c(rep(1, nrow(pres_df)), rep(0, nrow(pseudo_absences)))
eval_pred = c(vals_pres, ifelse(vals_pa == 1, 1, 0))  # map 2 -> 0 for excluded pseudo-absences
F1_new = F1_Score(y_true = eval_obs, y_pred = eval_pred, positive = "1")
F1_new


