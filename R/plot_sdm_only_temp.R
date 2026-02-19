
# ONLY TEMPERATURE --------------------------------------------------------

var_predictors3 = var_predictors %>%
  select(Tmin)

# Format Data with pseudo-absences
data_ppa3 = BIOMOD_FormatingData(resp.var = rep(1, dim(aedes_XY)[1]),
                                 expl.var = var_predictors3,
                                 resp.xy = aedes_XY,
                                 resp.name = myRespName,
                                 PA.nb.absences = dim(aedes_XY)[1],
                                 PA.nb.rep = 3,
                                 PA.strategy = "disk",
                                 PA.dist.min = 2,
                                 filter.raster = TRUE,
                                 seed.val = 0)

# Model single models
models_ind3 = BIOMOD_Modeling(bm.format = data_ppa3,
                              modeling.id = 'AllModels',
                              models = c('RF', 'GBM', 'MAXENT'),#, 'GLM'
                              CV.strategy = 'random',
                              CV.nb.rep = 2,
                              CV.perc = 0.7,
                              OPT.strategy = 'bigboss',
                              metric.eval = c('AUCprg'),
                              var.import = 3,
                              seed.val = 0)

# bm_PlotEvalBoxplot(models_ind3)
# bm_PlotResponseCurves(models_ind3,
#                       models.chosen = c("aedes_allData_allRun_GBM",
#                                         "aedes_allData_allRun_MAXENT",
#                                         "aedes_allData_allRun_RF"))

models_ens3 = BIOMOD_EnsembleModeling(bm.mod = models_ind3,
                                      models.chosen = get_built_models(models_ind3)[get_built_models(models_ind3) %>% str_detect(pattern="RF", negate=T)],
                                      em.by = 'all',
                                      em.algo = c('EMmean'),#, 'EMca'),
                                      metric.select = c('AUCprg'),
                                      metric.select.thresh = c(0.6),
                                      metric.eval = c('AUCprg'),
                                      var.import = 3,
                                      seed.val = 0)


# bm_PlotResponseCurves(models_ens3)


proj_out_ens3 = BIOMOD_EnsembleForecasting(bm.em = models_ens3,
                                           proj.name = 'current_allvar',
                                           new.env = var_predictors3,
                                           models.chosen = 'all',
                                           metric.binary = 'all',
                                           metric.filter = 'all')

# plot(proj_out_ens3,
#      str.grep = 'allData')


thresh = get_evaluations(models_ens3)[["cutoff"]]

proj_formatted3 = classify(get_predictions(proj_out_ens3), 
                          rcl = matrix(c(-Inf  , thresh, 0,  # < thresh → 0
                                         thresh, Inf   , 1), # > thresh → 1
                                       ncol = 3, byrow = TRUE))

# plot_sdyn = plot(proj_formatted)
plot_sdyn_only_temp = ggplot() +
  geom_spatraster_contour_filled(data = proj_formatted3, breaks = c(-1,0.5,2)) +
  scale_fill_manual(values = c("grey", "forestgreen"),
                    labels = c("Not in ecological niche",
                               "Suitable")) +
  theme_ukhsa() +
  labs(title = "Ecological niche Ae. aegypti",
       subtitle = "With temperature as sole predictor",
       fill = NULL)
