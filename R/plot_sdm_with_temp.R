# CREATE PSEUDO ABSENCES --------------------------------------------------

#Format Data with pseudo-absences
data_ppa = BIOMOD_FormatingData(resp.var = rep(1, dim(aedes_XY)[1]), 
                                expl.var = var_predictors,
                                resp.xy = aedes_XY,
                                resp.name = myRespName,
                                PA.nb.absences = dim(aedes_XY)[1],
                                PA.nb.rep = 3,
                                PA.strategy = "disk",
                                PA.dist.min = 2,
                                filter.raster = TRUE,
                                seed.val = 0)

#plot(data_ppa)

 # ALL PREDICTORS ----------------------------------------------------------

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


#	Plot boxplot of evaluation scores
bm_PlotEvalBoxplot(models_ind)
#Plot mean evaluation scores
# bm_PlotEvalMean(models_ind)
#Plot response curves
# bm_PlotResponseCurves(models_ind,
#                       models.chosen = c("aedes_allData_allRun_RF",
#                                         "aedes_allData_allRun_MAXENT",
#                                         "aedes_allData_allRun_GBM"))

# MERGE ALL MODELS --------------------------------------------------------

models_ens = BIOMOD_EnsembleModeling(bm.mod = models_ind,
                                      models.chosen = 'all',
                                      em.by = 'all',
                                      em.algo = c('EMmean'),#, 'EMca'),
                                      metric.select = c('AUCprg'),
                                      metric.select.thresh = 0.7,
                                      metric.eval = c('AUCprg'),
                                      var.import = 3,
                                      seed.val = 0)

# plot(data_ppa,
#      calib.lines = get_calib_lines(models_ens))

## Plot boxplot of variables importance
# bm_PlotVarImpBoxplot(models_ens,
#                      group.by = c('expl.var', 'algo', 'algo'))
# bm_PlotResponseCurves(models_ens)


proj_out_ens <- BIOMOD_EnsembleForecasting(bm.em = models_ens,
                                           proj.name = 'current_allvar',
                                           new.env = var_predictors,
                                           models.chosen = 'all',
                                           metric.binary = 'all',
                                           metric.filter = 'all')

# plot(proj_out_ens,
#      str.grep = 'allData')

thresh = get_evaluations(models_ens)[["cutoff"]]

proj_formatted = classify(get_predictions(proj_out_ens), 
                          rcl = matrix(c(-Inf  , thresh, 0,  # < thresh → 0
                                         thresh, Inf   , 1), # > thresh → 1
                                       ncol = 3, byrow = TRUE))

plot_sdyn_with_temp = ggplot() +
  geom_spatraster_contour_filled(data = proj_formatted, breaks = c(-1,0.5,2)) +
  scale_fill_manual(values = c("grey", "forestgreen"),
                    labels = c("Not in ecological niche",
                               "Suitable")) +
  theme_ukhsa() +
  labs(title = "Ecological niche Ae. aegypti",
       subtitle = "With temperature as additional predictor",
       fill = NULL)


