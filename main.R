
# SET UP ------------------------------------------------------------------

source("R/setup.R")


# OCCURRENCE DATA ---------------------------------------------------------

# Select the name of the studied species
myRespName = 'aedes'

aedes_XY = read_csv("input/mosquito_presence/aegypti_cluster.csv") %>%
  select(X_WGS84 = X,
         Y_WGS84 = Y)


# PREDICTOR DATA ----------------------------------------------------------

source("R/get_current_climate.R")
source("R/get_future_climates.R")


# MODELLING ---------------------------------------------------------------

source("R/create_mask_probit.R")

file.out = paste0(myRespName, "/", myRespName, ".AllModels.models.out")  

source("R/plot_sdm_with_temp.R")
source("R/plot_sdm_only_temp.R")

source("R/plot_sdm_without_temp.R")


# CREATE OUTPUT -----------------------------------------------------------

rmarkdown::render("R/ae_aegypti_word.Rmd",
                  output_dir = "output",
                  output_file = "SI.docx")
