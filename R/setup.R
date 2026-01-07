
# LOAD PACKAGES -----------------------------------------------------------

library(terra)
library(biomod2)
library(tidyverse)
library(tidyterra)
library(ROCR)
library(ggcorrplot)
library(viridis)
library(ukhsacharts)
library(MLmetrics)
library(cowplot)


# SET UP FOLDERS ----------------------------------------------------------

if(!dir.exists("output")) dir.create("output")

set.seed(0)