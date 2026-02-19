# Ecological niche modelling for _Ae. aegypti_

A project to compute the ecological niche for _Ae. aegypti_ in current and future climates and apply thermal fertility and lethal limits.

## Prerequisits

### Python packages

* requests
* numpy

### R Packages

* terra
* biomod2
* tidyverse
* tidyterra
* ROCR
* ggcorrplot
* viridis
* ukhsacharts
* MLmetrics
* cowplot

### Maxent

To use the Maxent model in biomod2, download MAXENT software at https://biodiversityinformatics.amnh.org/open_source/maxent/ and follow instructions from biomod2 on how to set it up to be run within biomod2.


## Process

1. download CSV for _Ae. aegypti_ occurrence points from Kraemer et al. (2015) into the input folder
2. use **Python** script **cluster_occur.py** to retain only only one occurrence point within a 25&#8201;km radius
3. download current climate and elevation data (vapr, tavg, prec, wind, elev) from WorldClim into the input folder, same for 2020 GPWv4 population data and 2022 vegetation data from NASA.
4. use **Python** script **import_cmip6.py** to download future climate scenarios from NASA via API
5. use **R** script **process_cmip6.R** to get monthly averages and same format as current climate data
6. use **R** script **main.R** to read in all data, run SDMs and create outputs, including plots and tables for the publication.


## Authors

* Soeren Metelmann