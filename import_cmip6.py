
import os
import requests

models = ["NorESM2-MM", "ACCESS-CM2", "MPI-ESM1-2-LR"]
variables = ["tasmax", "tasmin", "pr", "hurs", "sfcWind"]
years = list(range(2050, 2060))

for model in models:
  for var in variables:
    for year in years:
      filename = f"{var}_day_{model}_ssp245_r1i1p1f1_gn_{year}_v2.0.nc"
      url = (
        f"https://ds.nccs.nasa.gov/thredds/ncss/grid/AMES/NEX/GDDP-CMIP6/"
        f"{model}/ssp245/r1i1p1f1/{var}/{filename}"
        f"?var={var}&time_start={year}-01-01T00:00:00Z"
        f"&time_end={year}-12-31T00:00:00Z&addLatLon=true&accept=netcdf4"
      )
      if os.path.isfile(filename) == False:
        print(f"Downloading {filename} ...")
        response = requests.get(url)
        with open(filename, "wb") as f:
          f.write(response.content)
      elif os.path.getsize(filename) < 10000:
        print(f"Downloading again {filename} ...")
        response = requests.get(url)
        with open(filename, "wb") as f:
          f.write(response.content)
