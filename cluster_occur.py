import csv
import numpy as np
import math

uniques = []

with open('input/mosquito_presence/aegypti.csv', 'rt') as infile:
    readings = csv.reader(infile, delimiter=',')
    headers = next(readings) 
    for row in readings:
        if not uniques:
            uniques.append(row)
        dist_min = 26
        for item in uniques:
            lat1 = math.radians(float(row[5]))
            lon1 = math.radians(float(row[6]))
            lat2 = math.radians(float(item[5]))
            lon2 = math.radians(float(item[6]))
            Dlat = lat1 - lat2
            Dlon = lon1 - lon2
            a = math.sin(Dlat / 2) ** 2 + math.cos(lat1) * math.cos(lat2) * math.sin(Dlon / 2) ** 2
            c = 2 * math.atan2(np.sqrt(a) , np.sqrt(1-a))
            dist = 6371 * c
            dist_min = min(dist, dist_min)
        if dist_min > 25:
            uniques.append(row)



with open('input/mosquito_presence/aegypti_cluster.csv', 'w') as outfile:
    outs = csv.writer(outfile, delimiter=',')  
    for item in uniques:
        outs.writerows([[item[0]] + [item[6]] + [item[5]]])

