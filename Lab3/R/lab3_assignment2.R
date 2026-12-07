# Lab 3, Assignment 2: Kernel methods
# Only geosphere (distHaversine) may be used to solve this assignment.

set.seed(1234567890)
library(geosphere)

a2_stations <- read.csv("data/stations.csv", fileEncoding = "latin1")
a2_temps <- read.csv("data/temps50k.csv")
a2_st <- merge(a2_stations, a2_temps, by = "station_number")
