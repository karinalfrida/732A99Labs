# Lab 3, Assignment 2: Kernel methods
# Only geosphere (distHaversine) may be used to solve this assignment.
#
# Method: kernel regression (Lecture 3a, slide 9). The forecast at a point x*
# is a weighted average of all usable measurements,
#
#   y_hat(x*) = sum_i k(x*, x_i) * y_i / sum_i k(x*, x_i),
#
# where y_i is air_temperature. Here k combines three Gaussian kernels, one
# for each kind of distance: place, day and hour.

set.seed(1234567890)
library(geosphere)

a2_stations <- read.csv("data/stations.csv", fileEncoding = "latin1")
a2_temps <- read.csv("data/temps50k.csv")
a2_st <- merge(a2_stations, a2_temps, by = "station_number")

# Point to predict --------------------------------------------------------------

a2_lat <- 57.2657
a2_lon <- 16.4474
a2_date <- "2015-05-10"
a2_target_hours <- seq(4, 24, by = 2)
a2_times <- sprintf("%02d:00:00", a2_target_hours)  # "04:00:00" ... "24:00:00"

# Kernel widths -----------------------------------------------------------------
# Chosen by hand, no cross-validation. Pick each width so that close points get
# a kernel value near 1 and distant points a value near 0, and show it with the
# plots below. Note the unit of each width.

a2_h_distance <- 100000  # 100 km, expressed in metres
a2_h_date <- 7           # 7 days
a2_h_time <- 3           # 3 hours

# Gaussian kernel ---------------------------------------------------------------
# d: vector of distances, h: width. Should return values in (0, 1], with 1 at
# distance 0 (Lecture 3a, slide 5).

a2_gaussian <- function(d, h) {
  exp(-(d / h)^2)
}

# -------------------------------------------------------------------------------

a2_station_coords <- as.matrix(
  a2_st[, c("longitude", "latitude")]
)

a2_target_coords <- c(a2_lon, a2_lat)



# Distances that do not depend on the forecast hour -----------------------------

# Physical distance.

## distHaversine() takes points as c(longitude, latitude) and returns meters.
a2_dist_place <- distHaversine(
  a2_station_coords,
  a2_target_coords
)

a2_k_place <- a2_gaussian(
  a2_dist_place,
  a2_h_distance
)

# Distance in days.

a2_st$date <- as.Date(a2_st$date)
a2_date <- as.Date(a2_date)

a2_dist_day <- abs(
  as.numeric(a2_st$date - a2_date)
)

a2_k_day <- a2_gaussian(
  a2_dist_day,
  a2_h_date
)

# The distance in hours.

# Helper
a2_time_to_hours <- function(time) {
  as.numeric(
    as.difftime(time, format = "%H:%M:%S"),
    units = "hours"
  )
}

# Helper
a2_circular_distance <- function(x, y, period = 24) {
  d <- abs(x %% period - y %% period)
  pmin(d, period - d)
}

a2_hour <- a2_time_to_hours(a2_st$time)

a2_datetime <- as.POSIXct(a2_st$date, tz = "UTC") +
  a2_hour * 3600


#

target_hour <- 8

a2_dist_hour <- a2_circular_distance(
  a2_hour,
  target_hour
)

a2_k_hour <- a2_gaussian(
  a2_dist_hour,
  a2_h_time
)


# Plots for choosing the widths
if (interactive()) {

  par(mfrow = c(1, 3))

  curve(
    a2_gaussian(x * 1000, a2_h_distance),
    from = 0, to = 400,
    xlab = "Distance (km)",
    ylab = "Kernel value",
    main = "Spatial kernel"
  )

  curve(
    a2_gaussian(x, a2_h_date),
    from = 0, to = 28,
    xlab = "Distance (days)",
    ylab = "Kernel value",
    main = "Date kernel"
  )

  curve(
    a2_gaussian(x, a2_h_time),
    from = 0, to = 12,
    xlab = "Distance (hours)",
    ylab = "Kernel value",
    main = "Hour kernel"
  )

  par(mfrow = c(1, 1))
}

# Forecast ----------------------------------------------------------------------

a2_temp_sum <- vector(length = length(a2_target_hours))
a2_temp_prod <- vector(length = length(a2_target_hours))

for (i in seq_along(a2_target_hours)) {

  # Current prediction hour
  target_hour <- a2_target_hours[i]

  # Current prediction timestamp
  target_datetime <- as.POSIXct(a2_date, tz = "UTC") +
    target_hour * 3600

  # 1. Identify usable observations
  keep <- a2_datetime < target_datetime

  # 2. Calculate hour distances
  a2_dist_hour <- a2_circular_distance(
    a2_hour,
    target_hour
  )

  # 3. Calculate hour kernel
  a2_k_hour <- a2_gaussian(
    a2_dist_hour,
    a2_h_time
  )

  # 4. Combine the three kernels
  a2_k_sum <- a2_k_place + a2_k_day + a2_k_hour

  a2_k_prod <- a2_k_place * a2_k_day * a2_k_hour

  # 5. Calculate predictions using usable observations
  a2_temp_sum[i] <- weighted.mean(
    a2_st$air_temperature[keep],
    a2_k_sum[keep]
  )

  a2_temp_prod[i] <- weighted.mean(
    a2_st$air_temperature[keep],
    a2_k_prod[keep]
  )
}

if (interactive()) {

  plot(
    a2_target_hours,
    a2_temp_sum,
    type = "o",
    col = "blue",
    ylim = range(c(a2_temp_sum, a2_temp_prod)),
    xlab = "Hour",
    ylab = "Temperature (°C)",
    main = "Temperature forecasts"
  )

  lines(
    a2_target_hours,
    a2_temp_prod,
    type = "o",
    col = "red"
  )

  legend(
    "topright",
    legend = c("Additive", "Multiplicative"),
    col = c("blue", "red"),
    lty = 1,
    pch = 1
  )
}
