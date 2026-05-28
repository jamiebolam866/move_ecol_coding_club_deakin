# Deakin Coding Club - GPS Analysis Movement Toolkit
# Written by Jamie Bolam
# 7th May 2026

# Setup

# install packages
install.packages("pak")
pak::pkg_install("usethis")
pak::pkg_install("tidyverse")
pak::pkg_install("devtools")
pak::pkg_install("dygraphs")
pak::pkg_install("ggmap")
pak::pkg_install("gganimate")
pak::pkg_install("geosphere")
pak::pkg_install("move2")
pak::pkg_install("sf")
pak::pkg_install("units")
pak::pkg_install("recurse")
pak::pkg_install("ctmm")
pak::pkg_install("amt")
pak::pkg_install("terra")
pak::pkg_install("fields")
pak::pkg_install("scales")

# load packages
library(usethis)
library(tidyverse)
library(devtools)
library(dygraphs)
library(ggmap)
library(gganimate)
library(geosphere)
library(move2)
library(sf)
library(units)
library(recurse)
library(ctmm)
library(amt)
library(terra)
library(fields)
library(scales)

#set R so it doesn't save any data in the environment/variables section
usethis::use_blank_slate()

# Setting up convenient R folders for organisation and data management
# using the r4np (R for non-programmers) data structure
pak::pkg_install("ddauber/r4np")
library(r4np)

# use this code to make a nice project folder structure for your R work
# r4np::create_project_folder()

# check working directory
getwd()
# all good
# if not, set to:
setwd(
  "/Users/jamiebolam/Documents/Conservation & Career/Career/DPhil/Deakin x Druid GPS trackers/PhD/Coding Club/Jamie - Movement Ecology Toolbox/move_ecol_coding_club_deakin"
)
getwd()

# for ggmaps: get a stadiamap API key
ggmap::register_stadiamaps(
  key = "bcb5f051-d140-4375-a8da-5e5e564d622a",
  write = TRUE
)

# Data background:
# we have data from 3 Pacific Black Ducks from Yuhui's PhD project

# import data
duck1 <- read_csv(
  "00_raw_data/Ecotopia-Data-[20200101-20260504]/c4c9ad1ddc4e[5210]-LocationData-GNSS-[20200101-20260504].csv"
)

duck2 <- read_csv(
  "00_raw_data/Ecotopia-Data-[20200101-20260504]/ea14dcaf2d4b[5246]-LocationData-GNSS-[20200101-20260504].csv"
)

duck3 <- read_csv(
  "00_raw_data/Ecotopia-Data-[20200101-20260504]/f914c5bac5d0[5239]-LocationData-GNSS-[20200101-20260504].csv"
)

# check data
glimpse(duck1)

# Rows: 34,429
# Columns: 20
# $ UUID                   <chr> "c4c9ad1ddc4e", …
# $ `Transmitting time`    <dttm> 2020-01-19 08:1…
# $ `Collecting time`      <dttm> 2020-01-19 08:1…
# $ Longitude              <dbl> 200.0000, 200.00…
# $ Latitude               <dbl> 200.00000, 200.0…
# $ Altitude               <dbl> 0.0, 0.0, 0.0, 6…
# $ `Altitude (Ellipsoid)` <dbl> 0, 0, 0, 0, 0, 0…
# $ Speed                  <dbl> 0.0, 0.0, 0.0, 0…
# $ `North Speed`          <dbl> 0, 0, 0, 0, 0, 0…
# $ `East Speed`           <dbl> 0, 0, 0, 0, 0, 0…
# $ `Down Speed`           <dbl> 0, 0, 0, 0, 0, 0…
# $ Course                 <dbl> 0, 0, 0, 0, 0, 0…
# $ `Satellite used`       <dbl> 0, 0, 0, 7, 6, 6…
# $ `Positioning mode`     <dbl> 0, 0, 0, 2, 2, 2…
# $ HorAccuracy            <dbl> 0, 0, 0, 0, 0, 0…
# $ VerAccuracy            <dbl> 0, 0, 0, 0, 0, 0…
# $ `GPS time consumption` <dbl> 20, 21, 20, 73, …
# $ `Data Source`          <chr> "[1]", "[1]", "[…
# $ HDOP                   <dbl> 0.00, 0.00, 0.00…
# $ VDOP                   <dbl> 0.00, 0.00, 0.00…

# rows where the locations didn't send are listed as 200 for both longitude and latitude, so we will need to filter these out before we can do any analysis

# where location recording fails, latitude and longitude recorded as 200
# we will flag these as "Failed" and the rest as "Successful" in a new column called "fix_success"
# we will also flag fixes where Altitude < 0 as "Failed" as well, as these are likely to be errors

duck1 <- duck1 %>%
  mutate(
    fix_success = ifelse(
      Latitude == 200 & Longitude == 200 | Altitude < 0,
      "Failed",
      "Successful"
    )
  ) %>%
  filter(fix_success == "Successful") %>%
  rename(
    id = UUID,
    transmitting_time = `Transmitting time`,
    time = `Collecting time`,
    longitude = Longitude,
    latitude = Latitude,
    altitude = Altitude,
    altitude_ellipsoid = `Altitude (Ellipsoid)`,
    speed = Speed,
    north_speed = `North Speed`,
    east_speed = `East Speed`,
    down_speed = `Down Speed`,
    course = Course,
    satellite_used = `Satellite used`,
    positioning_mode = `Positioning mode`,
    hor_accuracy = HorAccuracy,
    ver_accuracy = VerAccuracy,
    gps_time_consumption = `GPS time consumption`,
    data_source = `Data Source`,
    hdop = HDOP,
    vdop = VDOP
  ) %>%
  # make a new column called t which is time in UNIX timestamp format
  mutate(t = as.numeric(time)) %>%
  arrange(time) %>%
  select(
    id,
    time,
    t,
    longitude,
    latitude,
    altitude,
    altitude_ellipsoid,
    speed,
    north_speed,
    east_speed,
    course,
    satellite_used,
    positioning_mode,
    hor_accuracy,
    ver_accuracy,
    gps_time_consumption,
    data_source,
    hdop,
    vdop
  )

# cut dataset so it is just the first year of the duck movement
duck1_y1 <- duck1 %>%
  filter(time < as.POSIXct("2021-01-21"))

# filter for duck1 to second year of movement data
duck1_y2 <- duck1 %>%
  filter(time >= as.POSIXct("2021-01-21") & time < as.POSIXct("2022-01-21"))

# basic map using the plot function
# we are colouring the number of rows instead of time
plot(
  duck1_y2$longitude,
  duck1_y2$latitude,
  col = viridis_pal()(nrow(duck1_y2)),
  pch = 20,
  xlab = "x",
  ylab = "y"
)

# with colour by time
cols <- viridis_pal()(100)

time_scaled <- rescale(as.numeric(duck1_y2$time), to = c(1, 100))

plot(
  duck1_y2$longitude,
  duck1_y2$latitude,
  col = cols[round(time_scaled)],
  pch = 20,
  xlab = "Longitude",
  ylab = "Latitude"
)

# Step 1: make a cool map showing locations of the duck over time

# first, make a bounding box
bbox_duck1_y2 <- ggmap::make_bbox(
  lon = duck1_y2$longitude,
  lat = duck1_y2$latitude,
  f = 0.1
)

# load data from stadiamap
mybasemap_duck1_y2 <- get_stadiamap(bbox_duck1_y2, zoom = 12)

# create a colour scale legend with start and end dates or remove the legend
start_date_duck1_y2 <- format(min(duck1_y2$time), "%Y-%m-%d")
end_date_duck1_y2 <- format(max(duck1_y2$time), "%Y-%m-%d")

# extract first and last points from dataset
start_point_duck1_y2 <- duck1_y2[1, ]
end_point_duck1_2 <- duck1_y2[nrow(duck1_y2), ]

(mymap_paths_duck1_y2 <- ggmap(mybasemap_duck1_y2) +
  geom_point(
    data = duck1_y2,
    aes(x = longitude, y = latitude, colour = t)
  ) +
  geom_path(
    data = duck1_y2,
    aes(x = longitude, y = latitude, colour = t)
  ) +
  # add a title
  ggtitle("Duck 1 year 2 movement path") +

  # customise axis labels and colour scale
  labs(x = "Longitude", y = "Latitude") +
  scale_color_distiller(
    name = "time",
    palette = "YlOrBr",
    direction = 1,
    breaks = c(min(duck1_y2$t), max(duck1_y2$t)),
    labels = c(start_date_duck1_y2, end_date_duck1_y2)
  ) +
  theme(legend.position = "bottom"))

# check out the plot
mymap_paths_duck1_y2

# save it
ggsave(
  filename = "03_plots/duck1_y2_movement_path.png",
  plot = mymap_paths_duck1_y2,
  width = 8,
  height = 6,
  dpi = 300
)

# now to make it into a gif!
path_animate_plot_duck1_y2 <- mymap_paths_duck1_y2 +
  transition_reveal(along = time) +
  labs(
    title = "Duck 1 year 2 movement path",
    subtitle = 'Date: {format(frame_along, "%Y-%m-%d")}'
  )

# animate and save
anim_save(
  filename = "03_plots/duck1_y2_movement_path.gif",
  animation = animate(path_animate_plot_duck1_y2, nframes = 100, fps = 10)
)


# altitude over time - in a dygraph format
(duck1_y2_altitude_dygraph <- duck1_y2 %>%
  select(time, altitude) %>%
  xts::xts(order.by = .$time) %>%
  dygraphs::dygraph() %>%
  dygraphs::dyAxis("y", label = "Altitude (m)") %>%
  dygraphs::dyOptions(colors = "grey") %>%
  dygraphs::dyRangeSelector())

# altitude over time - ggplot
(duck1_y2_altitude_plot <- ggplot(duck1_y2, aes(x = time, y = altitude)) +
  geom_line() +
  labs(title = "Duck 1 Year 2 Altitude Over Time") +
  xlab("Time") +
  ylab("Altitude (m)") +
  theme_minimal())

# we can see some points where the altitude is super high - over 5000m or even 10,000m.
# this is probably an error, so we will filter out any points over 5000m
duck1_y2 <- duck1_y2 %>%
  filter(altitude < 1000)

# then you can re-run the plots above and save them if you want

# save plot
ggsave(
  filename = "03_plots/duck1_altitude.png",
  plot = duck1_altitude_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# mean distance between points - distHaversine from geosphere package
duck1_y2 <- duck1_y2 %>%
  mutate(
    distance = distHaversine(
      cbind(longitude, latitude), # find the Haversine distance between a given lat lon point
      lag(cbind(longitude, latitude)) # and the previous lat lon point (lag function shifts data back 1)
    )
  )

# check it worked
glimpse(duck1_y2)

summary(duck1_y2$distance)
#  Min.  1st Qu.   Median     Mean  3rd Qu.     Max.     NA's
#   0.00    10.34    23.11   181.32    63.81 10626.82        1

hist(
  duck1_y2$distance,
  breaks = 20,
  main = "Histogram of distances between points",
  xlab = "Distance (m)"
)

# calculate cumulative distance between each point and previous point
# it needs to account for the NA in the first row
duck1_y2 <- duck1_y2 %>%
  mutate(cumulative_distance = cumsum(replace_na(distance, 0)))
# find total cumulative distance by calling the final row
duck1_y2$cumulative_distance[nrow(duck1_y2)]
# 998852.6 m
998852.6 / 1000
# 998.8526 km

# figuring out the length of the straight-line distance between points
# (has it's issues if you have big time gaps between fixes)
# Create an sf POINT object from the GPS points (assuming WGS84)
duck1_y2_points <- st_as_sf(
  duck1_y2,
  coords = c("longitude", "latitude"),
  crs = 4326 # WGS84
)

# Example: Transform to CRS 7855 (Australia)
duck1_y2_GPS_points_7855 <- st_transform(duck1_y2_points, crs = 7855)

# Combine the points into a LINESTRING
duck1_y2_line_7855 <- duck1_y2_GPS_points_7855 %>%
  summarise(geometry = st_combine(geometry)) %>% # Combine all points into one multilinestring
  st_cast("LINESTRING") # Cast to LINESTRING

plot(duck1_y2_line_7855)

# Save to shapefile
st_write(
  duck1_y2_line_7855,
  "01_tidy_data/duck1_y2_movement_path.shp",
  delete_layer = TRUE
)

# save as RData with duck1_y2_GPS_points_7855

save(
  duck1_y2_GPS_points_7855,
  duck1_y2_line_7855,
  file = '01_tidy_data/duck1_y2_GPS_points_line_sf_7855.RData'
)
# reload sf version of duck1_y2 GPS points in 7855 projection with a line shapefile too
load('01_tidy_data/duck1_y2_GPS_points_line_sf_7855.RData')

# Calculate total movement path length (planar, no terrain)
# This is an ESTIMATE based on the length of the lines between the GPS data.
# In reality, the distance will be even larger, although we cannot say by how much.
st_length(duck1_y2_line_7855)
# 986873.7 [m]
# in km
st_length(duck1_y2_line_7855) / 1000
# 986.8737 km
# pretty similar to the method above with cumulative distance between points

# calculate time lag in mins and hours between each gps point
duck1_y2 <- duck1_y2 %>%
  mutate(
    time_diff_h = as.numeric(difftime(time, lag(time), units = "hours")),
    time_diff_m = as.numeric(difftime(time, lag(time), units = "mins"))
  )
# check it worked
glimpse(duck1_y2)
# success

# Net-Squared Displacement (NSD) - distance from first point in a dataset
# using the move2 package
# convert data to move2 object
duck1_y2_mv <- mt_as_move2(
  duck1_y2,
  coords = c("longitude", "latitude"),
  time_column = "time",
  track_id_column = "id"
)

# inspect move2 object
duck1_y2_mv

# A <move2> with `track_id_column` "UUID" and `time_column` "time"
# Containing 1 track lasting 365 days in a
# Simple feature collection with 5668 features and 18 fields
# Geometry type: POINT
# Dimension:     XY
# Bounding box:  xmin: 144.4083 ymin: -38.26497 xmax: 144.5623 ymax: -38.1992
# CRS:           NA
# # A tibble: 5,668 × 19
#    UUID   time                     t altitude altitude_ellipsoid speed
#  * <chr>  <dttm>               <dbl>    <dbl>              <dbl> <dbl>
#  1 c4c9a… 2021-01-20 14:58:49 1.61e9      2.1               -1.6   0.3
#  2 c4c9a… 2021-01-20 15:58:16 1.61e9     11.3                7.6   0
#  3 c4c9a… 2021-01-20 17:58:49 1.61e9      0.6               -3.1   0.9
#  4 c4c9a… 2021-01-20 18:59:09 1.61e9    103.                99.2   0
#  5 c4c9a… 2021-01-20 19:58:10 1.61e9     17.1               13.4   0.3
#  6 c4c9a… 2021-01-20 20:58:38 1.61e9     48.6               44.9   0.1
#  7 c4c9a… 2021-01-20 21:58:30 1.61e9     54.7               51     0.1
#  8 c4c9a… 2021-01-20 22:58:31 1.61e9     85                 81.3   0.6
#  9 c4c9a… 2021-01-20 23:59:16 1.61e9     76.9               73.2   0.1
# 10 c4c9a… 2021-01-21 00:58:43 1.61e9     56.1               52.4   0
# # ℹ 5,658 more rows
# # ℹ 13 more variables: north_speed <dbl>, east_speed <dbl>,
# #   course <dbl>, satellite_used <dbl>, positioning_mode <dbl>,
# #   hor_accuracy <dbl>, ver_accuracy <dbl>,
# #   gps_time_consumption <dbl>, data_source <chr>, hdop <dbl>,
# #   vdop <dbl>, distance <dbl>, geometry <POINT>
# # ℹ Use `print(n = ...)` to see more rows
# Track features:
#           UUID
# 1 c4c9ad1ddc4e

# check our CRS
sf::st_crs(duck1_y2_mv)
# currently NA
# provide an appropriate CRS for our data - EPSG:4326
sf::st_crs(duck1_y2_mv) <- 4326

# check the data is ordered by time
assertthat::assert_that(mt_is_time_ordered(duck1_y2_mv))
# check there are no duplicate rows
duck1_y2_mv <- mt_filter_unique(duck1_y2_mv)

# create a displacement column
duck1_y2_mv <- duck1_y2_mv %>%
  mutate(
    displacement = c(sf::st_distance(
      !!!syms(attr(., "sf_column")),
      (!!!syms(attr(., "sf_column")))[row_number() == 1]
    ))
  )

# now make net squared displacement (square displacement)
duck1_y2_mv <- duck1_y2_mv %>%
  mutate(nsd = displacement^2)

# summary stats (in km - divided by 1000)
# displacement - km
summary(duck1_y2_mv$displacement) / 1000
#  Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
# 0.000   1.468   3.577   3.212   3.708   7.507

# nsd - km2
summary(duck1_y2_mv$nsd) / 1000000
#  Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
#   0.000   2.155  12.793  13.144  13.748  56.350

# plot nsd over time
duck1_y2_mv %>%
  ggplot() +
  geom_line(aes(
    x = time,
    y = as.numeric(units::set_units(nsd, "km2"))
  )) +
  ylab("Distance from start point (km2)") +
  ggtitle("Duck 1 Year 2 Net Squared Displacement") +
  theme_bw()

# plot nsd as a dygraph
# xts won't accept a move2 object,
# so we first need to extract the nsd column and put it on our original dataset, duck1_y2
# since move2 uses the units package and the move2 object's nsd is a units class,
# we convert it into a numeric class for our tibble and convert from m2 to km2 by dividing by 1,000,000
duck1_y2 <- duck1_y2 %>%
  mutate(nsd = as.numeric(duck1_y2_mv$nsd) / 1000000) # convert to km2

# now we can make the dygraph
(duck1_y2_nsd_dygraph <- duck1_y2 %>%
  select(time, nsd) %>%
  xts::xts(x = .$nsd, order.by = .$time) %>%
  dygraphs::dygraph() %>%
  dygraphs::dyAxis("y", label = "Distance from start point (km2)") %>%
  dygraphs::dyOptions(colors = "blue") %>%
  dygraphs::dyRangeSelector())


# Revisitation analysis - recurse package
####### recurse

# probably easiest to work with the data in format required by recurse:
# 4 column dataframe:
# x          y                   t     id
# x : x coords (NOT latlong)
# y: y coords
# y: datetime
# id: id name e.g. duck1

# recurse can also work with move objects (from the move original package, not move2)
#  but worth trying in case they updarte the package

# The recurse package supports both move objects and data frames
# here we demonstrate creating a data frame with the x, y, time, and id
# duck1_y2.df = as.data.frame
# convert duck1_y2_mv into projected coord system in m (WGS84 is lat long, not suitable for distance-based analysis)

# using EPSG 7855
duck1_y2_mv_7855 <- sf::st_transform(duck1_y2_mv, crs = 7855)
# now make recurse input dataframe
duck1_y2.df = data.frame(st_coordinates(duck1_y2_mv_7855))
duck1_y2.df$time = duck1_y2_mv_7855$time
duck1_y2.df$id = "duck1_y2"

# information to select radius
# calculate time and distance of each step
timeDiff = diff(as.numeric(duck1_y2.df$time) / 3600) # in hours
# distDiff = sqrt(diff(duck1_y2.df$coords.x1)^2 + diff(duck1_y2.df$coords.x2)^2)
distDiff = sqrt(diff(duck1_y2.df$X)^2 + diff(duck1_y2.df$Y)^2)

sum(timeDiff > 1) / length(timeDiff)
# 0.5088308

# 500m radius as neighbourhood movement analysis
duck1_y2visit50 = getRecursions(duck1_y2.df, 50)

# different aspects of recurse object
duck1_y2visit50$revisits
duck1_y2visit50$residenceTime
duck1_y2visit50$radius
duck1_y2visit50$dists
duck1_y2visit50$revisitStats
duck1_y2visit50$timeunits


# plot results
par(mfrow = c(1, 1), las = 1, bty = "l")
plot(duck1_y2visit50, duck1_y2.df) # full view
drawCircle(275000, 5763000, 500) # shows what 50m radius looks like
plot(
  duck1_y2visit50,
  duck1_y2.df,
  xlim = c(280000, 285000),
  ylim = c(5762000, 5769000)
) # zoomed in

hist(
  duck1_y2visit50$revisits,
  breaks = 20,
  xlab = "Revisitations",
  main = "Duck 1 year 2 50m revisits - frequency",
  col = "gray70"
)
hist(
  duck1_y2visit50$revisitStats$timeInside,
  breaks = 20,
  xlab = "Time inside (h)",
  main = "Duck 1 year 2 50m revisits - time inside",
  col = "gray70"
)

par(mfrow = c(1, 1))

####
# These additional metrics can be examined on a per visit basis.
# For example, one could examine the correlation of visit length with visit entrance time.

# Ensure `entranceTime` is in POSIXct format
# duck1_y2visit50$revisitStats$entranceTime <- as.POSIXct(duck1_y2visit50$revisitStats$entranceTime, format = "%Y-%m-%d %H:%M:%S")

# Extract the hour from `entranceTime`
duck1_y2visit50$revisitStats <- duck1_y2visit50$revisitStats %>%
  mutate(entranceHour = format(entranceTime, "%H")) # Extract hour as a factor

# Create the boxplot
ggplot(duck1_y2visit50$revisitStats, aes(x = entranceHour, y = timeInside)) +
  geom_boxplot() +
  labs(
    x = "Entrance Hour (Hour of Day)",
    y = "Visit Duration (h)",
    title = "Duck 1 50m Patch Visit Duration by Entrance Hour"
  ) +
  theme_bw()

#

# ctmm - home range, movement paths & more using continous time movement models
# first, convert to ctmm 'telemetry' object
duck1_y2_tel <- ctmm::as.telemetry(duck1_y2)
# Minimum sampling interval of 8 seconds in unknown
# Warning message:
# In as.telemetry.data.frame(duck1_y2) :
#   No MoveBank or GBIF identification found. Assuming data corresponds to one indiviudal.
# ctmm requires a movebank data format; e.g. renaming UUID to id
# this is especially important if we want to run ctmm on multiple individuals at once

# check the CRS
projection(duck1_y2_tel)
# WGS84
# [1] "+proj=tpeqd +lat_1=-38.2223611126933 +lon_1=144.491002766765 +lat_2=-38.226551061882 +lon_2=144.533591162092 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"

# calibration - using the stationary data

# plot our data
# unless disabled, ctmm automatically changes the point size by the DOP
# (a measure of gps uncertainty)
ctmm::plot(duck1_y2_tel)
title("Duck 1 year 2 movement with DOP")

# save the image using png() if you wish
# if making a plot using png(),
# first you call the function with the designated pathname and image resolution
png("03_plots/duck1_y2_ctmm_plot.png", width = 800, height = 600, res = 100)
ctmm::plot(duck1_y2_tel)
title("Duck 1 year 2 movement with DOP")
# then you need to call dev.off() to save the image and close the plotting device
dev.off()

# checking sampling schedule using dt.plot()
ctmm::dt.plot(duck1_y2_tel)
title("Duck 1 year 2 GPS sampling schedule")
# save the image
png(
  "03_plots/duck1_y2_sampling_interval_plot.png",
  width = 800,
  height = 600,
  res = 100
)
ctmm::dt.plot(duck1_y2_tel)
title("Duck 1 year 2 GPS sampling schedule")
dev.off()

# variograms in ctmm
# Variograms are used to visualise the time autocorrelation structure of the data.
# It can help us look at settlement patterns;
#  if there is an asymptote (flat line),
#  it suggests we have enough data from the animal that we know it’s home range size

# We can assign the sampling schedule as an object and
# supply it as the ‘dt’ argument in a variogram
duck1_y2_dt <- c((1 / 60), 1) %#% "hour" # 1min and 1h are main sampling schedules
level <- c(0.5, 0.95) # 5-% ad 95% confidence intervals
vg_duck1_y2 <- ctmm::variogram(duck1_y2_tel, dt = duck1_y2_dt, res = 2)
plot(vg_duck1_y2, fraction = 1, level = level)
title("Duck1 year 2 variogram")

# save image
png("03_plots/duck1_y2_variogram.png", width = 800, height = 600, res = 100)
plot(vg_duck1_y2, fraction = 1, level = level)
title("Duck1 year 2 variogram")
dev.off()

# periodograms in ctmm
# periodograms visualise the periodicity/temporal cycles in the data - e.g daily, monthly, seasonal patterns
# e.g. we might see a spike in the data if the duck is very active on the new moon,
#  or following the tides, or has a yearly migration pattern
pg_duck1_y2 <- ctmm::periodogram(duck1_y2_tel, res.time = 2, fast = 2)
# plot periodogram without diagnostics
plot(pg_duck1_y2, max = TRUE, cex = 0.5)
title("Duck 1 year 2 periodogram")
# we can see a spike at the daily mark.
#  Is this a legitimate pattern, or an artefact of the sampling schedule?
# we can run a diagnostic periodogram to compare the actual data to a simulation based purely on the sampling schedule
# if the red diagnostic points overlap with the black real data points, then it is just an artefact
plot(pg_duck1_y2, diagnostic = TRUE, max = TRUE, cex = 0.5)
title("Duck 1 year 2 diagnostic periodogram")
# we can see that the red and black dots overlap on the daily mark,
# it is an artefact of the sampling schedule
# there is a bit of divergence at the ~monthly mark;
# maybe the duck shows some rough monthly patterns in movement?

# save plots
# basic periodogram
png("03_plots/duck1_y2_periodogram", width = 800, height = 600, res = 100)
plot(pg_duck1_y2, max = TRUE, cex = 0.5)
title("Duck 1 year 2 periodogram")
dev.off()

# diagnostic periodogram
png(
  "03_plots/duck1_y2_variogram_diagnostic.png",
  width = 800,
  height = 600,
  res = 100
)
plot(pg_duck1_y2, diagnostic = TRUE, max = TRUE, cex = 0.5)
title("Duck 1 year 2 diagnostic periodogram")
dev.off()

# ctmm's main function - fitting movement models & home ranges
# first we need to tune the variogram which wil be our model basis
# we can use ctmm.guess() for this.
# change parameters by pressing on the grey cog in the top left corner of the plot
# we want the variogram red line to go through as many black dots as possible
# the initial guesstimate is normally fine
# note the values it takes so you can recreate the model if needed
# then, click "Save to GUESS"
# set the 'name' so you can save multiple GUESS objects (e.g. for different ducks)
# you can set error = TRUE if you want to include a model of gps error in the model
# but, this massively increases model run times. Your choice
# if you want to set to error, tick the error(logical) button in the GUESS tab
ctmm::ctmm.guess(
  duck1_y2_tel,
  name = "duck1_y2_guess",
  CTMM = ctmm(error = FALSE)
)

# stepwise fitting with the error models included
duck1_y2_tel_FIT <- ctmm.select(
  duck1_y2_tel,
  duck1_y2_guess,
  trace = TRUE,
  verbose = TRUE,
  cores = 4
)
# if you get errors on your platform, try cores = 1
# running the models here can take a while, especially if you have big data

summary(duck1_y2_tel_FIT)
#                        ΔAICc ΔRMSPE (m) DOF[area]
# OU anisotropic      0.000000   915.1177  117.1569
# OUF anisotropic     1.972886   882.3501  124.6643
# OU               2074.119830   604.3268  140.1366
# OUF              2076.096065   578.9808  147.7729
# IID anisotropic 30026.387157     0.0000 5662.0000
# OUf anisotropic 30028.390339     0.0000 5662.0000

# extract highest performing model
duck1_y2_OU_aniso <- duck1_y2_tel_FIT[[1]]

# home range estimations using akde() function
# autocorrelated kernel density estimates
# if we wanted a traditional kernel density estimate
# (not taking into account spatiotemporal autocorrelation between points
# and focused solely on point density), we would use an IID model
# we are not using an error-informed model,
# but we will weight the akde according to the sampling regime
duck1_y2_wAKDE <- akde(
  data = duck1_y2_tel,
  CTMM = duck1_y2_OU_aniso,
  weights = TRUE,
  fast = TRUE,
  dt.plot = TRUE,
  dt = c((1 / 60) %#% 'hour')
) # bandwidth of 1 min
# these models can take a while to run.
# save your file as .RData
save(duck1_y2_wAKDE, file = "01_tidy_data/duck1_y2_wAKDE.RData")

# plotting akde
# calculate extent (basically home range bounding box)
duck1_y2_ext <- extent(
  list(duck1_y2_wAKDE), # list in case you want to include other extents e.g. for year 1 or 3
  level = 0.95, # show 95% CIs
  complete = TRUE
) # complete calculates coords extent of UD objects
# plot
plot(duck1_y2_wAKDE, xlim = duck1_y2_ext$x, ylim = duck1_y2_ext$y)
plot(duck1_y2_tel, add = TRUE) # add our GPS points
title(expression("Duck 1 year 2 weighted AKDE"["C"]))

# save image
png("03_plots/duck1_y2_wAKDE.png", width = 800, height = 600, res = 100)
plot(duck1_y2_wAKDE, xlim = duck1_y2_ext$x, ylim = duck1_y2_ext$y)
plot(duck1_y2_tel, add = TRUE) # add our GPS points
title(expression("Duck 1 year 2 weighted AKDE"["C"]))
dev.off()

# how big is the area?
summary(duck1_y2_wAKDE)
# $DOF
# area bandwidth
# 117.1569  386.5040
#
# $CI
# low      est     high
# area (square kilometers) 43.50563 52.59782 62.53994
#
# attr(,"class")
# [1] "area"

# for different CI's size, we can also make a shapefile (below) and measure its area

# occurrence distributions
# occ dists are basically a probability surface of the actual movement track
# of the animal
# if our sampling regime were theoretically every 1s, it would be a 1D line
duck1_y2_occ <- ctmm::occurrence(data = duck1_y2_tel, CTMM = duck1_y2_OU_aniso)

plot(duck1_y2_occ)
title(expression("Duck 1 year 2 occurrence distribution"))
# these might be less contiguous for birds since they can fly really fast between locations

# save image
png("03_plots/duck1_y2_occ.png", width = 800, height = 600, res = 100)
plot(duck1_y2_occ)
title(expression("Duck 1 year 2 occurrence distribution"))
dev.off()

# saving home ranges and occ dists as rasters and vectors
# we can use the writeVector and writeRaster functions for this

# home range first: vectors then rasters
# vectors (shapefiles)
# 95% HR
ctmm::writeVector(
  duck1_y2_wAKDE,
  filename = '01_tidy_data/home_ranges/duck1_y2_wAKDE_95',
  level.UD = 0.95,
  filetype = "ESRI Shapefile"
)
# 50% HR
ctmm::writeVector(
  duck1_y2_wAKDE,
  filename = '01_tidy_data/home_ranges/duck1_y2_wAKDE_50',
  level.UD = 0.5,
  filetype = "ESRI Shapefile"
)

# rasters (no error margins as we just alter the symbology and thresholds of the raster directly)
ctmm::writeRaster(
  duck1_y2_wAKDE,
  filename = '01_tidy_data/home_ranges/duck1_y2_wAKDE.tif'
)

# occurrence distribution
# vector shapefile
ctmm::writeVector(
  duck1_y2_occ,
  filename = '01_tidy_data/occ_dists/duck1_y2_occ',
  filetype = "ESRI Shapefile"
)
# raster grid
ctmm::writeRaster(
  duck1_y2_occ,
  filename = '01_tidy_data/occ_dists/duck1_y2_occ.tif'
)


# how big is the home range?
# import our shapefiles and find out!
# import shapefiles + measure area:
duck1_y2_wAKDE_50_shp <- terra::vect(
  '01_tidy_data/home_ranges/duck1_y2_wAKDE_50/duck1_y2_wAKDE_50.shp'
)
duck1_y2_wAKDE_95_shp <- terra::vect(
  '01_tidy_data/home_ranges/duck1_y2_wAKDE_95/duck1_y2_wAKDE_95.shp'
)

# check the CRS by caling the objects
# seems to have WGS84 projection

# Calculate area in square kilometers
# wAKDE_e 50
expanse(duck1_y2_wAKDE_50_shp, unit = 'km', transform = TRUE)

# 8.86513 10.71948 12.73999

# wAKDE_e 95
expanse(duck1_y2_wAKDE_95_shp, unit = 'km', transform = TRUE)

# 43.52820 52.62795 62.57137

# as we can see, the 95% home range estimations are very similar to those from
# summary(akde)

# speed estimates
# will work with OUF models, but not with OU models
# a note from Chris Fleming (ctmm author):
# "The OU model is then one where the persistence of motion is not measurable,
# because of the coarseness of the data,
# and you can't resolve speeds or velocity autocorrelation.
# The true process will have finite velocities,
# but in coarse data the OU model with its fractal motion
# and infinite velocities is all that you can estimate from the data alone.

# average speed of a tracked animal
ctmm::speed(duck1_y2_OU_aniso, duck1_y2_tel)

ctmm::speed(duck1_y2_OU_aniso)

# congrats! You have completed the ctmm coding crash course
# for more (e.g. inter-individual interactions), check out the
# ctmm vignettes online

# Group ducks 1, 2 and 3 together and run the function below on them all
ducks <- list(duck1, duck2, duck3)

ducks <- lapply(ducks, function(duck) {
  duck %>%
    mutate(
      fix_success = ifelse(
        Latitude == 200 & Longitude == 200 | Altitude < 0,
        "Failed",
        "Successful"
      )
    )
})

# make new dataset with only successful fixes
ducks_successful <- lapply(ducks, function(duck) {
  duck %>%
    filter(fix_success == "Successful")
})

# process rest of the data
ducks_successful <- lapply(ducks, function(duck) {
  duck %>%
    rename(
      transmitting_time = `Transmitting time`,
      collecting_time = `Collecting time`,
      longitude = Longitude,
      latitude = Latitude,
      altitude = Altitude,
      altitude_ellipsoid = `Altitude (Ellipsoid)`,
      speed = Speed,
      north_speed = `North Speed`,
      east_speed = `East Speed`,
      down_speed = `Down Speed`,
      course = Course,
      satellite_used = `Satellite used`,
      positioning_mode = `Positioning mode`,
      hor_accuracy = HorAccuracy,
      ver_accuracy = VerAccuracy,
      gps_time_consumption = `GPS time consumption`,
      data_source = `Data Source`,
      hdop = HDOP,
      vdop = VDOP
    ) %>%
    select(
      UUID,
      collecting_time,
      longitude,
      latitude,
      altitude,
      altitude_ellipsoid,
      speed,
      north_speed,
      east_speed,
      course,
      satellite_used,
      positioning_mode,
      hor_accuracy,
      ver_accuracy,
      gps_time_consumption,
      data_source,
      hdop,
      vdop
    )
})

# altitude over time
# plot altitude over time for each duck in a single plot for each duck
# combine using cowplot
duck1_altitude_plot <- ggplot(
  ducks_successful[[1]],
  aes(x = collecting_time, y = altitude)
) +
  geom_line() +
  labs(title = "Duck 1 Altitude Over Time") +
  xlab("Time") +
  ylab("Altitude (m)") +
  theme_minimal()
