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

# load packages
library(usethis)
library(tidyverse)
library(devtools)
library(dygraphs)
library(ggmap)
library(gganimate)
library(geosphere)
library(move2)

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
    UUID,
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

# Net-Squared Displacement (NSD) - distance from first point in a dataset
# using the move2 package
duck1_y2_move2 <- move2::mt_as_move2(
  as_data_frame(duck1_y2),
  coords = c(duck1_y2$longitude, duck1_y2$latitude),
  time_column = duck1_y2$time,
  track_id_column = duck1_y2$UUID,
  crs = "EPSG:4326"
)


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
