# Reinitialize environment
rm(list = ls())

# Load libraries
library(here)       # here()
library(openxlsx)   # read.xlsx()
library(data.table) # the way datasets are processed here (different from dplyr)
library(sf)
library(TrackReconstruction)
library(ggplot2)

# Import data as data frames
sensors_coordinates <- read.xlsx(here("data", "raw_data", "sensors_coordinates.xlsx"), sheet = 1)
gunshots_data <- as.data.table(fread(here("data", "derived_data", "gunshots_data.csv")))
data <- as.data.table(fread(here("data", "derived_data", "data_potentialgunshots.csv")))



# 1. Prepare variables ----

# Check time zone
attributes(data$start_datetime)
attributes(data$end_datetime)

# Correct time zone
data[, start_datetime := structure(start_datetime, tzone = "America/Cayenne")]
data[, end_datetime := structure(end_datetime, tzone = "America/Cayenne")]

# Check time zone
attributes(data$start_datetime)
attributes(data$end_datetime)

# Convert data frame into data table
setDT(sensors_coordinates)

# Rename variable
setnames(gunshots_data, old = "long_gunshot", new = "lon_gunshot")

# Convert coordinates system for sensors
sensors_sf <- st_as_sf(sensors_coordinates, coords = c("lon_sensor", "lat_sensor"), crs = 2972)
sensors_wgs84 <- st_transform(sensors_sf, 4326)
coords <- st_coordinates(sensors_wgs84)
sensors_coordinates[, `:=`(lon_sensor = coords[, 1], lat_sensor = coords[, 2])]

# Convert coordinates system for gunshots
gunshots_sf <- st_as_sf(gunshots_data, coords = c("lon_gunshot", "lat_gunshot"), crs = 2972)
gunshots_wgs84 <- st_transform(gunshots_sf, 4326)
coords <- st_coordinates(gunshots_wgs84)
gunshots_data[, `:=`(lon_gunshot = coords[, 1], lat_gunshot = coords[, 2])]

# Check converted coordinates
summary(sensors_coordinates[, .(lon_sensor, lat_sensor)])
summary(gunshots_data[, .(lon_gunshot, lat_gunshot)])

# Add sensors coordinates
data <- merge(data, sensors_coordinates[, .(recorder_id, lon_sensor, lat_sensor)],
              by = "recorder_id", all.x = TRUE)

# Add gunshots coordinates
data <- merge(data, gunshots_data[, .(id_gunshot, lon_gunshot, lat_gunshot)],
              by = "id_gunshot", all.x = TRUE)

# Plot a map of converted coordinates to check
p_coordinates <- ggplot(data[!is.na(id_gunshot)], aes(x = lon_sensor, y = lat_sensor)) +
  geom_point() +
  geom_point(aes(x = lon_gunshot, y = lat_gunshot), shape = 4) +
  coord_equal() +
  theme_bw()

ggsave(filename = here("figures", "gunshotsandsensors_coordinates.png"),
       plot = p_coordinates, width = 30, height = 15, dpi = 300)



# 2. Calculate distance between gunshot and sensors that recorded it based on coordinates ----

# Calculate distances
data[!is.na(id_gunshot),
     distance_togunshot := CalcDistance(lat_gunshot, lon_gunshot, lat_sensor, lon_sensor) * 1000]

# Check calculated distances
summary(data$distance_togunshot)

# Plot a map of converted coordinates and calculated distances to check
p_distances <- ggplot(data[!is.na(id_gunshot)], aes(x = lon_sensor, y = lat_sensor)) +
  geom_point() +
  geom_segment(aes(x = lon_sensor, y = lat_sensor,
                   xend = lon_gunshot, yend = lat_gunshot),
               alpha = 0.3) +
  geom_point(aes(x = lon_gunshot, y = lat_gunshot), shape = 4) +
  coord_equal() +
  theme_bw()

ggsave(filename = here("figures", "distances_sensorstogunshot.png"),
       plot = p_distances, width = 30, height = 15, dpi = 300)



# 3. Calculate all gunshot-sensor distances ----

# Create all combinations of gunshots and sensors
distances <- CJ(id_gunshot = gunshots_data$id_gunshot,
                recorder_id = sensors_coordinates$recorder_id)

# Add gunshots site
distances[gunshots_data, on = "id_gunshot",
          `:=`(site_gunshot = i.site_gunshot)]

# Add sensors site
distances[sensors_coordinates, on = "recorder_id",
          `:=`(site_sensor = i.site_sensor)]

# Select plausible gunshot-sensor combinations
distances <- distances[site_gunshot == site_sensor]

# Add gunshot coordinates
distances[gunshots_data, on = "id_gunshot",
          `:=`(lat_gunshot = i.lat_gunshot, lon_gunshot = i.lon_gunshot)]

# Add sensor coordinates
distances[sensors_coordinates, on = "recorder_id",
          `:=`(lat_sensor = i.lat_sensor, lon_sensor = i.lon_sensor)]

# Calculate distances between all gunshots and sensors (in meters)
distances[, distance_togunshot := CalcDistance(lat_gunshot, lon_gunshot, lat_sensor, lon_sensor) * 1000]

# Check the result
head(distances)
summary(distances$distance_togunshot)



# 4. Export data ----
fwrite(data, here("data", "derived_data", "data_potentialgunshots_distances.csv"), na = "NA")
fwrite(gunshots_data, here("data", "derived_data", "gunshots_data_coordinates_corrected.csv"), na = "NA")
fwrite(sensors_coordinates, here("data", "derived_data", "sensors_coordinates_corrected.csv"), na = "NA")
fwrite(distances, here("data", "derived_data", "sensor-gunshot_distances.csv"), na = "NA")
