# Reinitialize environment
rm(list = ls())

# Load libraries
library(here)       # here()
library(openxlsx)   # read.xlsx()
library(data.table) # the way datasets are processed here (different from dplyr)


# Import data as data frames
mataroni_data <- as.data.table(
  get(load(here("data", "raw_data",
                "SIMULTANEOUS_detections_mataroni.RData"),
           envir = e <- new.env()), envir = e))

gabaret_data <- as.data.table(
  get(load(here("data", "raw_data",
                "SIMULTANEOUS_detections_gabaret.RData"),
           envir = e <- new.env()), envir = e))

gunshots_data <- as.data.table(
  get(load(here("data", "raw_data",
                "gunshot_time_location.RData"),
           envir = e <- new.env()), envir = e))

mataroni_truepositive_data <- as.data.table(
  get(load(here("data", "raw_data",
                "SIMULTANEOUS_detections_mataroni_TP.RData"),
           envir = e <- new.env()), envir = e))

gabaret_truepositive_data <- as.data.table(
  get(load(here("data", "raw_data",
                "SIMULTANEOUS_detections_gabaret_TP.RData"),
           envir = e <- new.env()), envir = e))



# 1. Prepare data ----

# Add a site variable
mataroni_data[, site_gunshot := "mataroni"]
gabaret_data[, site_gunshot := "gabaret"]

# Check the time zone
attributes(gabaret_data$start_datetime)
attributes(mataroni_data$start_datetime)


# Convert character columns to POSIXct
gabaret_data[, start_datetime := as.POSIXct(
  start_datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]

gabaret_data[, end_datetime := as.POSIXct(
  end_datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]

mataroni_data[, start_datetime := as.POSIXct(
  start_datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]

mataroni_data[, end_datetime := as.POSIXct(
  end_datetime, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]


# Correct the time zone
gabaret_data[, start_datetime := as.POSIXct(format(start_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                                            format = "%Y-%m-%d %H:%M:%S", tz = "America/Cayenne")]
gabaret_data[, end_datetime := as.POSIXct(format(end_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                                          format = "%Y-%m-%d %H:%M:%S", tz = "America/Cayenne")]

mataroni_data[, start_datetime := as.POSIXct(format(start_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                                             format = "%Y-%m-%d %H:%M:%S", tz = "America/Cayenne")]
mataroni_data[, end_datetime := as.POSIXct(format(end_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                                           format = "%Y-%m-%d %H:%M:%S", tz = "America/Cayenne")]

# Check the time zone
attributes(gabaret_data$start_datetime)
attributes(mataroni_data$start_datetime)

# Bind data and create a site variable
data <- rbindlist(list(mataroni_data, gabaret_data), use.names = TRUE)

# Check the time zone
attributes(data$start_datetime)

# Convert data frame into data table
setDT(gunshots_data)
setDT(mataroni_truepositive_data)
setDT(gabaret_truepositive_data)

# Keep useful columns in both data sets
common_col <- intersect(names(gabaret_truepositive_data), names(mataroni_truepositive_data))

# Bind true_positive data
gabaret_truepositive_data_simplified <- gabaret_truepositive_data[, ..common_col]
mataroni_truepositive_data_simplified <- mataroni_truepositive_data[, ..common_col]
truepositive_data <- rbindlist(list(mataroni_truepositive_data_simplified,
                                    gabaret_truepositive_data_simplified),
                               use.names = TRUE)

# Convert date and time
gunshots_data[, date_gunshot := as.Date(date_gunshot, origin = "1899-12-30")]
gunshots_data[, time_gunshot := as.ITime(format(time_gunshot, "%H:%M:%S"))]

# Correct an hour exact time
gunshots_data[time_gunshot == as.ITime("12:21:59"), time_gunshot := as.ITime("12:22:00")]

# Correct a writing error on the hour gunshot 6 was fired
gunshots_data[time_gunshot == as.ITime("10:54:00"), time_gunshot := as.ITime("10:55:00")]

# Correct a writing error on the hour gunshot 21 was fired
gunshots_data[time_gunshot == as.ITime("21:26:00"), time_gunshot := as.ITime("21:27:00")]

# Correct a writing error on the hour gunshot 24 was fired
gunshots_data[time_gunshot == as.ITime("21:39:00"), time_gunshot := as.ITime("21:40:00")]

# Create a compiled variable of date and time
gunshots_data[, datetime_gunshot := as.POSIXct(paste(date_gunshot, time_gunshot),
                                               format = "%Y-%m-%d %H:%M:%S",
                                               tz = "America/Cayenne")]

# Check the time zone
attributes(gunshots_data$datetime_gunshot)



# 2. Calculate variables ----

# Create variables for the potential interval for the gunshot
gunshots_data[, `:=`(interval_start = datetime_gunshot - 30,
                     interval_end   = datetime_gunshot + 59)]

# Define potential gunshots per site in a [-30, +59] seconds interval
data[, potential_gunshot := mapply(
  function(x, site) {
    any(x >= gunshots_data[site_gunshot == site, datetime_gunshot] - 30
        & x <= gunshots_data[site_gunshot == site, datetime_gunshot] + 59)
  }, start_datetime, site_gunshot)]

# Convert TRUE/FALSE to 0/1
data[, potential_gunshot := as.integer(potential_gunshot)]


# Add the gunshot ID
data[potential_gunshot == 1, id_gunshot := mapply(
  function(x, site) {
    matches <- gunshots_data[site_gunshot == site
                             & x >= interval_start
                             & x <= interval_end,
                             id_gunshot]
    if (length(matches) > 0) matches[1] else NA_integer_
  }, start_datetime, site_gunshot)]

# Check results
table(data$potential_gunshot)
table(data$site_gunshot, data$potential_gunshot)
table(data$site_gunshot, data$id_gunshot, data$potential_gunshot)

# Create an ID
data[, output_id := .I]

# Check if best_index is a unique key
uniqueN(data$best_index)
uniqueN(mataroni_truepositive_data$best_index)

# Order the data set
setcolorder(data, c("output_id", setdiff(names(data), "output_id")))

# Add true_positive and detected_sound data
data <- merge(data, truepositive_data[, .(best_index, true_positive, detected_sound)],
              by = "best_index", all.x = TRUE)



# 3. Export data ----
save(data, file = here("data", "derived_data",
                       "data_potentialgunshots.RData"))

save(gunshots_data, file = here("data", "derived_data",
                                "gunshots_data.RData"))
