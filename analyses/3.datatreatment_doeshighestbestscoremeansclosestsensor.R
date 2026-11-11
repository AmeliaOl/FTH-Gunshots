# Reinitialize environment
rm(list = ls())

# Load libraries
library(here)
library(data.table) # fread()
library(tidyverse)

# Import data
data <- fread(here("data", "derived_data", "data_potentialgunshots_distances.csv"))
distances <- fread(here("data", "derived_data", "sensor-gunshot_distances.csv"))

# Select detections that are true gunshots
data_true <- data %>%
  filter(true_positive == 1) %>%
  select(id_gunshot, recorder_id, best_score, true_positive)


# Check if the highest best_score means the closest sensor to the detected gunshot
best_closest <- distances %>%
  
  # remove this column
  select(-any_of("site_gunshot")) %>%
  
  # for each gunshot, keep in increasing order only the 5 closest sensors
  # and assign a rank to each of them
  group_by(id_gunshot) %>%
  slice_min(distance_togunshot, n = 5, with_ties = FALSE) %>%
  mutate(distance_rank = row_number()) %>%
  ungroup() %>%
  
  # keep only true positive detections
  inner_join(data_true, by = c("id_gunshot", "recorder_id")) %>%
  
  # for each gunshot, keep the sensor with the highest best_score
  group_by(id_gunshot) %>%
  slice_max(best_score, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  
  select(id_gunshot, recorder_id, distance_togunshot, distance_rank, best_score)


# Have a look at distance ranks
summary(best_closest$distance_rank)
