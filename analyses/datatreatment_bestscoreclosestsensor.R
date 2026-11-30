# Reinitialize environment
rm(list = ls())

# Load libraries
library(here)
library(data.table) # fread()
library(tidyverse)
library(ggplot2)

# Import data
data <- fread(here("data", "derived_data", "data_potentialgunshots_distances.csv"))
distances <- fread(here("data", "derived_data", "sensor-gunshot_distances.csv"))


# Check per true_positive gunshot the best_score of the closest sensor
data_closestsensor <- distances %>%
  
  # per gunshot, keep the closest sensor
  group_by(id_gunshot) %>%
  slice_min(distance_togunshot, n = 1) %>%
  ungroup() %>%
  
  # remove this column
  select(-site_gunshot) %>%
  
  # add best_score to this gunshot-sensor combination
  left_join(data %>% select(id_gunshot, recorder_id, best_score, true_positive),
            by = c("id_gunshot", "recorder_id")) %>%
  
  # filter on true_positive
  filter(true_positive != 0 | is.na(true_positive))


# Have a look at the best_scores of the closest sensors
summary(data_closestsensor$best_score)
