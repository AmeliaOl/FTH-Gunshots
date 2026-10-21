library(tidyverse)_

data <- read.csv("data_potentialgunshots_distances.csv", sep = ",", dec = ".")
data_mat <- read.csv("sensor-gunshot_distances.csv", sep = ",", dec = ".")
data_true <- data %>%
  filter(true_positive == 1) %>%
  select(id_gunshot, recorder_id, best_score, true_positive)


best_close <- data_mat %>%
  select(-any_of("site_gunshot")) %>%
  group_by(id_gunshot) %>%
  slice_min(distance_togunshot, n = 5, with_ties = FALSE) %>%
  mutate(rang_distance = row_number()) %>%
  ungroup() %>%
  inner_join(data_vrai, by = c("id_gunshot", "recorder_id")) %>%
  group_by(id_gunshot) %>%
  slice_max(best_score, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(id_gunshot, recorder_id, distance_togunshot, rang_distance, best_score)
