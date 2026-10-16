library(tidyverse)
library(ggplot2)

data <- read.csv("data_potentialgunshots_distances - data_potentialgunshots_distances.csv", sep = ",", dec = ".")
data_matrice <- read.csv("sensor-gunshot_distances.csv", sep = ",", dec = ".")

# pour chaque id gunshot prend distance la plus petite de la matrice puis on rajoute grace au id_gun et recorder_id les best scores si Na = non détecté
dataproche <- data_matrice %>%
  group_by(id_gunshot) %>%
  slice_min(distance_togunshot, n = 1) %>%
  ungroup() %>%
  select(-site_gunshot) %>%
  left_join(data %>% select(id_gunshot, recorder_id, best_score, true_positive),by = c("id_gunshot", "recorder_id")) %>% 
  filter(true_positive != 0 | is.na(true_positive))

