# Reinitialize environment
rm(list = ls())

# Load libraries
library(here)       # here()
library(openxlsx)   # read.xlsx()
library(data.table) # the way datasets are processed here (different from dplyr)

# Import data as data frames
data <- as.data.table(fread(here("data", "derived_data", "data_potentialgunshots_distances.csv")))

# 0. Annotations checked by listening (Excel) replace those of the CSV ----
# Sheet "FP": false positives above the thresholds, listened to and annotated.
# true_positive = 1 -> real gunshot outside the controlled experiment (hunting?)

excel_annot <- as.data.table(read.xlsx(here("data", "derived_data", "False_positives_by_threshold.xlsx"),
                                       sheet = "FP"))
excel_annot <- unique(excel_annot[!is.na(cluster_id),
                                  .(site_gunshot, cluster_id,
                                    xl_sound = detected_sound, xl_tp = true_positive)],
                      by = c("site_gunshot", "cluster_id"))
data[excel_annot, on = .(site_gunshot, cluster_id),
     `:=`(detected_sound = i.xl_sound, true_positive = i.xl_tp)]

# 1. Thresholds to compare ----
# Selected in precision-recall_curve_F1.R
#   Mataroni: threshold = 1       (95% recall and maximum F1)
#   Gabaret : threshold = 1       (maximum F1)
#   Gabaret : threshold = 0.99996 (95% recall)

thresholds <- data.table(
  site_gunshot = c("mataroni", "mataroni", "gabaret", "gabaret"),
  threshold    = c(1, 1, 0.99996, 1),
  column_name  = c("Mataroni_95", "Mataroni_F1", "Gabaret_95", "Gabaret_F1")
)

# 2. Keep the highest-scoring observation per cluster ----
# Same rule as in precision-recall_curve_F1.R:
# ties are resolved by original row order.

data[, original_row := .I]
data[, gunshot := fifelse(is.na(true_positive), 0, true_positive)]

# The annotation may be written on any row of a cluster, not only on
# the best-scoring one: keep the first non-empty annotation per cluster.
cluster_sounds <- data[!is.na(detected_sound) & trimws(detected_sound) != "",
                       .(detected_sound = detected_sound[which.min(original_row)]),
                       by = .(site_gunshot, cluster_id)]

best_per_cluster <- data[order(site_gunshot, cluster_id, -best_score, original_row)][
  , .SD[1], by = .(site_gunshot, cluster_id)]

best_per_cluster[, detected_sound := NULL]
best_per_cluster <- merge(best_per_cluster, cluster_sounds,
                          by = c("site_gunshot", "cluster_id"), all.x = TRUE)



# 3. Group annotations into homogeneous sound categories ----
# Raw annotations are free text (English/French, sometimes with "?").
# The first matching rule wins.

categorise_sound <- function(x) {
  
  x <- tolower(trimws(gsub("\\s+", " ", x)))
  
  fcase(
    grepl("unknown|unclear", x),
    "Unidentified",
    grepl("forest|machine|\\bcar\\b|exploitation|tractor", x),
    "Forest machinery",
    grepl("branch|tree|chablis|chute|tombe", x),
    "Falling branches and trees",
    grepl("rain|pluie", x),
    "Rain",
    grepl("bird|frog|monkey|circade|cicada|fly|insect|animal", x),
    "Animals",
    grepl("human|humain|voice|voix", x),
    "Human activity",
    default = "Unidentified"
  )
}

best_per_cluster[, sound_category := categorise_sound(detected_sound)]

# Check the grouping of the raw annotations
print(unique(best_per_cluster[!is.na(detected_sound),
                              .(detected_sound, sound_category)])[order(sound_category)])



# 4. Count false positives by sound category and threshold ----
# False positive = best score >= threshold but not a gunshot

fp_counts <- rbindlist(lapply(seq_len(nrow(thresholds)), function(i) {
  
  site <- thresholds$site_gunshot[i]
  thr  <- thresholds$threshold[i]
  
  best_per_cluster[site_gunshot == site & best_score >= thr & gunshot == 0,
                   .N, by = sound_category][
                     , column_name := thresholds$column_name[i]]
}))



# 5. Build the table: one row per sound, one column per threshold ----

sound_levels <- c("Forest machinery",
                  "Falling branches and trees",
                  "Rain",
                  "Animals",
                  "Human activity",
                  "Unidentified")

fp_counts[, sound_category := factor(sound_category, levels = sound_levels)]
fp_counts[, column_name := factor(column_name, levels = thresholds$column_name)]

table_fp <- dcast(fp_counts, sound_category ~ column_name,
                  value.var = "N", fill = 0, drop = FALSE)

# Remove categories with no false positive in any column
num_cols <- thresholds$column_name
table_fp <- table_fp[rowSums(table_fp[, ..num_cols]) > 0]

# Add the total row
total_row <- table_fp[, lapply(.SD, sum), .SDcols = num_cols]
total_row[, sound_category := "Total false positives"]
table_fp[, sound_category := as.character(sound_category)]
table_fp <- rbind(table_fp, total_row, use.names = TRUE)

setnames(table_fp, "sound_category", "Sound detected")

print(table_fp)



# 6. Formatted table (optional) ----
# install.packages("gt") if needed

library(gt)

table_fp_gt <- gt(table_fp) |>
  tab_spanner(label = "Mataroni", columns = c(Mataroni_95, Mataroni_F1)) |>
  tab_spanner(label = "Gabaret",  columns = c(Gabaret_95, Gabaret_F1)) |>
  cols_label(Mataroni_95 = "95% recall", Mataroni_F1 = "Maximum F1",
             Gabaret_95  = "95% recall", Gabaret_F1  = "Maximum F1") |>
  cols_align(align = "center", columns = all_of(num_cols)) |>
  cols_width(1 ~ px(200), everything() ~ px(110)) |>
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_body(rows = `Sound detected` == "Total false positives"))

table_fp_gt

# Save as an image for the report
# gtsave(table_fp_gt, here("analyses", "table_false_positives_by_sound.png"))

