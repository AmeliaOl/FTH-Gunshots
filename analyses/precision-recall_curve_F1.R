# Reinitialize environment
rm(list = ls())

# Load libraries
library(tidyverse)
library(here)


# 1. Load and prepare data ----
df <- read.csv(
  here(
    "data",
    "derived_data",
    "data_potentialgunshots_distances.csv"
  ),
  header = TRUE
) %>%
  mutate(
    original_row = row_number(),
    gunshot = replace_na(true_positive, 0)
  )



# 2. Calculate PR metrics and select thresholds ----

analyse_site <- function(data, site_name) {

  # Filter by site and retain the highest-scoring observation
  # per cluster; ties are resolved by original row order.
  site_data <- data %>%
    filter(site_gunshot == site_name) %>%
    group_by(cluster_id) %>%
    arrange(desc(best_score), original_row, .by_group = TRUE) %>%
    slice_head(n = 1) %>%
    ungroup()

  # Calculate sample prevalence (no-skill baseline)
  total_rows <- nrow(site_data)
  total_positives <- sum(site_data$gunshot == 1)
  no_skill_baseline <- total_positives / total_rows

  # Evaluate all unique observed thresholds between 0.5 and 1.0
  thresholds <- site_data %>%
    filter(best_score >= 0.5, best_score <= 1.0) %>%
    distinct(best_score) %>%
    pull(best_score) %>%
    sort(decreasing = TRUE)

  pr_data <- map_dfr(thresholds, function(threshold) {

    predicted_positive <- site_data$best_score >= threshold

    TP <- sum(predicted_positive & site_data$gunshot == 1)
    FP <- sum(predicted_positive & site_data$gunshot == 0)
    FN <- sum(!predicted_positive & site_data$gunshot == 1)

    precision <- if (TP + FP == 0) NA_real_ else TP / (TP + FP)
    recall <- if (TP + FN == 0) NA_real_ else TP / (TP + FN)

    tibble(
      threshold = threshold,
      TP = TP,
      FP = FP,
      FN = FN,
      precision = precision,
      recall = recall
    )
  }) %>%
    mutate(
      F1 = if_else(
        is.na(precision) | is.na(recall),
        0,
        if_else(
          precision + recall == 0,
          0,
          2 * precision * recall / (precision + recall)
        )
      )
    )

  # Select threshold achieving >=95% recall
  eligible_thresholds <- pr_data %>%
    filter(recall >= 0.95)

  if (nrow(eligible_thresholds) > 0) {

    selected_95 <- eligible_thresholds %>%
      slice_max(threshold, n = 1, with_ties = FALSE)

  } else {

    # Fallback: closest recall to 0.95; ties resolved by higher threshold
    selected_95 <- pr_data %>%
      mutate(recall_difference = abs(recall - 0.95)) %>%
      arrange(recall_difference, desc(threshold)) %>%
      slice_head(n = 1)
  }

  # Select threshold maximizing F1; ties resolved by higher threshold
  selected_f1 <- pr_data %>%
    arrange(desc(F1), desc(threshold)) %>%
    slice_head(n = 1)

  # Print threshold selection results
  cat("\n===================================\n")
  cat("Site:", site_name, "\n")
  cat("===================================\n")
  cat("Observations before cluster selection:", nrow(data %>% filter(site_gunshot == site_name)), "\n")
  cat("Observations after cluster selection:", total_rows, "\n")
  cat("Positive observations:", total_positives, "\n")
  cat("No-skill baseline:", round(no_skill_baseline, 5), "\n")

  cat("\n95% recall strategy:\n")
  cat("Threshold:", formatC(selected_95$threshold, format = "f", digits = 5), "\n")
  cat("Recall:", round(selected_95$recall, 5), "\n")
  cat("Precision:", round(selected_95$precision, 5), "\n")
  cat("F1-score:", round(selected_95$F1, 5), "\n")

  cat("\nMaximum F1 strategy:\n")
  cat("Threshold:", formatC(selected_f1$threshold, format = "f", digits = 5), "\n")
  cat("Recall:", round(selected_f1$recall, 5), "\n")
  cat("Precision:", round(selected_f1$precision, 5), "\n")
  cat("F1-score:", round(selected_f1$F1, 5), "\n")

  # Prepare selected points for plotting
  selected_points <- bind_rows(
    selected_95 %>% mutate(strategy = "95% recall"),
    selected_f1 %>% mutate(strategy = "Maximum F1")
  )

  # Generate PR curve
  pr_plot <- ggplot(pr_data, aes(x = recall, y = precision)) +

    geom_line(
      colour = "#E6A855",
      linewidth = 1
    ) +

    geom_hline(
      yintercept = no_skill_baseline,
      aes(linetype = "No-skill baseline"),
      colour = "grey40",
      linewidth = 0.7
    ) +

    geom_point(
      data = selected_points,
      aes(shape = strategy),
      colour = "black",
      size = 3.5,
      stroke = 1
    ) +

    scale_shape_manual(
      name = NULL,
      values = c(
        "95% recall" = 4,
        "Maximum F1" = 3
      )
    ) +

    scale_linetype_manual(
      name = NULL,
      values = c("No-skill baseline" = "dashed")
    ) +

    scale_x_continuous(
      name = "Recall",
      limits = c(0.85, 1.05),
      breaks = seq(0, 1, by = 0.05),
      expand = c(0, 0)
    ) +

    scale_y_continuous(
      name = "Precision",
      limits = c(0, 1.05),
      breaks = seq(0, 1, by = 0.2),
      expand = c(0, 0)
    ) +

    labs(
      title = paste("Precision–Recall Curve:", site_name)
    ) +

    theme_classic() +

    theme(
      legend.position = c(0.28, 0.55),
      legend.background = element_blank(),
      legend.title = element_blank()
    )

  print(pr_plot)

  # Return results
  list(
    site_data = site_data,
    pr_data = pr_data,
    selected_95 = selected_95,
    selected_f1 = selected_f1,
    no_skill_baseline = no_skill_baseline,
    plot = pr_plot
  )
}



# 3. Analyse both sites ----

results_mataroni <- analyse_site(df, "mataroni")
results_gabaret <- analyse_site(df, "gabaret")



# 4. Calculate confusion matrices ----

calculate_confusion_matrix <- function(data, threshold) {

  data %>%
    mutate(
      actual = factor(
        if_else(gunshot == 1, "Positive", "Negative"),
        levels = c("Positive", "Negative")
      ),
      predicted = factor(
        if_else(best_score >= threshold, "Positive", "Negative"),
        levels = c("Negative", "Positive")
      )
    ) %>%
    count(actual, predicted) %>%
    complete(actual, predicted, fill = list(n = 0)) %>%
    pivot_wider(
      names_from = predicted,
      values_from = n
    ) %>%
    arrange(actual)
}



# 5. Calculate classification metrics from confusion matrices ----

calculate_metrics <- function(cm) {

  TP <- cm$Positive[cm$actual == "Positive"]
  FN <- cm$Negative[cm$actual == "Positive"]
  FP <- cm$Positive[cm$actual == "Negative"]
  TN <- cm$Negative[cm$actual == "Negative"]

  tibble(
    TP = TP,
    FP = FP,
    TN = TN,
    FN = FN,
    Precision = TP / (TP + FP),
    Recall = TP / (TP + FN),
    Specificity = TN / (TN + FP),
    Accuracy = (TP + TN) / (TP + FP + TN + FN),
    F1 = ifelse(
      2 * TP + FP + FN == 0,
      0,
      2 * TP / (2 * TP + FP + FN)
    )
  )
}



# 6. Calculate all four confusion matrices ----

cm_mataroni_95 <- calculate_confusion_matrix(
  results_mataroni$site_data,
  results_mataroni$selected_95$threshold
)

cm_mataroni_f1 <- calculate_confusion_matrix(
  results_mataroni$site_data,
  results_mataroni$selected_f1$threshold
)

cm_gabaret_95 <- calculate_confusion_matrix(
  results_gabaret$site_data,
  results_gabaret$selected_95$threshold
)

cm_gabaret_f1 <- calculate_confusion_matrix(
  results_gabaret$site_data,
  results_gabaret$selected_f1$threshold
)



# 7. Print confusion matrices ----

cat("\nMataroni – 95% recall threshold:\n")
print(cm_mataroni_95)

cat("\nMataroni – maximum F1 threshold:\n")
print(cm_mataroni_f1)

cat("\nGabaret – 95% recall threshold:\n")
print(cm_gabaret_95)

cat("\nGabaret – maximum F1 threshold:\n")
print(cm_gabaret_f1)




# 8. Summarise classification metrics ----

# Helper function to combine confusion matrix metrics
# with the threshold and F1-score selected in section 2
create_metrics_row <- function(cm, selected, label) {

  calculate_metrics(cm) %>%
    mutate(
      Site_and_strategy = label,
      Threshold = selected$threshold,
      F1 = selected$F1
    ) %>%
    select(
      Site_and_strategy,
      Threshold,
      TP, FP, TN, FN,
      Precision, Recall, Specificity, Accuracy, F1
    )
}

# Combine results from all four strategies
metrics_comparison <- bind_rows(

  create_metrics_row(
    cm_mataroni_95,
    results_mataroni$selected_95,
    "Mataroni_95_Recall"
  ),

  create_metrics_row(
    cm_mataroni_f1,
    results_mataroni$selected_f1,
    "Mataroni_Maximum_F1"
  ),

  create_metrics_row(
    cm_gabaret_95,
    results_gabaret$selected_95,
    "Gabaret_95_Recall"
  ),

  create_metrics_row(
    cm_gabaret_f1,
    results_gabaret$selected_f1,
    "Gabaret_Maximum_F1"
  )

) %>%

  # Display thresholds with sufficient decimal places
  mutate(
    Threshold = formatC(
      Threshold,
      format = "f",
      digits = 5
    )
  )

# Print complete classification metrics table
cat("\nClassification metrics:\n")
print(metrics_comparison, n = Inf, width = Inf)

# Identify common recording period across all recorders
overlap_period <- recorder_periods %>%
  summarise(
    overlap_start = max(first_recording),
    overlap_end = min(last_recording),
    overlap_duration_hours = as.numeric(
      difftime(overlap_end, overlap_start, units = "hours")
    )
  )

print(overlap_period)

if (overlap_period$overlap_start <= overlap_period$overlap_end) {

  cat(
    "Common recording period:\n",
    "Start:", as.character(overlap_period$overlap_start), "\n",
    "End:", as.character(overlap_period$overlap_end), "\n",
    "Duration:", round(overlap_period$overlap_duration_hours, 2), "hours\n"
  )

} else {

  cat("No common overlapping recording period across all recorders.\n")

}


######################### overlapping recording time ##################
library(tidyverse)
library(lubridate)

# Convert timestamps to POSIXct
df <- df %>%
  mutate(
    start_datetime = ymd_hms(start_datetime, tz = "UTC"),
    end_datetime = ymd_hms(end_datetime, tz = "UTC")
  )

# Calculate recording period per recorder
recorder_periods <- df %>%
  group_by(recorder_id) %>%
  summarise(
    first_recording = min(start_datetime, na.rm = TRUE),
    last_recording = max(end_datetime, na.rm = TRUE),
    n_recordings = n(),
    .groups = "drop"
  )

print(recorder_periods)

######################### overlapping recording time per site ##################

library(tidyverse)
library(lubridate)

# Convert timestamps to POSIXct
df <- df %>%
  mutate(
    start_datetime = ymd_hms(start_datetime, tz = "UTC"),
    end_datetime = ymd_hms(end_datetime, tz = "UTC")
  )

# Calculate recording period per recorder and sampling site
recorder_periods <- df %>%
  group_by(site_gunshot, recorder_id) %>%
  summarise(
    first_recording = min(start_datetime, na.rm = TRUE),
    last_recording = max(end_datetime, na.rm = TRUE),
    n_recordings = n(),
    .groups = "drop"
  )

print(recorder_periods)


overlap_periods <- recorder_periods %>%
  group_by(site_gunshot) %>%
  summarise(
    overlap_start = max(first_recording),
    overlap_end = min(last_recording),
    overlap_duration_hours = as.numeric(
      difftime(overlap_end, overlap_start, units = "hours")
    ),
    .groups = "drop"
  )

print(overlap_periods)


overlap_periods <- overlap_periods %>%
  mutate(
    overlap_exists = overlap_start <= overlap_end,
    overlap_duration_hours = if_else(
      overlap_exists,
      overlap_duration_hours,
      NA_real_
    )
  )

print(overlap_periods)


############################### total recording time per site #############

library(lubridate)

# 1. Calculate monitoring period per recorder
recorder_duration <- df %>%
  mutate(
    start_datetime = ymd_hms(start_datetime, tz = "UTC"),
    end_datetime = ymd_hms(end_datetime, tz = "UTC")
  ) %>%
  group_by(site_gunshot, recorder_id) %>%
  summarise(
    first_recording = min(start_datetime, na.rm = TRUE),
    last_recording = max(end_datetime, na.rm = TRUE),
    duration_hours = as.numeric(
      difftime(last_recording, first_recording, units = "hours")
    ),
    .groups = "drop"
  )

# 2. Sum monitoring periods per site
site_duration <- recorder_duration %>%
  group_by(site_gunshot) %>%
  summarise(
    n_recorders = n(),
    total_duration_hours = sum(duration_hours),
    total_duration_days = total_duration_hours / 24,
    .groups = "drop"
  )

# 3. View results
print(site_duration)
