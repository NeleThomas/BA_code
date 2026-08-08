# ------------------------------------------------------------------------------
# global effect sizes (median, mean, range)
# ------------------------------------------------------------------------------

effect_size_extraction <- function(final_results_clean) {
  
global_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>% # exclude failed universes
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    min_d = min(d_value),
    max_d = max(d_value)
  )

cat("--- global effect sizes (Cohen's dz) ---\n")
cat("mean d: ", round(global_stats$mean_d, 2), "\n")
cat("median d:     ", round(global_stats$median_d, 2), "\n")
cat("range:        [", round(global_stats$min_d, 2), ", ", round(global_stats$max_d, 2), "]\n\n")


# ------------------------------------------------------------------------------
# 3. effect sizes per trial definition (Node 7)
# ------------------------------------------------------------------------------
cat("--- effect sizes per trial definition (Node 7) ---\n")
trial_def_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node8_trial_def) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(trial_def_stats)
cat("\n")


# ------------------------------------------------------------------------------
# 4. effect sizes per absolute trial boundary (Node 1)
# ------------------------------------------------------------------------------
cat("--- effect sizes per absolute trial boundary (Node 1) ---\n")
bounds_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node1_trial_bounds) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(bounds_stats)

# ------------------------------------------------------------------------------
# 4. effect sizes per minimum trial count (Node 8)
# ------------------------------------------------------------------------------
cat("--- effect sizes per minimum trial count (Node 1) ---\n")
bounds_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  group_by(node6_trial_count) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    n_universes = n(),
    .groups = "drop"
  )
print(bounds_stats)

# ------------------------------------------------------------------------------
# 5. effect sizes for robust approach combined with minimum trial count
# ------------------------------------------------------------------------------
cat("\n--- effect sizes: robust approach x minimum trial count ---\n")
robust_interaction_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  filter(node8_trial_def == "robust_e1") %>% # Isoliert den robust approach
  group_by(node6_trial_count) %>% 
  summarise(
    mean_d = mean(d_value),
    median_d = median(d_value),
    max_d = max(d_value), # Extra: Zeigt dir direkt den allerhöchsten Wert dieser Kombi!
    n_universes = n(),
    .groups = "drop"
  )
print(robust_interaction_stats)
}