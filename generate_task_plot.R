# ==============================================================================
# EXPLORATORY ANALYSIS (RQ2): task specific effects (Flanker, Simon, Stroop)
# ==============================================================================
generate_task_plot <- function(final_results_clean) {
  
cat("--- Significance of the Qm-Test (Omnibus-Test) ---\n")
# in how many universes was it a significant moderator
qm_stats <- final_results_clean %>%
  filter(!is.na(d_value)) %>% 
  summarise(
    total_valid = n(),
    sig_qm = sum(qm_pvalue < 0.05, na.rm = TRUE),
    prop_sig = round((sum(qm_pvalue < 0.05, na.rm = TRUE) / n()) * 100, 1)
  )

cat("Universes with significant Qm-Test (p < 0.05): ", qm_stats$sig_qm, 
    " of ", qm_stats$total_valid, " (", qm_stats$prop_sig, "%)\n\n", sep = "")

cat("--- Medians of the Estimated Marginal Means (EMMs) ---\n")
task_emms <- final_results_clean %>%
  filter(!is.na(d_value)) %>%
  summarise(
    median_flanker = median(emm_flanker, na.rm = TRUE),
    median_simon = median(emm_simon, na.rm = TRUE),
    median_stroop = median(emm_stroop, na.rm = TRUE)
  )

print(task_emms)

# ==============================================================================
# EXPLORATORY PLOT: Distribution of EMMs per Task
# ==============================================================================
# 1. Long format
plot_data <- final_results_clean %>%
  filter(!is.na(d_value)) %>% 
  select(emm_flanker, emm_simon, emm_stroop) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Task",
    values_to = "Effect_Size"
  ) %>%
  # names for plot
  mutate(Task = case_when(
    Task == "emm_flanker" ~ "Flanker",
    Task == "emm_simon" ~ "Simon",
    Task == "emm_stroop" ~ "Stroop"
  ))

# 2. generate Plot
task_plot <- ggplot(plot_data, aes(x = Task, y = Effect_Size, fill = Task)) +
  # Violin-Plot 
  geom_violin(alpha = 0.3, color = NA, trim = FALSE) +
  # Boxplot 
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.size = 0.5, outlier.alpha = 0.3) +
  # colors and themes
  scale_fill_manual(values = c("Flanker" = "#e41a1c", "Simon" = "#377eb8", "Stroop" = "#4daf4a")) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none", 
    panel.grid.major.x = element_blank(),
    axis.title.x = element_text(margin = margin(t = 10, unit = "pt"), face = "bold"),
    axis.title.y = element_text(margin = margin(r = 10, unit = "pt"), face = "bold")
  ) +
  labs(
    x = "Cognitive Task",
    y = expression("Estimated Marginal Mean (" * italic(d[z]) * ")")
  )
return(task_plot)
}
