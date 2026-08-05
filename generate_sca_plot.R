# ==============================================================================
# Custom Function: generate_sca_plot
# Takes the extracted multiverse results and builds the full Specification Curve
# ==============================================================================

generate_sca_plot <- function(results_df) {
  
# prepare data for plot (sort per global d value)
plot_data <- results_df %>%
  # CCEC restriction not for classic
  filter(!(node7_restrictions == "ccec_strict" & node8_trial_def == "classic")) %>%
  drop_na(d_value) %>% 
  arrange(d_value) %>%
  mutate(spec_rank = row_number())

# dataset for results per task type
plot_data_tasks <- plot_data %>%
  select(spec_rank, emm_flanker, emm_simon, emm_stroop) %>%
  pivot_longer(
    cols = c(emm_flanker, emm_simon, emm_stroop),
    names_to = "Task_Type",
    values_to = "emm_value"
  ) %>%
  mutate(Task_Type = recode(Task_Type, 
                            "emm_flanker" = "Flanker", 
                            "emm_simon" = "Simon", 
                            "emm_stroop" = "Stroop")) %>%
  drop_na(emm_value) 

##########################################################
# BLOCK 5: Specification curve plot 
##########################################################

# 1. Define order
node_order <- c(
  "node8_trial_def",
  "node7_restrictions",
  "node1_trial_bounds",
  "node2_transform",
  "node3_within_subj_outlier",
  "node4_subj_acc",
  "node5_subj_rt",
  "node6_trial_count"
)

# A) recode names 
node_names <- c(
  "node8_trial_def" = "trial definition",
  "node7_restrictions" = "trial restrictions",
  "node1_trial_bounds" = "RT-boundaries (Absolut)",
  "node2_transform" = "RT-transformation",
  "node3_within_subj_outlier" = "within-Subject outlier",
  "node4_subj_acc" = "exclusion: Subject-Accuracy",
  "node5_subj_rt" = "exclusion: Subject-RT",
  "node6_trial_count" = "exclusion: min. Trials"
)

# B) recode names options
choice_names <- c(
  # Options Node 8
  "classic" = "classic",
  "robust_e1" = "robust",
  "extended_e2" = "extended (n = 2)",
  "extended_e3" = "extended (n = 3)",
  "matching" = "Matching (RT)",
  
  # Options Node 7 
  "none" = "none",
  "target_correct_blank" = "correct trials only",
  "all_correct_strict" = "CEX sequence",
  "ccec_strict" = "CCEC Sequence strict",
  
  # recurring options (Nodes 1 to 6)
  "yes" = "yes",
  "no" = "no",
  "log" = "log",
  "sd_3" = "\u00B1 3 SD",      
  "below_50" = "< 50%",
  "min_10" = "Min. 10 PE-Trials",
  "both" = "\u00B1 3 SD & <50%"
)

# 2. Prepare data for dashboard
dashboard_data <- plot_data %>% 
  select(spec_rank, starts_with("node")) %>% 
  pivot_longer(cols = starts_with("node"), names_to = "Decision_Node", values_to = "Choice") %>% 
  
  mutate(
    # Save old order
    Decision_Node = factor(Decision_Node, levels = node_order),
    
    # use new names
    Clean_Node = recode(Decision_Node, !!!node_names),
    Choice = recode(Choice, !!!choice_names)
  ) %>%
  
  # nodes with new names as factor
  mutate(
    Clean_Node = factor(Clean_Node, levels = unname(node_names[node_order]))
  ) %>%
  
  # sort choices in facets
  arrange(Decision_Node, Choice) %>%
  mutate(Choice = factor(Choice, levels = rev(unique(Choice))))


# THE CURVE
# THE CURVE
p_top <- ggplot() + 
  
  # 1. Error bars for global d value in background 
  geom_errorbar(data = plot_data, aes(x = spec_rank, ymin = ci_low, ymax = ci_high), 
                width = 0, color = "gray50", alpha = 0.4) + 
  
  # 2. 3 EMMs in color (Bunte Punkte zuerst zeichnen)
  geom_point(data = plot_data_tasks, aes(x = spec_rank, y = emm_value, color = Task_Type), 
             size = 0.8, alpha = 0.8) + 
  
  # 3. thin line for global d value (Schwarze Linie danach zeichnen -> Vordergrund!)
  geom_line(data = plot_data, aes(x = spec_rank, y = d_value), 
            color = "gray10", linewidth = 0.3, linetype = "solid") +
  
  # 4. Baseline at zero (Baseline ganz nach vorne packen ist auch oft gut)
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) + 
  
  # 5. colors for tasks
  scale_color_manual(values = c("Flanker" = "#e41a1c", "Simon" = "#377eb8", "Stroop" = "#4daf4a")) + 
  
  theme_classic() + 
  labs(y = "Estimated Marginal Mean (dz)", color = "Task Type") + 
  
  # 6. Theme 
  theme( 
    legend.position = "top",                             
    panel.background = element_rect(fill = "#CCDDEA", color = NA), 
    axis.title.x = element_blank(), 
    axis.text.x = element_blank(),  
    axis.ticks.x = element_blank(), 
    axis.line.x = element_blank(),  
    plot.margin = margin(b = 2)     
  )

# THE DASHBOARD
p_bottom <- ggplot(dashboard_data, aes(x = spec_rank, y = Choice, color = Decision_Node)) + 
  
  # dots
  geom_point(shape = 16, size = 0.5, alpha = 0.5) + 
  
  # Divide options per nodes 
  # switch = "y" moves names to the right. space = "free_y" for hight.
  facet_grid(Clean_Node ~ ., scales = "free_y", space = "free_y", switch = "y") +
  
  theme_classic() + 
  
  # color palette
  scale_color_brewer(palette = "Dark2") +
  
  labs(x = "Specification (n)", y = "") + 
  theme( 
    legend.position = "none", 
    
    # horizontal line
    panel.grid.major.y = element_line(color = "gray95", linewidth = 0.5), 
    axis.text.y = element_text(size = 8, color = "black"), 
    
    # Facet-settings (For left blocks)
    strip.placement = "outside", #label
    strip.background = element_blank(), # remove grey thing
    strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = 8), # Text horizontal and right-bound
    panel.spacing = unit(0.3, "lines"), # distance between nodes
    
    plot.margin = margin(t = 0) 
  )

# fuse and scale
final_sca_plot <- p_top / p_bottom + plot_layout(heights = c(1.2, 2)) 

# print plot
return(final_sca_plot) 
}