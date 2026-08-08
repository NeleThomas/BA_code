# ==============================================================================
# Custom Function: generate_sca_plot_main
# Takes the extracted multiverse results and builds the SCP for MAIN ANALYSIS ONLY
# ==============================================================================

generate_sca_plot_main <- function(final_results_clean) {
  
  # prepare data for plot (sort per global d value)
  plot_data <- final_results_clean %>%
    drop_na(d_value) %>% 
    arrange(d_value) %>%
    mutate(spec_rank = row_number())
  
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
    "target_correct_blank" = "correct target trials",
    "cex_sequence" = "CEX sequence",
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
      Decision_Node = factor(Decision_Node, levels = node_order),
      Clean_Node = recode(Decision_Node, !!!node_names),
      Choice = recode(Choice, !!!choice_names)
    ) %>%
    mutate(
      Clean_Node = factor(Clean_Node, levels = unname(node_names[node_order]))
    ) %>%
    arrange(Decision_Node, Choice) %>%
    mutate(Choice = factor(Choice, levels = rev(unique(Choice))))
  
  
  # THE CURVE (Main Analysis Only)
  p_top <- ggplot() + 
    
    # 1. Error bars for global d value in background 
    geom_errorbar(data = plot_data, aes(x = spec_rank, ymin = ci_low, ymax = ci_high), 
                  width = 0, color = "gray50", alpha = 0.4) + 
    
    # 2. Global d_value als Punkte und Linie (anstatt der bunten Tasks)
    geom_point(data = plot_data, aes(x = spec_rank, y = d_value), 
               color = "black", size = 0.8, alpha = 0.8) +
    geom_line(data = plot_data, aes(x = spec_rank, y = d_value), 
              color = "black", linewidth = 0.3, linetype = "solid") +
    
    # 3. Baseline at zero 
    geom_hline(yintercept = 0, color = "black", linewidth = 0.5) + 
    
    theme_classic() + 
    labs(y = "Overall Effect Size (dz)") + 
    
    # 4. Theme 
    theme( 
      panel.background = element_rect(fill = "#CCDDEA", color = NA), 
      axis.title.x = element_blank(), 
      axis.text.x = element_blank(),  
      axis.ticks.x = element_blank(), 
      axis.line.x = element_blank(),  
      plot.margin = margin(b = 2)     
    )
  
  # THE DASHBOARD
  p_bottom <- ggplot(dashboard_data, aes(x = spec_rank, y = Choice, color = Decision_Node)) + 
    geom_point(shape = 16, size = 0.5, alpha = 0.5) + 
    facet_grid(Clean_Node ~ ., scales = "free_y", space = "free_y", switch = "y") +
    theme_classic() + 
    scale_color_brewer(palette = "Dark2") +
    labs(x = "Specification (n)", y = "") + 
    theme( 
      legend.position = "none", 
      panel.grid.major.y = element_line(color = "gray95", linewidth = 0.5), 
      axis.text.y = element_text(size = 8, color = "black"), 
      strip.placement = "outside", 
      strip.background = element_blank(), 
      strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = 8), 
      panel.spacing = unit(0.3, "lines"), 
      plot.margin = margin(t = 0) 
    )
  
  # fuse and scale
  final_sca_plot_main <- p_top / p_bottom + plot_layout(heights = c(1.2, 2)) 
  
  return(final_sca_plot_main) 
}