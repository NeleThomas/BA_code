# Installing and loading packages ####
# (Uncomment the install lines if you run this on a new machine)
# install.packages("tidyverse") 
# install.packages("multiverse")
# install.packages("lme4")
# install.packages("dplyr")
# install.packages("acdcquery")
# install.packages("ggplot2")
# install.packages("future")
# install.packages("patchwork")
# install.packages("metafor")
# install.packages("R.matlab")

library(tidyverse)
library(multiverse)
library(lme4)
library(dplyr)
library(acdcquery)
library(ggplot2)
library(future)
library(parallel)
library(patchwork) 
library(tidyr)
library(metafor)
library(R.matlab)
library(readr)

# 2. loading Custom Functions ####

source("hajcak_matching2.R")
source("generate_sca_plot.R")
source("run_meta_analysis.R")
source("effect_size_extraction.R")
source("generate_task_plot.R")

# load data ####
db_filepath <- "data/acdc.db"# specify location of the db
conn <- connect_to_db(db_filepath) # establish a connection

argument_list <- list()
argument_list <- add_argument(
  list = argument_list,
  conn = conn,
  variable = "publication_id",
  operator = "greater",
  value = 0
)


columns <- c("task_name"
                          , "dataset_id"
                          , "subject"
                          , "block"
                          , "trial", "rt"
                          , "accuracy"
                        )
all_true <- "and"

raw_data <- query_db(
  conn = conn,
  arguments = argument_list,
  target_vars = columns,
  target_table = "observation_table",
  argument_relation = all_true
)


# NUR ZUM TESTEN 
#raw_data <- raw_data %>% filter(dataset_id %in% unique(raw_data$dataset_id)[1:3])

# ---------------------------------------------------------
# Sample description
# ---------------------------------------------------------
source("sample_description.R")

##################### the multiverse #####################

# ---------------------------------------------------------
# Sort the data before the multiverse
# ---------------------------------------------------------
raw_data <- raw_data %>% 
  filter(rt > 0) %>%
  mutate(rt = rt * 1000) %>% 
  mutate(unique_subject = paste(dataset_id, subject, sep = "_")) %>%
  arrange(unique_subject, block, trial) 
# %>%
  # group_by(unique_subject, block) # Keep grouped for sequence analysis!

#define the mutiverse 
M <- multiverse()
inside(M, {
  
  # =========================================================================
  # BLOCK 1: Preprocessing & Outlier-Flags (Nodes 1, 2, 3)
  # =========================================================================
  
  df_flags <- raw_data %>%
    mutate(
      # Node 1: Absolute Trial Boundaries 
      rt_abs_valid = branch(node1_trial_bounds, 
                            "yes" ~ rt >= 150 & rt <= 2000, 
                            "no"  ~ TRUE),
      
      # Node 2: data transformation
      target_rt = branch(node2_transform, 
                         "none" ~ rt, 
                         "log"  ~ log(rt))
    ) %>%
    
    # Node 3: Within-unique_subject Outlier (based on 'target_rt')
    group_by(unique_subject) %>%
    mutate(
      rt_within_valid = branch(node3_within_subj_outlier,
                               "no" ~ TRUE,
                               "sd_3" ~ target_rt >= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) - 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE)) & 
                                 target_rt <= (mean(target_rt[rt_abs_valid == TRUE], na.rm=TRUE) + 3*sd(target_rt[rt_abs_valid == TRUE], na.rm=TRUE))
      )
    ) %>%
    
    # Regroup 
    group_by(unique_subject, block) %>%
    # final Trial-RT-Flag
    mutate(rt_eligible = rt_abs_valid & rt_within_valid) %>%
    ungroup()
  
  # =========================================================================
  # BLOCK 2: Subject-Level Exclusions (Nodes 4 & 5)
  # =========================================================================
  
  # summary per subject (based on eligible trials)
  subject_summaries <- df_flags %>%
    filter(rt_abs_valid == TRUE) %>% 
    group_by(unique_subject) %>%
    summarise(
      subj_acc = mean(accuracy, na.rm = TRUE),
      subj_mean_rt = mean(rt, na.rm = TRUE)
    ) %>%
    mutate(
      grand_acc_mean = mean(subj_acc),
      grand_acc_sd = sd(subj_acc),
      grand_rt_mean = mean(subj_mean_rt),
      grand_rt_sd = sd(subj_mean_rt)
    )
  
  valid_subj_acc <- branch(node4_subj_acc,
                           "no"       ~ subject_summaries,
                           "below_50" ~ subject_summaries %>% filter(subj_acc >= 0.50),
                           "sd_3"     ~ subject_summaries %>% filter(subj_acc >= (grand_acc_mean - 3*grand_acc_sd) & subj_acc <= (grand_acc_mean + 3*grand_acc_sd)),
                           "both"     ~ subject_summaries %>% filter(subj_acc >= 0.50 & subj_acc >= (grand_acc_mean - 3*grand_acc_sd) & subj_acc <= (grand_acc_mean + 3*grand_acc_sd))
  )
  
  valid_subj_final <- branch(node5_subj_rt,
                             "none" ~ valid_subj_acc,
                             "sd_3" ~ valid_subj_acc %>% filter(subj_mean_rt >= (grand_rt_mean - 3*grand_rt_sd) & subj_mean_rt <= (grand_rt_mean + 3*grand_rt_sd))
  )
  
  # merge flag to df
  df_flags <- df_flags %>%
    mutate(subj_eligible = unique_subject %in% valid_subj_final$unique_subject)
  
  
  # =========================================================================
  # BLOCK 3: Node 7 - Trial elegibility
  # =========================================================================
  
  df_n7 <- branch(node7_restrictions,
                  
                  # -----------------------------------------------------------------------
                  # OPTION 1: No restrictions
                  # -----------------------------------------------------------------------
                  "none" ~ df_flags %>% group_by(unique_subject, block) %>% mutate(
                    elig_e1 = TRUE, elig_con_e1 = TRUE,
                    elig_e2 = TRUE, elig_con_e2 = TRUE,
                    elig_e3 = TRUE, elig_con_e3 = TRUE,
                    elig_classic = TRUE
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 2: "CEX" 
                  # -----------------------------------------------------------------------
                  "target_correct_blank" ~ df_flags %>% group_by(unique_subject, block) %>% mutate(
                    elig_e1 = (accuracy == 1), elig_con_e1 = (accuracy == 1),
                    elig_e2 = (accuracy == 1), elig_con_e2 = (accuracy == 1),
                    elig_e3 = (accuracy == 1), elig_con_e3 = (accuracy == 1),
                    elig_classic = (accuracy == 1)
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 3: "All Correct Strict" 
                  # -----------------------------------------------------------------------
                  "all_correct_strict" ~ df_flags %>% group_by(unique_subject, block) %>% mutate(
                    elig_e1 = (accuracy == 1),
                    elig_con_e1 = (accuracy == 1),
                    
                    elig_e2 = (accuracy == 1 & lag(accuracy, 1) == 1),
                    elig_con_e2 = (accuracy == 1 & lead(accuracy, 1) == 1),
                    
                    elig_e3 = (accuracy == 1 & lag(accuracy, 1) == 1 & lag(accuracy, 2) == 1),
                    elig_con_e3 = (accuracy == 1 & lead(accuracy, 1) == 1 & lead(accuracy, 2) == 1),
                    
                    elig_classic = (accuracy == 1)
                  ),
                  
                  # -----------------------------------------------------------------------
                  # OPTION 4: Strict CCEC-Sequence
                  # -----------------------------------------------------------------------
                  "ccec_strict" ~ df_flags %>% group_by(unique_subject, block) %>% mutate(
                    
                    # ROBUST (E+1 / E-1)
                    # E+1 is t. E is t-1. E-1 is t-2. E-2 is t-3.
                    elig_e1 = (accuracy == 1 & lag(accuracy, 1) == 0 & lag(accuracy, 2) == 1 & lag(accuracy, 3) == 1),
                    # E-1 is t. E-2 is t-1. E is t+1. E+1 is t+2.
                    elig_con_e1 = (accuracy == 1 & lag(accuracy, 1) == 1 & lead(accuracy, 1) == 0 & lead(accuracy, 2) == 1),
                    
                    # EXTENDED N=2 (E+2 / E-2)
                    # E+2 is t. E+1 is t-1. E is t-2. E-1 is t-3. E-2 is t-4.
                    elig_e2 = (accuracy == 1 & lag(accuracy, 1) == 1 & lag(accuracy, 2) == 0 & lag(accuracy, 3) == 1 & lag(accuracy, 4) == 1),
                    # E-2 is t. E-1 is t+1. E is t+2. E+1 is t+3.
                    elig_con_e2 = (accuracy == 1 & lead(accuracy, 1) == 1 & lead(accuracy, 2) == 0 & lead(accuracy, 3) == 1),
                    
                    # EXTENDED N=3 (E+3 / E-3)
                    # E+3 is t. E+2 is t-1. E+1 is t-2. E is t-3. E-1 is t-4. E-2 is t-5.
                    elig_e3 = (accuracy == 1 & lag(accuracy, 1) == 1 & lag(accuracy, 2) == 1 & lag(accuracy, 3) == 0 & lag(accuracy, 4) == 1 & lag(accuracy, 5) == 1),
                    # E-3 is t. E-2 is t+1. E-1 is t+2. E is t+3. E+1 is t+4.
                    elig_con_e3 = (accuracy == 1 & lead(accuracy, 1) == 1 & lead(accuracy, 2) == 1 & lead(accuracy, 3) == 0 & lead(accuracy, 4) == 1),
                    
                    # classic stays false since this makes no sense for lag 1
                    elig_classic = FALSE
                  )
  ) %>% ungroup()
  
  # =========================================================================
  # BLOCK 4: Node 8 - TRIAL DEFINITION 
  # =========================================================================
  
  df_n8 <- branch(node8_trial_def,
                  
                  "classic" ~ df_n7 %>%
                    group_by(unique_subject, block) %>%
                    mutate(
                      Trial_Status = case_when(
                        lag(accuracy, 1) == 0 & elig_classic == TRUE ~ "post_error",
                        lag(accuracy, 1) == 1 & elig_classic == TRUE ~ "control",
                        TRUE ~ NA_character_
                      )
                    ) %>% ungroup(),

                  "robust_e1" ~ df_n7 %>%
                    group_by(unique_subject, block) %>%
                    mutate(
                      Trial_Status = case_when(
                        lag(accuracy, 1) == 0 & elig_e1 == TRUE ~ "post_error",
                        lead(accuracy, 1) == 0 & elig_con_e1 == TRUE ~ "control",
                        TRUE ~ NA_character_
                      )
                    ) %>% ungroup(),

                  "extended_e2" ~ df_n7 %>%
                    group_by(unique_subject, block) %>%         
                    mutate(
                      Trial_Status = case_when(
                        # 1. Post-Error Trial ist IMMER E+1
                        lag(accuracy, 1) == 0 & elig_e1 == TRUE ~ "post_error",
                        
                        # 2. Control Trial 1 (Pre): E-2
                        lead(accuracy, 2) == 0 & elig_con_e2 == TRUE ~ "control",
                        
                        # 3. Control Trial 2 (Post): E+2
                        lag(accuracy, 2) == 0 & elig_e2 == TRUE ~ "control",
                        
                        TRUE ~ NA_character_
                      )
                    ) %>% ungroup(),                      
                  
                  "extended_e3" ~ df_n7 %>%
                    group_by(unique_subject, block) %>%        
                    mutate(
                      Trial_Status = case_when(
                        # 1. Post-Error Trial ist IMMER E+1
                        lag(accuracy, 1) == 0 & elig_e1 == TRUE ~ "post_error",
                        
                        # 2. Control Trial 1 (Pre): E-3
                        lead(accuracy, 3) == 0 & elig_con_e3 == TRUE ~ "control",
                        
                        # 3. Control Trial 2 (Post): E+3
                        lag(accuracy, 3) == 0 & elig_e3 == TRUE ~ "control",
                        
                        TRUE ~ NA_character_
                      )
                    ) %>% ungroup(),                       
                  
                  "matching" ~ hajcak_matching2(df_n7)
  )
  
  # =========================================================================
  # BLOCK 5: final filter
  # =========================================================================
  
  df_clean_pre <- df_n8 %>%
    filter(!is.na(Trial_Status) & rt_eligible == TRUE & subj_eligible == TRUE)
  
  # Node 6: count PE trials
  pe_counts <- df_clean_pre %>%
    filter(Trial_Status == "post_error") %>%
    group_by(unique_subject) %>%
    count() %>%
    ungroup()
  
  df_clean <- branch(node6_trial_count,
                     "none" ~ df_clean_pre,
                     "min_10" ~ df_clean_pre %>% filter(unique_subject %in% pe_counts$unique_subject[pe_counts$n >= 10])
  )
  

  # =========================================================================
  # BLOCK 6: Meta-Analysis & Exploratory Meta-Regression via Custom Function
  # =========================================================================
  
  # 1. Call custom function and pass the cleaned data
  meta_results <- run_meta_analysis(df_clean)
  
  # 2. Extract the primary meta-analysis results for the multiverse
  d_value     <- meta_results$d_value
  ci_low      <- meta_results$ci_low
  ci_high     <- meta_results$ci_high
  
  # 3. Extract the exploratory meta-regression results (EMMs & p-value)
  emm_flanker <- meta_results$emm_flanker
  emm_simon   <- meta_results$emm_simon
  emm_stroop  <- meta_results$emm_stroop
  qm_pvalue   <- meta_results$qm_pvalue
  
  # 4. Extract final trial and subject count
  n_trials_final   <- nrow(df_clean)
  n_subjects_final <- length(unique(df_clean$unique_subject))
  
  # Save RAM 
  rm(list = intersect(ls(), c("df_flags", "df_n7", "df_n8", "df_clean_pre", 
                              "df_clean", "pe_counts", "meta_results",
                              "subject_summaries", "valid_subj_acc", "valid_subj_final")))
  gc()
  
})

# OPTIONAL: Uncomment to use multiple CPU cores
# plan(multisession, workers = parallel::detectCores() - 1)

execute_multiverse(M, progress = TRUE)
  


##########################################################
# BLOCK 4: extract results
##########################################################

results_df <- extract_variables(M, d_value, ci_low, ci_high,
                                emm_flanker, emm_simon, emm_stroop, qm_pvalue,
                                n_trials_final, n_subjects_final)

write_csv(results_df, "backup_results.csv")

# ------------------------------------------------------
# Cleaning: CEX and CCEC filter for classic and matching
# ------------------------------------------------------
results_clean <- final_results_df %>%
  filter(
    !(node8_trial_def == "matching" & node7_restrictions %in% c("target_correct_blank", "ccec_strict")),
    !(node8_trial_def == "classic" & node7_restrictions %in% c("target_correct_blank", "ccec_strict"))
  )

# check how many universes are left
cat("universes planned: ", nrow(final_results_df), "\n")
cat("universes left:    ", nrow(results_clean), "\n")
cat("failed/excluded universes:  ", nrow(final_results_df) - nrow(results_clean), "\n")

write_csv(results_clean, "backup_results_clean.csv")

# Generate Plot using Custom Function
final_sca_plot <- generate_sca_plot(results_clean)

final_sca_plot

ggsave("SCA_Exploratory_Plot_final.png", final_sca_plot, width = 12, height = 9, dpi = 300)

# extract mean, median and range of effect sizes (general and important Nodes)
effect_sizes <- effect_size_extraction(results_clean)

##########################################################
# BLOCK 5: exploratory analysis (task specificity)
##########################################################
# generate task plot and print medians and significance test results

task_plot <- generate_task_plot(results_clean)

# Plot anzeigen
print(task_plot)

# Plot speichern (optional)
ggsave("Task_EMM_Boxplot.png", task_plot, width = 8, height = 6, dpi = 300)

# notes and error checks #####

# Data loss in Matching & Classic - test

# 1. Wo genau treten die Fehler auf? (Kreuztabelle der NAs)
cat("--- Analyse der fehlgeschlagenen Universen ---\n")

starvation_check <- results_clean %>%
  # Gruppieren nach den verdächtigen Nodes (Trial Definition, Sequenz-Filter, Trial Count)
  group_by(node8_trial_def, node7_restrictions, node6_trial_count) %>%
  summarise(
    total_universes = n(),
    failed_universes = sum(is.na(d_value)),
    .groups = "drop"
  ) %>%
  # Wir berechnen die Ausfallquote in Prozent
  mutate(failure_rate_pct = round((failed_universes / total_universes) * 100, 1)) %>%
  # Wir wollen nur die Kombinationen sehen, bei denen Universen fehlgeschlagen sind
  filter(failed_universes > 0) %>%
  arrange(desc(failed_universes), node8_trial_def)

# Output der Tabelle
print(as.data.frame(starvation_check))


# 2. Direkter Vergleich: Warum schlug das Matching so oft fehl?
cat("\n--- failure rate matching ---\n")
matching_deepdive <- results_clean%>%
  filter(node8_trial_def == "matching") %>%
  group_by(node7_restrictions, node6_trial_count) %>%
  summarise(
    total_matching = n(),
    failed_matching = sum(is.na(d_value)),
    .groups = "drop"
  ) %>%
  # Ausfallquote berechnen
  mutate(failure_rate_pct = round((failed_matching / total_matching) * 100, 1))

print(as.data.frame(matching_deepdive))



