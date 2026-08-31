# ==============================================================================
# Custom Function: run_meta_analysis
# Calculates overall Cohen's dz and task-specific EMMs for a multiverse pipeline
# ==============================================================================
run_meta_analysis <- function(df_clean) {
  
  # 1. unique_subject-Level: RT for PE and control 
  subj_data_temp <- df_clean %>%
    group_by(dataset_id, task_name, unique_subject, Trial_Status) %>%
    summarise(mean_rt = mean(rt, na.rm = TRUE), .groups = "drop") %>%
    # TODO: Adapt to also work with mean_acc and also write out the number of trials
    pivot_wider(names_from = Trial_Status, values_from = mean_rt)
  
  # NAs in case of too strict filters
  if (!"post_error" %in% names(subj_data_temp)) subj_data_temp$post_error <- NA_real_
  if (!"control" %in% names(subj_data_temp)) subj_data_temp$control <- NA_real_
  
  # filter and calculate difference score 
  subj_data <- subj_data_temp %>%
    filter(!is.na(post_error) & !is.na(control)) %>%
    mutate(diff = post_error - control)
  
  # 2. Dataset-Level: Cohen's dz per study
  study_data <- subj_data %>%
    group_by(dataset_id, task_name) %>%
    summarise(
      n_subj = n(),
      mean_diff = mean(diff, na.rm = TRUE),
      sd_diff = sd(diff, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # for dz min. 2 subjects and a Variance > 0
    filter(n_subj >= 2, sd_diff > 0) %>% 
    mutate(
      yi_dz = mean_diff / sd_diff,
      vi_dz = (1 / n_subj) + ((yi_dz^2) / (2 * n_subj)) # Variance-formula for dz
    )
  
  # 3. PRIMARY ANALYSIS: Overall Meta-Analysis (Random-Effects)
  if(nrow(study_data) > 1) {
    meta_overall <- tryCatch({
      # TODO: Might have to include random intercept here for publication level. Think that is in prereg somewhere
      rma(yi = yi_dz, vi = vi_dz, data = study_data, method = "REML")
    }, error = function(e) NULL)
    
    if(!is.null(meta_overall)){
      d_value <- as.numeric(meta_overall$b)
      ci_low  <- as.numeric(meta_overall$ci.lb)
      ci_high <- as.numeric(meta_overall$ci.ub)
    } else {
      d_value <- NA; ci_low <- NA; ci_high <- NA
    }
  } else {
    d_value <- NA; ci_low <- NA; ci_high <- NA
  }
  
  # 4. EXPLORATORY ANALYSIS: Meta-Regression by Task Type
  # "-1" for disregarding the intercept and extracting the EMMs directly 
  if(length(unique(study_data$task_name)) > 1) {
    
    # tryCatch for less crashes in case a pipeline hits a "datahole" 
    meta_mod <- tryCatch({
      rma(yi = yi_dz, vi = vi_dz, mods = ~ task_name - 1, data = study_data, method = "REML")
    }, error = function(e) NULL)
    
    if(!is.null(meta_mod)) {
      emm_flanker <- if("task_nameflanker" %in% rownames(meta_mod$b)) as.numeric(meta_mod$b["task_nameflanker", ]) else NA
      emm_simon   <- if("task_namesimon" %in% rownames(meta_mod$b)) as.numeric(meta_mod$b["task_namesimon", ]) else NA
      emm_stroop  <- if("task_namestroop" %in% rownames(meta_mod$b)) as.numeric(meta_mod$b["task_namestroop", ]) else NA
      qm_pvalue   <- meta_mod$QMp
    } else {
      emm_flanker <- NA; emm_simon <- NA; emm_stroop <- NA; qm_pvalue <- NA
    }
  } else {
    emm_flanker <- NA; emm_simon <- NA; emm_stroop <- NA; qm_pvalue <- NA
  }
  
  # 5. Return values 
  return(list(
    d_value = d_value,
    ci_low = ci_low,
    ci_high = ci_high,
    emm_flanker = emm_flanker,
    emm_simon = emm_simon,
    emm_stroop = emm_stroop,
    qm_pvalue = qm_pvalue
  ))
}