# ==============================================================================
# Custom Function: hajcak_matching2
# applies matching approach to data
# ==============================================================================
hajcak_matching2 <- function(data) {
  
  # 1. Create (or overwrite) an empty column for the trial status
  data$Trial_Status <- NA_character_
  
  # Temporarily store the results in a list
  results_list <- list()
  subjects <- unique(data$unique_subject)
  
  for (subj in subjects) {
    subj_data <- data[data$unique_subject == subj, ]
    
  
  # Single block for all datasets that do no report blocks  
    if (all(is.na(subj_data$block))) {
      subj_data$block <- "single_block"
      
    } else if (any(is.na(subj_data$block))) {
      subj_data$block[is.na(subj_data$block)] <- "corrupted_trial_error"
    }
    
    # Find the indices of error trials
    error_indices <- which(subj_data$accuracy == 0)
    
    # A list to keep track of already used correct trials
    used_matches <- c() 
    
    for (e_idx in error_indices) {
      
      # --- CHECK 1: E+1 Block boundary AND Node 7 Eligibility ---
      # Is this E+1 trial allowed according to our Node 7 sequence rules?
      # FIX: Added isTRUE() to safely catch any NA values created by lag()!
      if (e_idx < nrow(subj_data) && 
          isTRUE(subj_data$block[e_idx] == subj_data$block[e_idx + 1]) &&
          isTRUE(subj_data$elig_e1[e_idx + 1])) {
        
        current_pe <- e_idx + 1
      } else {
        # TODO: Is this really necessary? I think matching across block boundaries should be okay, no?
        next # Skip if it crosses a block boundary, is forbidden, or is NA!
      }
      
      error_rt <- subj_data$rt[e_idx]
      
      ## Find Candidates (C): Correct, NOT the PE trial, NOT already used, IN THE SAME block
      # TODO: Must candidates be correct? Even in the "no restrictions" node. Might want to think about this
      candidate_indices <- which(subj_data$accuracy == 1 & 
                                   seq_len(nrow(subj_data)) != current_pe &
                                   !(seq_len(nrow(subj_data)) %in% used_matches) &
                                   subj_data$block == subj_data$block[e_idx])
      
      # NEW: Early-Exit Safety Check!
      if (length(candidate_indices) == 0) {
        next # No candidates found? Skip directly to the next error!
      }
      
      # --- CHECK 2: C+1 Block boundary AND Node 7 Eligibility ---
      valid_mask <- sapply(candidate_indices, function(c_idx) { 
        c_plus_1 <- c_idx + 1
        # FIX: Added isTRUE() here as well to safely handle NA values
        if (c_plus_1 <= nrow(subj_data) && 
            isTRUE(subj_data$block[c_idx] == subj_data$block[c_plus_1]) &&
            isTRUE(subj_data$elig_classic[c_plus_1])) {
          return(TRUE)
        } else {
          return(FALSE)
        }
      })
      
      # Filter the candidate list down to valid candidates only
      candidate_indices <- candidate_indices[valid_mask]
      
      
      # If there are valid candidates left, proceed with the matching
      if (length(candidate_indices) > 0) {
        
        # Find the minimum RT difference
        rt_diffs <- abs(subj_data$rt[candidate_indices] - error_rt)
        best_match_idx <- candidate_indices[which.min(rt_diffs)]
        
        # Mark the trials! (C+1 block check was already handled during filtering above)
        subj_data$Trial_Status[current_pe] <- "post_error"
        subj_data$Trial_Status[best_match_idx + 1] <- "control"
        
        # Add this trial to the blacklist so it can't be used again
        used_matches <- c(used_matches, best_match_idx)
      }
    }
    
    # Append the subject's data to the results list
    results_list[[length(results_list) + 1]] <- subj_data
  }
  
  # row-bind all subjects back together into a single dataframe
  final_data <- do.call(rbind, results_list)
  return(final_data)
}