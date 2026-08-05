# ==============================================================================
# SAMPLE DESCRIPTION & DATABASE QUERY
# ==============================================================================

db_filepath <- "data/acdc.db" # specify location of the db
conn <- connect_to_db(db_filepath) # establish a connection

argument_list <- list()
argument_list <- add_argument(
  list = argument_list,
  conn = conn,
  variable = "publication_id",
  operator = "greater",
  value = 0
)

columns <- c("task_name", 
             "dataset_id", 
             "subject", 
             "block", 
             "trial", 
             "rt", 
             "accuracy", 
             "n_participants", 
             "mean_age", 
             "percentage_female")

all_true <- "and"

# Daten abfragen
sample_data <- query_db(
  conn = conn,
  arguments = argument_list,
  target_vars = columns,
  target_table = "observation_table",
  argument_relation = all_true
)

# ==============================================================================
# calculations
# ==============================================================================

# 1. age
calc_mean_age <- weighted.mean(sample_data$mean_age, sample_data$n_participants, na.rm = TRUE)
calc_range_age <- range(sample_data$mean_age, na.rm = TRUE)

# 2. correct percentages (everything above 1 is divided by 100)
sample_data$percentage_female_clean <- ifelse(
  sample_data$percentage_female > 1, 
  sample_data$percentage_female / 100, 
  sample_data$percentage_female
)

# 3. percentage female
calc_perc_female <- weighted.mean(sample_data$percentage_female_clean, sample_data$n_participants, na.rm = TRUE)

# ==============================================================================
# Console output
# ==============================================================================

cat("\n======================================================\n")
cat("                  SAMPLE DESCRIPTION                    \n")
cat("======================================================\n")
cat("Weighted Mean Age:       ", round(calc_mean_age, 2), " years\n")
cat("Age Range (Min - Max):   ", calc_range_age[1], "-", calc_range_age[2], " years\n")
cat("Percentage Female:       ", round(calc_perc_female * 100, 2), " %\n")
cat("======================================================\n\n")