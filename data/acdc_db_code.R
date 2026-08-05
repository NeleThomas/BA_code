install.packages("acdcquery") # for the latest stable CRAN releasex
install.packages("devtools", dependencies = TRUE)
devtools::install_github("SLesche/acdc-query") # for the latest version

setwd("/Users/nicolethomas/Desktop/Bachelorarbeit/BA_data")

library(acdcquery)
# download the latest version of the database and connect to that
db_file <- "/Users/nicolethomas/Desktop/Bachelorarbeit/BA_data/acdc.db"
conn <- connect_to_db(db_file)

#db_file <- "path/to/db"
#conn <- connect_to_db(db_file)

arguments <- list() 
arguments <- add_argument(
  list = arguments,
  conn = conn,
  variable = "dataset_id",
  operator = "equal",
  values = 30
)

arguments <- add_argument(
  list = arguments,
  conn = conn,
  variable = "task_name",
  operator = "equal",
  values = c("stroop", "flanker")
)

requested_vars <- c("rt", "accuracy", "n_participants", "dataset_id", "default")

df <- query_db(conn, arguments, requested_vars)
