# 01-raw-data ---------------------------------------------------------------
# Path to raw data folder
path_raw_data_folder <- here("01-raw-data")


# 02-codes ------------------------------------------------------------------
# Path to codes folder
path_codes_folder <- here("02-codes")

# Path to utils folder
path_codes_utils_folder <- here(path_codes_folder, "utils")

# Path to function-R folder
path_codes_functions_R_folder <- here(path_codes_folder, "functions-R")

# Path to data creation folder
path_codes_data_creation_folder <- here(path_codes_folder, "01-data-creation")


# 03-processed-data ---------------------------------------------------------
# Path to processed data folder
path_processed_data_folder <- here("03-processed-data")

# Path to processed data folder
path_processed_data_main_data_folder <-
  here(path_processed_data_folder, "main-data")

# Path to LP results
path_processed_data_LP_lin_folder <-
  here(path_processed_data_folder, "lp-lin")

path_processed_data_LP_nl_folder <-
here(path_processed_data_folder, "lp-nl")  

# 04-output -----------------------------------------------------------------
# Path to output folder
path_output_folder <- here("04-output")

# Path to graphs folder
path_output_graphs_folder <- here(path_output_folder, "graphs")

# Paths to country descriptive graph folder
path_output_graphs_description_data_level_folder <-
  here(path_output_graphs_folder, "description-graphs-level")

# Paths to country descriptive graph folder
path_output_graphs_description_data_log_diff_folder <-
  here(path_output_graphs_folder, "description-graphs-log-diff")

path_output_graphs_lp_lin_country_folder <-
  here(path_output_graphs_folder, "lp-lin-country")

path_output_graphs_lp_nl_country_folder <-
  here(path_output_graphs_folder, "lp-nl-country")

# Path to Robject folder
path_output_Robject_folder <-
  here(path_output_folder, "Robject")
