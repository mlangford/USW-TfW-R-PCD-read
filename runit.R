# ============================================================================
# run_import.R  -  The script you run. Set up packages and Build functions
# firstOpen GTFS_Conversion_R.Rproj first so
# the working directory is the project root, then Source this file.
# ============================================================================
# Install + load all required packages first (safe on a fresh machine).
# Uses a plain relative path because {here} isn't loaded yet - this works as
# long as the RStudio project (.Rproj) is open, which sets the working dir.
source("setup_packages.R")
source(here::here("functions.R"))  # engine

# Tip: Then run test_connection.R to confirm the database is reachable.
# A validation summary is presented at the end (rows loaded, and
# whether each table's primary key, foreign keys and indexes were created).


import_csv(
  csv_file = "data/wales_postcodes.csv",
  db = "tfw-no",
  schema = "xecute_no_c",
  table = "pcds_all",
  select_fields = c(
    "Postcode",
    "Latitude",
    "Longitude",
    "Population"
  ),
  primary_key = "Postcode",
  overwrite = TRUE
)

