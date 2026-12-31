#Sections overview
#1 Check CSV file exists
#2 Read CSV file
#3 Check requested fields exist
#4 Check primary key
#5 Select requested fields and convert to lowercase
#6 Convert requested fields to appropriate data types
#7 Exclude records with missing postcode or coordinates
#8 Check coordinate values, expected to be longitude/latitude WGS84
#9 Create spatial POINT object
#10 Re-project to British National Grid, EPSG:27700
#11 Connect to PostgreSQL
#12 Create schema if necessary
#13 Check if target table already exists
#14 Upload spatial data to PostgreSQL/PostGIS
#15 Add primary-key constraint
#16 Report import results

# ============================================================================
# Import a selected set of fields from a CSV file downloaded
# from the Doogal postcode website, into a PostgreSQL table
# with latitude/longitude used to define a SF POINT object
# ============================================================================

import_csv <- function(
    csv_file,
    db,
    schema,
    table,
    select_fields = c(
      "Postcode",
      "Latitude",
      "Longitude",
      "Population"
    ),
    primary_key = "postcode",
    overwrite = TRUE,
    delimiter = ",",
    encoding = "UTF-8"
) {
  
  # ------------------------------------------------------------------------
  # 1. Check CSV file exists
  # ------------------------------------------------------------------------
  
  if (!file.exists(csv_file)) {
    stop("CSV file not found: ", csv_file)
  }
  
  # ------------------------------------------------------------------------
  # 2. Read CSV file
  #
  # na = identifies values that should be treated as missing.
  # Quoted fields containing commas are handled automatically.
  # ------------------------------------------------------------------------
  
  df <- readr::read_delim(
    file = csv_file,
    delim = delimiter,
    na = c("", "NA", "N/A", "NULL"),
    trim_ws = TRUE,
    locale = readr::locale(encoding = encoding),
    show_col_types = FALSE,
    name_repair = "minimal"
  )
  
  # ------------------------------------------------------------------------
  # 3. Check requested fields exist
  # ------------------------------------------------------------------------
  
  missing_fields <- setdiff(select_fields, names(df))
  
  if (length(missing_fields) > 0) {
    stop(
      "The following requested CSV fields were not found: ",
      paste(missing_fields, collapse = ", ")
    )
  }

  # ------------------------------------------------------------------------
  # 4. Check primary key
  #
  # Resolve primary_key against the ORIGINAL CSV field names.
  # Matching is case-insensitive.
  # ------------------------------------------------------------------------
  
  if (!is.null(primary_key)) {
    
    pk_match <- which(
      tolower(names(df)) == tolower(primary_key)
    )
    
    if (length(pk_match) != 1) {
      stop(
        "Primary key field not found or ambiguous: ",
        primary_key
      )
    }
    
    pk_original <- names(df)[pk_match]
    
    if (!pk_original %in% select_fields) {
      stop(
        "Primary key must be included in select_fields: ",
        pk_original
      )
    }
    
    pk_values <- trimws(as.character(df[[pk_original]]))
    
    if (any(is.na(pk_values) | pk_values == "")) {
      stop(
        "Primary key contains missing or blank values: ",
        pk_original
      )
    }
    
    if (anyDuplicated(pk_values) > 0) {
      stop(
        "Primary key contains duplicate values: ",
        pk_original
      )
    }
  }
  
  # ------------------------------------------------------------------------
  # 5. Select requested fields and convert to lowercase
  # ------------------------------------------------------------------------
  
  df <- df |>
    dplyr::select(dplyr::all_of(select_fields))
  
  names(df) <- tolower(names(df))
  
  # ------------------------------------------------------------------------
  # 6. Convert requested fields to appropriate data types
  # ------------------------------------------------------------------------
  
  # df <- df |>
  #   dplyr::mutate(
  #     postcode = as.character(postcode),
  #     latitude = as.numeric(latitude),
  #     longitude = as.numeric(longitude),
  #     population = as.integer(population)
  #   )
  
  # Convert postcode to character, preserving leading zeros.
  df$postcode <- as.character(df$postcode)
  
  # Convert coordinates to numeric.
  for (field in c("latitude", "longitude")) {
    
    original <- as.character(df[[field]])
    
    converted <- suppressWarnings(
      as.numeric(original)
    )
    
    invalid <- !is.na(original) &
      trimws(original) != "" &
      is.na(converted)
    
    if (any(invalid)) {
      stop(
        "Invalid numeric values detected in field: ",
        field
      )
    }
    
    df[[field]] <- converted
  }
  
  # Convert population if the field was selected.
  # Missing population values are permitted.
  
  if ("population" %in% names(df)) {
    
    original <- as.character(df$population)
    
    converted <- suppressWarnings(
      as.numeric(original)
    )
    
    invalid <- !is.na(original) &
      trimws(original) != "" &
      is.na(converted)
    
    if (any(invalid)) {
      stop("Invalid numeric values detected in population.")
    }
    
    if (any(
      !is.na(converted) &
      (converted != floor(converted) |
       converted > .Machine$integer.max |
       converted < -.Machine$integer.max)
    )) {
      stop("Population contains invalid integer values.")
    }
    
    df$population <- as.integer(converted)
  }
  
  # ------------------------------------------------------------------------
  # 7. Exclude records with missing postcode or coordinates
  # ------------------------------------------------------------------------
  
  n_initial <- nrow(df)
  
  df <- df |>
    dplyr::filter(
      !is.na(postcode),
      trimws(postcode) != "",
      !is.na(latitude),
      !is.na(longitude)
    )
  
  n_excluded <- n_initial - nrow(df)
  
  if (nrow(df) == 0) {
    stop("No valid records remain after excluding missing values.")
  }
  
  # ------------------------------------------------------------------------
  # 8. Check coordinate values
  # Coordinates are expected to be longitude/latitude in WGS84.
  # ------------------------------------------------------------------------
  
  if (any(!is.finite(df$latitude) |
          df$latitude < -90 |
          df$latitude > 90)) {
    stop("Invalid latitude values detected.")
  }
  
  if (any(!is.finite(df$longitude) |
          df$longitude < -180 |
          df$longitude > 180)) {
    stop("Invalid longitude values detected.")
  }
  
  # ------------------------------------------------------------------------
  # 9. Create spatial POINT object
  #
  # X = longitude
  # Y = latitude
  # CRS = EPSG:4326
  # ------------------------------------------------------------------------
  
  df_sf <- sf::st_as_sf(
    df,
    coords = c("longitude", "latitude"),
    crs = 4326,
    remove = TRUE
  )
  
  # ------------------------------------------------------------------------
  # 10. Re-project to British National Grid
  #
  # EPSG:27700 = OSGB 1936 / British National Grid
  # ------------------------------------------------------------------------
  
  df_sf <- sf::st_transform(
    df_sf,
    crs = 27700
  )

  # ------------------------------------------------------------------------
  # 11. Connect to PostgreSQL
  # Sets up PostgreSQL connection using data held in .Renviron 
  # ------------------------------------------------------------------------
  
    con <- DBI::dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("PGHOST"),
    port     = as.integer(Sys.getenv("PGPORT")),
    dbname   = Sys.getenv("PGDATABASE"),
    user     = Sys.getenv("PGUSER"),
    password = Sys.getenv("PGPASSWORD")
  )
  
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  # ------------------------------------------------------------------------
  # 12. Create schema if necessary
  # ------------------------------------------------------------------------
  
  DBI::dbExecute(
    con,
    paste0(
      "CREATE SCHEMA IF NOT EXISTS ",
      as.character(DBI::dbQuoteIdentifier(con, schema))
    )
  )
  
  # ------------------------------------------------------------------------
  # 13. Check if target table already exists
  # ------------------------------------------------------------------------
  
  table_id <- DBI::Id(
    schema = schema,
    table = table
  )
  
  if (DBI::dbExistsTable(con, table_id)) {
    
    if (overwrite) {
      DBI::dbRemoveTable(con, table_id)
    } else {
      stop(
        "Target table already exists: ",
        schema, ".", table
      )
    }
  }
  
  # ------------------------------------------------------------------------
  # 14. Upload spatial data to PostgreSQL/PostGIS
  # st_write() writes the sf geometry as a PostGIS geometry column.
  # ------------------------------------------------------------------------
  
  sf::st_write(
    obj = df_sf,
    dsn = con,
    layer = table_id,
    append = FALSE,
    quiet = TRUE
  )
  
  # --------------------------------------------------------------------------
  # 15. Add primary-key constraint
  # --------------------------------------------------------------------------
  
  if (!is.null(primary_key)) {
    
    pk_name <- tolower(primary_key)
    
    DBI::dbExecute(
      con,
      paste0(
        "ALTER TABLE ",
        DBI::dbQuoteIdentifier(con, schema),
        ".",
        DBI::dbQuoteIdentifier(con, table),
        " ADD CONSTRAINT ",
        DBI::dbQuoteIdentifier(con, paste0(table, "_pkey")),
        " PRIMARY KEY (",
        DBI::dbQuoteIdentifier(con, pk_name),
        ")"
      )
    )
  }
  
  
  # ------------------------------------------------------------------------
  # 16. Report import results
  # ------------------------------------------------------------------------
  message("Spatial CSV import (postcodes) completed successfully.")
  message("Table: ", schema, ".", table)

  
  message("Rows initially read: ", n_initial)
  message("Rows excluded: ", n_excluded)
  
  message("Rows imported: ", nrow(df_sf))
  message("Fields imported: ", paste(names(df), collapse = ", "))
  message("Output SRID: 27700")
  message("Geometry type: POINT")
  
  invisible(df)
}




# ---- Connection test function------------------------------------------------
# When called, checks PostgreSQL connection.
# Returns TRUE on success.
test_connection <- function(db) {
  
  con <- tryCatch(
    
    DBI::dbConnect(
      RPostgres::Postgres(),
      host = db$host,
      port = db$port,
      dbname = db$dbname,
      user = db$user,
      password = db$password
    ),
    
    error = function(e) {
      message(
        "Connection FAILED: ",
        conditionMessage(e)
      )
      NULL
    }
  )
  
  if (is.null(con)) {
    return(invisible(FALSE))
  }
  
  on.exit(DBI::dbDisconnect(con))
  
  ver <- DBI::dbGetQuery(
    con,
    "SELECT version()"
  )[[1]]
  
  message("Connection OK.")
  message("  ", ver)
  
  invisible(TRUE)
}

