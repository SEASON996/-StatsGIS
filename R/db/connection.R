# ==============================================================================
# connection.R - Database connection management
# ==============================================================================

#' Global connection pool (managed as a reactive value in the Shiny app)
.db_conn <- NULL

#' Connect to PostgreSQL / PostGIS
db_connect <- function(config = STATSGIS_CONFIG$db) {
  tryCatch({
    conn <- DBI::dbConnect(
      RPostgres::Postgres(),
      host     = config$host,
      port     = config$port,
      dbname   = config$dbname,
      user     = config$user,
      password = config$password
    )
    # Verify PostGIS extension is available
    pgis_ok <- tryCatch({
      pgis <- DBI::dbGetQuery(conn, "SELECT postgis_version() AS v")$v
      message(sprintf("[DB] Connected to %s@%s:%s/%s | PostGIS: %s",
                      config$user, config$host, config$port, config$dbname, pgis))
      TRUE
    }, error = function(e) {
      message(sprintf("[DB] Connected (no PostGIS found). Run: CREATE EXTENSION postgis;"))
      FALSE
    })
    conn
  }, error = function(e) {
    message(sprintf("[DB] Connection FAILED: %s", e$message))
    NULL
  })
}

#' Disconnect from database
db_disconnect <- function(conn) {
  if (!is.null(conn) && DBI::dbIsValid(conn)) {
    DBI::dbDisconnect(conn)
    message("[DB] Disconnected from database")
  }
}

#' Test if a connection is valid
db_is_valid <- function(conn) {
  !is.null(conn) && DBI::dbIsValid(conn)
}

#' Execute a query and return results as a data.frame
db_query <- function(conn, sql, params = list()) {
  if (!db_is_valid(conn)) {
    stop("Database connection is not valid")
  }
  DBI::dbGetQuery(conn, sql, params = params)
}

#' Execute a write statement (INSERT / UPDATE / DELETE)
db_execute <- function(conn, sql, params = list()) {
  if (!db_is_valid(conn)) {
    stop("Database connection is not valid")
  }
  DBI::dbExecute(conn, sql, params = params)
}

#' List all spatial tables in the public schema
db_list_spatial_tables <- function(conn) {
  db_query(conn, "
    SELECT f_table_name AS table_name, f_geometry_column AS geom_column,
           type AS geometry_type, srid
    FROM geometry_columns
    WHERE f_table_schema = 'public'
    ORDER BY f_table_name
  ")
}
