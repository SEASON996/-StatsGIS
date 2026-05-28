# ==============================================================================
# helpers.R - Utility functions for StatsGIS
# ==============================================================================

#' Generate a SHA-256 hex hash for password storage
hash_password <- function(password) {
  digest::digest(password, algo = "sha256", serialize = FALSE)
}

#' Validate that a database connection is alive and working
check_db_connection <- function(conn) {
  if (is.null(conn)) return(FALSE)
  tryCatch({
    DBI::dbIsValid(conn)
  }, error = function(e) FALSE)
}

#' Format coordinate values for display
format_coord <- function(x, digits = 5) {
  if (is.na(x)) return("--")
  round(x, digits)
}

#' Build a human-readable layer label for the UI
layer_display_label <- function(layer) {
  type_icon <- ifelse(layer$layer_type == "vector", "[V]", "[R]")
  sprintf("%s %s", type_icon, layer$name)
}

#' Safe PostgreSQL identifier quoting
db_quote_id <- function(x) {
  DBI::dbQuoteIdentifier(DBI::ANSI(), x)
}

#' Safe string quoting
db_quote_str <- function(x) {
  DBI::dbQuoteString(DBI::ANSI(), x)
}

#' Simple helper to read a raster file path relative to the app directory
raster_file_path <- function(raster_path) {
  here::here(raster_path)
}

#' Convert an sf object to GeoJSON list
sf_to_geojson_list <- function(sf_obj) {
  jsonlite::fromJSON(sf::st_as_geojson(sf_obj, precision = 6), simplifyVector = FALSE)
}

#' Build a leaflet color palette from a numeric column
build_palette <- function(values, palette_name = "YlOrRd", reverse = FALSE) {
  if (length(unique(values)) < 2) {
    return(list(
      pal = function(x) rep("#888888", length(x)),
      legend_colors = "#888888",
      legend_labels = as.character(unique(values))
    ))
  }
  pal <- leaflet::colorNumeric(palette = palette_name, domain = values, reverse = reverse)
  list(pal = pal)
}

#' Get the geometry column name from a PostGIS table
get_geom_column <- function(conn, table_name) {
  tryCatch({
    query <- sprintf(
      "SELECT f_geometry_column FROM geometry_columns WHERE f_table_name = '%s' LIMIT 1",
      table_name
    )
    DBI::dbGetQuery(conn, query)$f_geometry_column[1]
  }, error = function(e) "geom")
}

#' Format regression results for display
format_regression_table <- function(coef_matrix) {
  df <- as.data.frame(coef_matrix)
  df$Variable <- rownames(df)
  df <- df[, c("Variable", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
  colnames(df) <- c("Variable", "Estimate", "Std.Error", "t.value", "p.value")
  rownames(df) <- NULL
  df$Estimate <- round(df$Estimate, 6)
  df$Std.Error <- round(df$Std.Error, 6)
  df$t.value <- round(df$t.value, 4)
  df$p.value <- format.pval(df$p.value, digits = 4, eps = 0.0001)
  df
}
