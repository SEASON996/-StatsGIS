# ==============================================================================
# layer_ops.R - Layer (spatial data) management
# ==============================================================================

#' Get all layers accessible to a user (public + owned)
layer_list <- function(conn, user_id = NULL) {
  if (is.null(user_id)) {
    db_query(conn, "
      SELECT id, name, description, layer_type, geometry_type, source,
             db_table_name, raster_path, srid, owner_id, style, is_public,
             created_at, updated_at
      FROM layers
      WHERE is_active = TRUE AND is_public = TRUE
      ORDER BY layer_type, name")
  } else {
    db_query(conn, "
      SELECT id, name, description, layer_type, geometry_type, source,
             db_table_name, raster_path, srid, owner_id, style, is_public,
             created_at, updated_at
      FROM layers
      WHERE is_active = TRUE AND (is_public = TRUE OR owner_id = $1)
      ORDER BY layer_type, name", list(user_id))
  }
}

#' Get a single layer by ID
layer_get <- function(conn, layer_id) {
  result <- db_query(conn, "
    SELECT id, name, description, layer_type, geometry_type, source,
           db_table_name, raster_path, srid, owner_id, style, is_public,
           created_at, updated_at
    FROM layers WHERE id = $1", list(layer_id))
  if (nrow(result) == 1) as.list(result[1, ]) else NULL
}

#' Register a new layer (metadata only -- the spatial table should already exist)
layer_create <- function(conn, name, layer_type, geometry_type = "Unknown",
                         db_table_name = "", raster_path = "",
                         srid = 4326, owner_id = NULL, description = "",
                         source = "", is_public = FALSE, style = "{}") {
  # Validate inputs
  if (layer_type == "vector" && nchar(db_table_name) == 0) {
    return(list(success = FALSE, message = "Vector layer requires a db_table_name"))
  }
  tryCatch({
    result <- DBI::dbGetQuery(conn, "
      INSERT INTO layers (name, description, layer_type, geometry_type, source,
                          db_table_name, raster_path, srid, owner_id, is_public, style)
      VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11::jsonb)
      RETURNING id",
      list(name, description, layer_type, geometry_type, source,
           if (nchar(db_table_name) > 0) db_table_name else NA,
           if (nchar(raster_path) > 0) raster_path else NA,
           srid, owner_id, is_public, style))
    layer_id <- result$id[1]
    message(sprintf("[LAYER] Created layer '%s' (id=%d, type=%s)", name, layer_id, layer_type))
    list(success = TRUE, layer_id = layer_id)
  }, error = function(e) {
    message(sprintf("[LAYER] Failed to create layer '%s': %s", name, e$message))
    list(success = FALSE, message = e$message)
  })
}

#' Deactivate (soft-delete) a layer
layer_delete <- function(conn, layer_id, user_id) {
  layer <- layer_get(conn, layer_id)
  if (is.null(layer)) {
    return(list(success = FALSE, message = "Layer not found"))
  }
  if (layer$owner_id != user_id) {
    return(list(success = FALSE, message = "Not authorized to delete this layer"))
  }
  db_execute(conn, "UPDATE layers SET is_active = FALSE WHERE id = $1", list(layer_id))
  message(sprintf("[LAYER] Deactivated layer id=%d", layer_id))
  list(success = TRUE)
}

#' Update layer style
layer_update_style <- function(conn, layer_id, user_id, style_json) {
  layer <- layer_get(conn, layer_id)
  if (is.null(layer)) return(list(success = FALSE, message = "Layer not found"))
  if (layer$owner_id != user_id) {
    return(list(success = FALSE, message = "Not authorized"))
  }
  db_execute(conn,
    "UPDATE layers SET style = $1::jsonb, updated_at = CURRENT_TIMESTAMP WHERE id = $2",
    list(style_json, layer_id))
  list(success = TRUE)
}

#' Read a vector layer from PostGIS as an sf object
layer_read_sf <- function(conn, db_table_name) {
  geom_col <- get_geom_column(conn, db_table_name)
  query <- sprintf('SELECT *, "%s" FROM "%s"', geom_col, db_table_name)
  sf::st_read(conn, query = query, quiet = TRUE)
}

#' Read a raster layer from file
layer_read_raster <- function(raster_path) {
  terra::rast(raster_path)
}

#' Import a shapefile / GeoJSON into PostGIS and register as a layer
layer_import_file <- function(conn, file_path, layer_name, owner_id,
                              srid = 4326, is_public = FALSE) {
  tryCatch({
    # Read the file with sf
    sf_data <- sf::st_read(file_path, quiet = TRUE)
    if (nrow(sf_data) == 0) {
      return(list(success = FALSE, message = "File contains no features"))
    }
    # Transform to target SRID if needed
    if (sf::st_crs(sf_data)$input != sf::st_crs(srid)$input) {
      sf_data <- sf::st_transform(sf_data, srid)
    }
    # Generate a safe table name
    safe_name <- paste0("layer_", gsub("[^a-zA-Z0-9]", "_", tolower(layer_name)))
    table_name <- safe_name
    # Write to PostGIS
    sf::st_write(sf_data, conn, table_name,
                 row.names = FALSE, append = FALSE, quiet = TRUE)
    message(sprintf("[LAYER] Imported %d features to table '%s'", nrow(sf_data), table_name))
    # Register in layers table
    geom_types <- unique(sf::st_geometry_type(sf_data))
    layer_create(conn,
      name = layer_name,
      layer_type = "vector",
      geometry_type = paste(geom_types, collapse = ", "),
      db_table_name = table_name,
      srid = srid,
      owner_id = owner_id,
      source = file_path,
      is_public = is_public)
    list(success = TRUE, features = nrow(sf_data), table_name = table_name)
  }, error = function(e) {
    message(sprintf("[LAYER] Import failed: %s", e$message))
    list(success = FALSE, message = e$message)
  })
}
