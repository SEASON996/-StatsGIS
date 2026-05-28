# ==============================================================================
# config.R - Global configuration for StatsGIS
# ==============================================================================
# Edit these values to match your local PostgreSQL + PostGIS setup.

STATSGIS_CONFIG <- list(

  # ---- Database connection ----
  db = list(
    host     = "localhost",
    port     = 5432,
    dbname   = "statsgis",
    user     = "postgres",
    password = "hehaidaxue"
  ),

  # ---- Raster storage directory (for uploaded raster files) ----
  raster_dir = "data/rasters",

  # ---- Application settings ----
  app = list(
    name         = "StatsGIS",
    version      = "1.0.0",
    max_upload_mb = 100,
    default_srid = 4326
  ),

  # ---- Map defaults (centered on Yiyang, Hunan, China) ----
  map = list(
    center_lat  = 28.59,
    center_lng  = 112.33,
    zoom        = 10,
    max_zoom    = 18,
    min_zoom    = 3
  ),

  # ---- Leaflet tile provider ----
  tile = list(
    url   = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
    attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OSM</a>"
  )

)
