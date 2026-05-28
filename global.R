# ==============================================================================
# global.R - Load packages, source modules, and define globals
# ==============================================================================
# This file is sourced by app.R at startup.

# ---- Required packages ----
library(shiny)
library(leaflet)
library(sf)
library(RPostgres)
library(DBI)
library(spdep)
library(terra)
library(shinyjs)
library(DT)
library(htmltools)

# ---- Source all R modules in dependency order ----
source("R/utils/config.R",       local = TRUE)
source("R/utils/helpers.R",      local = TRUE)
source("R/db/connection.R",      local = TRUE)
source("R/db/user_ops.R",        local = TRUE)
source("R/db/layer_ops.R",       local = TRUE)
source("R/analysis/regression.R", local = TRUE)
source("R/analysis/moran.R",     local = TRUE)
source("R/analysis/kriging.R",   local = TRUE)
source("R/map/map_core.R",       local = TRUE)
source("R/map/eagle_eye.R",      local = TRUE)
source("R/ui/login_modal.R",     local = TRUE)
source("R/ui/layer_panel.R",     local = TRUE)
source("R/ui/analysis_panel.R",  local = TRUE)

# ---- Global app constants ----
APP_NAME    <- STATSGIS_CONFIG$app$name
APP_VERSION <- STATSGIS_CONFIG$app$version
DB_CONFIG   <- STATSGIS_CONFIG$db

# ---- Increase max upload size to 100MB ----
max_mb <- STATSGIS_CONFIG$app$max_upload_mb
options(shiny.maxRequestSize = max_mb * 1024^2)

message(sprintf("[INIT] %s v%s starting up... (max upload: %d MB)", APP_NAME, APP_VERSION, max_mb))
