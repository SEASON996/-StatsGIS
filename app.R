# ==============================================================================
# app.R - StatsGIS Application Entry Point
# ==============================================================================
# Run this file to start the Shiny application.
#
# Usage:
#   1. Configure database settings in R/utils/config.R
#   2. Run the SQL script in sql/init.sql to set up the database
#   3. Run this file: source("app.R") or click "Run App" in RStudio
# ==============================================================================

# Load global configuration and modules
source("global.R", local = TRUE)

# Launch the Shiny application
shiny::shinyApp(
  ui = statsgis_ui,
  server = statsgis_server
)
