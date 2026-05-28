# ==============================================================================
# ui.R - Main Shiny UI definition
# ==============================================================================

statsgis_ui <- shiny::fluidPage(

  # ---- Global styles ----
  shiny::tags$head(
    shiny::includeCSS("inst/www/styles.css"),
    shiny::tags$style(shiny::HTML("
      body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; }
      .leaflet-container { background: #f0f0f0; }
    "))
  ),
  shinyjs::useShinyjs(),

  # ==========================================================================
  # MAIN LAYOUT
  # ==========================================================================
  shiny::div(
    class = "app-container",

    # ---- Top Header Bar ----
    shiny::div(
      class = "header-bar",
      shiny::div(
        class = "header-left",
        shiny::h3("StatsGIS", style = "margin: 0; display: inline-block;"),
        shiny::span("  Statistical WebGIS", style = "color: #888; font-size: 14px;")
      ),
      shiny::div(
        class = "header-right",
        shiny::uiOutput("user_info_ui"),
        shiny::actionLink("logout_link", "Logout",
                          style = "margin-left: 15px; display: none;")
      )
    ),

    # ---- Main Content Area ----
    shiny::div(
      class = "main-content",
      style = "display: flex; height: calc(100vh - 50px);",

      # -- Left Sidebar (Layer Management) --
      shiny::div(
        class = "sidebar-left",
        style = "width: 280px; min-width: 280px; background: #f8f9fa; border-right: 1px solid #dee2e6; overflow-y: auto; padding: 12px;",
        shiny::div(
          shiny::uiOutput("sidebar_content")
        )
      ),

      # -- Center: Map + Bottom Bar --
      shiny::div(
        class = "map-area",
        style = "flex: 1; display: flex; flex-direction: column; position: relative;",

        # Main map
        shiny::div(
          style = "flex: 1; position: relative;",
          leaflet::leafletOutput("main_map", height = "100%", width = "100%"),

          # Eagle eye (bottom-right corner of the map)
          shiny::absolutePanel(
            id = "eagle_eye_panel",
            bottom = 60, right = 10,
            width = "180px", height = "140px",
            style = "z-index: 1000; border: 2px solid #666; border-radius: 4px; overflow: hidden; box-shadow: 0 1px 5px rgba(0,0,0,0.3); background: white;",
            leaflet::leafletOutput("eagle_eye_map", height = "100%", width = "100%")
          )
        ),

        # Bottom coordinate bar
        shiny::div(
          class = "coord-bar",
          style = "height: 32px; background: #f8f9fa; border-top: 1px solid #dee2e6; display: flex; align-items: center; padding: 0 15px; font-size: 12px; color: #666;",
          shiny::uiOutput("coord_display")
        )
      ),

      # -- Right Sidebar (Analysis Panel) --
      shiny::div(
        class = "sidebar-right",
        style = "width: 320px; min-width: 320px; background: #f8f9fa; border-left: 1px solid #dee2e6; overflow-y: auto; padding: 12px;",
        analysis_panel_ui()
      )
    )
  )
)
