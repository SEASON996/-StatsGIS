# ==============================================================================
# analysis_panel.R - Spatial Analysis UI components
# ==============================================================================
# Note: This is a plain UI builder (not a Shiny module),
# so input IDs are global and must be unique.

#' Build the analysis sidebar panel
analysis_panel_ui <- function() {
  shiny::div(
    class = "analysis-panel",
    shiny::h4("Spatial Analysis", style = "margin-top: 0;"),
    shiny::selectInput("analysis_type", "Analysis Type",
                       choices = c(
                         "Regression" = "regression",
                         "Moran's I (coming soon)" = "moran",
                         "Kriging (coming soon)" = "kriging"
                       ),
                       width = "100%"),
    shiny::hr(),
    shiny::uiOutput("analysis_layer_selector"),
    shiny::br(),
    shiny::uiOutput("analysis_variable_selectors"),
    shiny::br(),
    shiny::checkboxInput("run_spatial", "Run spatial models (SLM/SEM)", value = TRUE),
    shiny::br(),
    shiny::actionButton("run_analysis", "Run Analysis",
                        class = "btn-primary",
                        style = "width: 100%;"),
    shiny::br(), shiny::br(),
    shiny::uiOutput("analysis_results")
  )
}
