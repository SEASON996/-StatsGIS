# ==============================================================================
# layer_panel.R - Layer management UI component
# ==============================================================================
# Note: This is a plain UI builder (not a Shiny module),
# so input IDs are global and must be unique.

#' Build the layer management sidebar panel
layer_panel_ui <- function() {
  shiny::div(
    class = "layer-panel",
    shiny::h4("Layers", style = "margin-top: 0;"),
    shiny::actionButton("add_layer_btn", "+ Add Layer",
                        class = "btn-sm btn-success",
                        style = "width: 100%; margin-bottom: 8px;"),
    shiny::div(
      id = "layer_list",
      shiny::uiOutput("layer_items")
    ),
    shiny::br(),
    shiny::h5("Import Data"),
    shiny::fileInput("file_upload", NULL,
                     buttonLabel = "Browse",
                     placeholder = ".zip (shp) / .geojson / .gpkg / .tif",
                     accept = c(".zip", ".shp", ".geojson", ".json", ".gpkg", ".tif", ".tiff"),
                     width = "100%"),
    shiny::helpText("For shapefiles, upload a .zip containing .shp+.dbf+.shx+.prj"),
    shiny::textInput("import_name", NULL,
                     placeholder = "Layer name (optional)",
                     width = "100%"),
    shiny::actionButton("import_btn", "Import",
                        class = "btn-sm btn-info",
                        style = "width: 100%;"),
    shiny::br(), shiny::br(),
    shiny::uiOutput("import_status")
  )
}
