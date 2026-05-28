# ==============================================================================
# eagle_eye.R - Eagle Eye (Overview / Minimap) for the main map
# ==============================================================================

#' Create an eagle-eye (overview) leaflet map
#'
#' This renders a small overview map showing the full extent of the study area.
#' The main map's current viewport is shown as a red rectangle.
#'
#' @param config     Map configuration from STATSGIS_CONFIG
#' @param main_zoom  Current zoom level of the main map
#' @param main_center Current center coordinates of the main map
#' @return leaflet widget
create_eagle_eye_map <- function(config = STATSGIS_CONFIG$map,
                                   main_zoom = NULL, main_center = NULL) {
  # Start with a zoomed-out view
  overview_zoom <- max(config$zoom - 4, 3)
  m <- leaflet::leaflet() |>
    leaflet::addTiles(
      urlTemplate = STATSGIS_CONFIG$tile$url,
      attribution = ""
    ) |>
    leaflet::setView(
      lng = ifelse(is.null(main_center$lng), config$center_lng, main_center$lng),
      lat = ifelse(is.null(main_center$lat), config$center_lat, main_center$lat),
      zoom = overview_zoom
    )
  m
}

#' Update the eagle eye map to reflect new main map bounds
#'
#' @param proxy       leafletProxy for the eagle eye map
#' @param main_bounds List with north, south, east, west from main map
#' @param session     Shiny session
update_eagle_eye <- function(proxy, main_bounds) {
  if (is.null(proxy) || is.null(main_bounds)) return()
  proxy |>
    leaflet::clearShapes() |>
    leaflet::addRectangles(
      lng1 = main_bounds$west,
      lat1 = main_bounds$south,
      lng2 = main_bounds$east,
      lat2 = main_bounds$north,
      color = "red",
      weight = 2,
      fill = FALSE,
      opacity = 0.8
    )
}
