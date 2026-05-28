# ==============================================================================
# map_core.R - Core map rendering and interaction helpers
# ==============================================================================

#' Create the base leaflet map with default tiles
create_base_map <- function(config = STATSGIS_CONFIG$map,
                              tile_config = STATSGIS_CONFIG$tile) {
  leaflet::leaflet() |>
    leaflet::addTiles(
      urlTemplate = tile_config$url,
      attribution = tile_config$attribution,
      group = "OpenStreetMap"
    ) |>
    leaflet::addProviderTiles(
      "Esri.WorldImagery",
      group = "Satellite"
    ) |>
    leaflet::setView(
      lng = config$center_lng,
      lat = config$center_lat,
      zoom = config$zoom
    ) |>
    leaflet::addLayersControl(
      baseGroups = c("OpenStreetMap", "Satellite"),
      options = leaflet::layersControlOptions(collapsed = TRUE)
    ) |>
    leaflet::addScaleBar(
      position = "bottomleft",
      options = leaflet::scaleBarOptions(imperial = FALSE)
    )
}

#' Add a vector layer to the leaflet map
#'
#' Supports Polygons, Lines, and Points.
#' Uses the layer's style from the database if available.
add_vector_layer <- function(map, sf_data, layer_name, style = list(),
                               group = NULL) {
  if (is.null(group)) group <- layer_name
  geom_types <- unique(sf::st_geometry_type(sf_data))
  # Default style
  fill_color   <- if (!is.null(style$fillColor)) style$fillColor else "#3388ff"
  fill_opacity <- if (!is.null(style$fillOpacity)) style$fillOpacity else 0.4
  color        <- if (!is.null(style$color)) style$color else "#333333"
  weight       <- if (!is.null(style$weight)) style$weight else 2
  opacity      <- if (!is.null(style$opacity)) style$opacity else 0.8
  radius       <- if (!is.null(style$radius)) style$radius else 6

  for (gtype in geom_types) {
    gtype <- as.character(gtype)
    if (gtype %in% c("POLYGON", "MULTIPOLYGON")) {
      map <- map |>
        leaflet::addPolygons(
          data      = sf_data,
          group     = group,
          fillColor = fill_color,
          fillOpacity = fill_opacity,
          color     = color,
          weight    = weight,
          opacity   = opacity,
          label     = ~as.character(rownames(sf_data)),
          labelOptions = leaflet::labelOptions(
            style = list("font-weight" = "normal", padding = "3px 8px"),
            textsize = "12px",
            direction = "auto"
          ),
          highlightOptions = leaflet::highlightOptions(
            weight = weight + 2,
            color = "#FF0000",
            fillOpacity = 0.5,
            bringToFront = TRUE
          )
        )
    } else if (gtype %in% c("LINE", "MULTILINESTRING")) {
      map <- map |>
        leaflet::addPolylines(
          data    = sf_data,
          group   = group,
          color   = color,
          weight  = weight,
          opacity = opacity,
          label   = ~as.character(rownames(sf_data)),
          labelOptions = leaflet::labelOptions(
            style = list("font-weight" = "normal", padding = "3px 8px"),
            textsize = "12px",
            direction = "auto"
          ),
          highlightOptions = leaflet::highlightOptions(
            weight = weight + 2,
            color = "#FF0000",
            bringToFront = TRUE
          )
        )
    } else if (gtype %in% c("POINT", "MULTIPOINT")) {
      map <- map |>
        leaflet::addCircleMarkers(
          data       = sf_data,
          group      = group,
          radius     = radius,
          fillColor  = fill_color,
          fillOpacity = fill_opacity,
          color      = color,
          weight     = 1,
          opacity    = opacity,
          label      = ~as.character(rownames(sf_data)),
          labelOptions = leaflet::labelOptions(
            style = list("font-weight" = "normal", padding = "3px 8px"),
            textsize = "12px",
            direction = "auto"
          ),
          highlightOptions = leaflet::highlightOptions(
            weight = 2,
            color = "#FF0000",
            bringToFront = TRUE
          )
        )
    }
  }
  map
}

#' Add a raster layer to the leaflet map
add_raster_layer <- function(map, raster_path, layer_name,
                               colors = "Spectral", group = NULL) {
  if (is.null(group)) group <- layer_name
  tryCatch({
    rast_data <- terra::rast(raster_path)
    # Convert to RasterLayer for leaflet
    rast_avg <- terra::mean(rast_data, na.rm = TRUE)
    map <- map |>
      leaflet::addRasterImage(
        rast_avg,
        colors = colors,
        opacity = 0.7,
        project = TRUE,
        group = group
      )
    map
  }, error = function(e) {
    message(sprintf("[MAP] Failed to add raster '%s': %s", layer_name, e$message))
    map
  })
}

#' Add a choropleth layer (thematic map with color palette)
add_choropleth_layer <- function(map, sf_data, value_column, layer_name,
                                   palette_name = "YlOrRd", digits = 2,
                                   group = NULL) {
  if (is.null(group)) group <- layer_name
  values <- sf_data[[value_column]]
  pal <- leaflet::colorNumeric(palette_name, domain = values, reverse = FALSE)
  labels <- sprintf("<strong>%s</strong><br>%s: %s",
                    sf_data[[1]], value_column, round(values, digits)) |>
    lapply(htmltools::HTML)
  map <- map |>
    leaflet::addPolygons(
      data = sf_data,
      group = group,
      fillColor = ~pal(values),
      fillOpacity = 0.7,
      color = "#333333",
      weight = 1.5,
      label = labels,
      labelOptions = leaflet::labelOptions(
        style = list("font-weight" = "normal", padding = "3px 8px"),
        textsize = "12px",
        direction = "auto"
      ),
      highlightOptions = leaflet::highlightOptions(
        weight = 3,
        color = "#FF0000",
        fillOpacity = 0.8,
        bringToFront = TRUE
      )
    ) |>
    leaflet::addLegend(
      position = "bottomright",
      pal = pal,
      values = values,
      title = value_column,
      opacity = 0.7,
      group = group
    )
  map
}
