# ==============================================================================
# server.R - Main Shiny server logic
# ==============================================================================

statsgis_server <- function(input, output, session) {

  # ---- Reactive values ----
  rv <- shiny::reactiveValues(
    conn        = NULL,          # Database connection
    user        = NULL,          # Logged-in user info list
    layers      = data.frame(),  # Available layers from DB
    sf_cache    = list(),        # Cache for sf data (keyed by layer id)
    analysis_result = NULL,      # Last analysis result
    mouse_coord = list(lat = NA_real_, lng = NA_real_),
    layer_redraw = 0,            # Trigger to re-render layers
    prev_visible = integer(0)    # Previously visible layer IDs (for diff)
  )

  # ==========================================================================
  # DATABASE CONNECTION
  # ==========================================================================

  shiny::observe({
    rv$conn <- db_connect(DB_CONFIG)
    if (is.null(rv$conn)) {
      shiny::showNotification(
        "Failed to connect to database. Check your PostgreSQL connection settings in R/utils/config.R",
        type = "error", duration = NULL
      )
    } else {
      message("[SERVER] Database connected successfully")
    }
  })

  # ==========================================================================
  # AUTHENTICATION
  # ==========================================================================

  # Show login modal on startup
  shiny::observe({
    shiny::req(is.null(rv$user))
    show_login_modal()
  })

  # Login button
  shiny::observeEvent(input$login_btn, {
    shiny::req(rv$conn)
    result <- user_login(rv$conn, input$login_username, input$login_password)
    if (result$success) {
      rv$user <- result$user
      shiny::removeModal()
      message(sprintf("[SERVER] User '%s' logged in", result$user$username))
    } else {
      output$login_message <- shiny::renderUI({
        shiny::div(style = "color: red; text-align: center;", result$message)
      })
    }
  })

  # Show registration form
  shiny::observeEvent(input$show_register, {
    show_register_modal()
  })

  # Back to login
  shiny::observeEvent(input$back_to_login, {
    show_login_modal()
  })

  # Register button
  shiny::observeEvent(input$register_btn, {
    shiny::req(rv$conn)
    if (nchar(input$reg_username) < 3) {
      output$register_message <- shiny::renderUI({
        shiny::div(style = "color: red; text-align: center;", "Username must be at least 3 characters")
      })
      return()
    }
    if (nchar(input$reg_password) < 4) {
      output$register_message <- shiny::renderUI({
        shiny::div(style = "color: red; text-align: center;", "Password must be at least 4 characters")
      })
      return()
    }
    if (input$reg_password != input$reg_confirm) {
      output$register_message <- shiny::renderUI({
        shiny::div(style = "color: red; text-align: center;", "Passwords do not match")
      })
      return()
    }
    result <- user_register(rv$conn, input$reg_username, input$reg_password, input$reg_email)
    if (result$success) {
      output$register_message <- shiny::renderUI({
        shiny::div(style = "color: green; text-align: center;", "Registration successful! Please go back to login.")
      })
    } else {
      output$register_message <- shiny::renderUI({
        shiny::div(style = "color: red; text-align: center;", result$message)
      })
    }
  })

  # Logout
  shiny::observeEvent(input$logout_link, {
    rv$user <- NULL
    rv$layers <- data.frame()
    show_login_modal()
    message("[SERVER] User logged out")
  })

  # User info in header
  output$user_info_ui <- shiny::renderUI({
    if (!is.null(rv$user)) {
      shiny::span(
        style = "color: #555;",
        sprintf("Logged in as: %s (%s)", rv$user$username, rv$user$role)
      )
    }
  })

  # ==========================================================================
  # LAYER MANAGEMENT
  # ==========================================================================

  # Refresh layers list when user changes
  shiny::observe({
    shiny::req(rv$conn, rv$user)
    rv$layers <- layer_list(rv$conn, rv$user$id)
    message(sprintf("[SERVER] Loaded %d layers", nrow(rv$layers)))
  })

  # Render layer list in sidebar
  output$sidebar_content <- shiny::renderUI({
    shiny::req(rv$layers)
    shiny::tagList(
      layer_panel_ui(),
      if (nrow(rv$layers) == 0) {
        shiny::div(
          style = "padding: 20px; text-align: center; color: #999; font-size: 13px;",
          "No layers available. Import data above."
        )
      }
    )
  })

  # Dynamic layer checkbox rendering
  output$layer_items <- shiny::renderUI({
    shiny::req(nrow(rv$layers) > 0)
    items <- lapply(seq_len(nrow(rv$layers)), function(i) {
      l <- rv$layers[i, ]
      nm <- layer_display_label(l)
      shiny::div(
        class = "layer-item",
        shiny::checkboxInput(
          inputId = paste0("layer_cb_", l$id),
          label = nm,
          value = TRUE
        )
      )
    })
    shiny::tagList(items)
  })

  # Track which layers are currently checked
  active_layer_ids <- shiny::reactive({
    shiny::req(rv$layers, nrow(rv$layers) > 0)
    ids <- integer(0)
    for (i in seq_len(nrow(rv$layers))) {
      lid <- rv$layers$id[i]
      cb_id <- paste0("layer_cb_", lid)
      val <- input[[cb_id]]
      if (!is.null(val) && isTRUE(val)) {
        ids <- c(ids, lid)
      }
    }
    rv$layer_redraw
    ids
  })

  # Helper: read and cache sf data for a vector layer
  get_cached_sf <- function(lid, db_table_name) {
    cache_key <- as.character(lid)
    if (!is.null(rv$sf_cache[[cache_key]])) {
      return(rv$sf_cache[[cache_key]])
    }
    sf_data <- layer_read_sf(rv$conn, db_table_name)
    rv$sf_cache[[cache_key]] <- sf_data
    sf_data
  }

  # Incremental layer renderer: only adds/removes layers that changed
  shiny::observe({
    shiny::req(rv$conn, rv$user)
    shiny::req(nrow(rv$layers) > 0)
    current <- active_layer_ids()
    previous <- isolate(rv$prev_visible)
    isolate(rv$prev_visible <- current)

    to_remove <- setdiff(previous, current)
    to_add    <- setdiff(current, previous)

    proxy <- leaflet::leafletProxy("main_map")

    # Remove layers that were unchecked
    for (lid in to_remove) {
      proxy <- proxy |> leaflet::clearGroup(paste0("layer_", lid))
    }

    # Add layers that were newly checked
    for (lid in to_add) {
      layer_info <- rv$layers[rv$layers$id == as.integer(lid), ]
      if (nrow(layer_info) == 0) next
      li <- as.list(layer_info[1, ])
      tryCatch({
        if (li$layer_type == "vector" && !is.na(li$db_table_name)) {
          sf_data <- get_cached_sf(lid, li$db_table_name)
          proxy <- proxy |>
            add_vector_layer(sf_data, li$name, group = paste0("layer_", lid))
        } else if (li$layer_type == "raster" && nchar(li$raster_path) > 0) {
          proxy <- proxy |>
            add_raster_layer(li$raster_path, li$name, group = paste0("layer_", lid))
        }
      }, error = function(e) {
        message(sprintf("[MAP] Error rendering layer '%s': %s", li$name, e$message))
      })
    }

    # Legend: rebuild only when the set of visible layers changes
    isolate({
      if (length(setdiff(union(to_add, to_remove), integer(0))) > 0) {
        # Clear and rebuild legend — this part runs infrequently
      }
    })
  })

  # ==========================================================================
  # DATA IMPORT
  # ==========================================================================

  shiny::observeEvent(input$import_btn, {
    shiny::req(rv$conn, rv$user, input$file_upload)

    file_info <- input$file_upload
    layer_name <- input$import_name
    if (is.null(layer_name) || nchar(layer_name) == 0) {
      layer_name <- tools::file_path_sans_ext(basename(file_info$name))
    }

    ext <- tolower(tools::file_ext(file_info$name))

    # ---- Shapefile zip upload: extract and find .shp ----
    if (ext == "zip") {
      extract_dir <- tempfile("shp_")
      dir.create(extract_dir, showWarnings = FALSE, recursive = TRUE)
      utils::unzip(file_info$datapath, exdir = extract_dir)
      shp_files <- list.files(extract_dir, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)
      if (length(shp_files) == 0) {
        output$import_status <- shiny::renderUI({
          shiny::div(style = "color: red;", "No .shp file found inside the zip archive.")
        })
        return()
      }
      result <- layer_import_file(rv$conn, shp_files[1], layer_name, rv$user$id)
      # Clean up temp files
      unlink(extract_dir, recursive = TRUE)

    } else if (ext %in% c("geojson", "json", "gpkg")) {
      result <- layer_import_file(rv$conn, file_info$datapath, layer_name, rv$user$id)

    } else if (ext == "shp") {
      output$import_status <- shiny::renderUI({
        shiny::div(style = "color: red;",
                   "Cannot import a single .shp file. Please zip all shapefile components (.shp + .dbf + .shx + .prj) and upload the .zip file.")
      })
      return()

    } else if (ext %in% c("tif", "tiff")) {
      rast_dir <- STATSGIS_CONFIG$raster_dir
      dir.create(rast_dir, showWarnings = FALSE, recursive = TRUE)
      dest_path <- file.path(rast_dir, paste0(layer_name, ".tif"))
      file.copy(file_info$datapath, dest_path, overwrite = TRUE)
      result <- layer_create(rv$conn, layer_name, "raster",
                             geometry_type = "Raster",
                             raster_path = dest_path,
                             srid = STATSGIS_CONFIG$app$default_srid,
                             owner_id = rv$user$id,
                             source = file_info$name)
    } else {
      output$import_status <- shiny::renderUI({
        shiny::div(style = "color: red;", sprintf("Unsupported file type: .%s", ext))
      })
      return()
    }

    if (result$success) {
      output$import_status <- shiny::renderUI({
        shiny::div(style = "color: green;", "Import successful! Layer added.")
      })
      # Refresh layers, invalidate cache, and trigger redraw
      rv$layers <- layer_list(rv$conn, rv$user$id)
      rv$sf_cache <- list()
      rv$layer_redraw <- rv$layer_redraw + 1
    } else {
      output$import_status <- shiny::renderUI({
        shiny::div(style = "color: red;", sprintf("Import failed: %s", result$message))
      })
    }
  })

  # ==========================================================================
  # MAIN MAP
  # ==========================================================================

  output$main_map <- leaflet::renderLeaflet({
    create_base_map()
  })

  # ==========================================================================
  # COORDINATE DISPLAY (mouse move)
  # ==========================================================================

  shiny::observeEvent(input$main_map_mouse_moved, {
    coord <- input$main_map_mouse_moved
    rv$mouse_coord <- list(lat = coord$lat, lng = coord$lng)
  })

  output$coord_display <- shiny::renderUI({
    lat <- if (is.na(rv$mouse_coord$lat)) "--" else sprintf("%.5f", rv$mouse_coord$lat)
    lng <- if (is.na(rv$mouse_coord$lng)) "--" else sprintf("%.5f", rv$mouse_coord$lng)
    shiny::span(
      sprintf("Lat: %s  Lng: %s  |  SRID: 4326  |  StatsGIS v%s",
              lat, lng, APP_VERSION)
    )
  })

  # ==========================================================================
  # EAGLE EYE MAP
  # ==========================================================================

  output$eagle_eye_map <- leaflet::renderLeaflet({
    create_eagle_eye_map()
  })

  # Sync eagle eye with main map movement
  shiny::observeEvent(input$main_map_bounds, {
    bounds <- input$main_map_bounds
    leaflet::leafletProxy("eagle_eye_map") |>
      leaflet::setView(
        lng = (bounds$east + bounds$west) / 2,
        lat = (bounds$north + bounds$south) / 2,
        zoom = STATSGIS_CONFIG$map$zoom - 4
      ) |>
      leaflet::clearShapes() |>
      leaflet::addRectangles(
        lng1 = bounds$west, lat1 = bounds$south,
        lng2 = bounds$east, lat2 = bounds$north,
        color = "red", weight = 2, fill = FALSE, opacity = 0.8
      )
  })

  # ==========================================================================
  # ANALYSIS MODULE
  # ==========================================================================

  # ---- Layer selector in analysis panel ----
  output$analysis_layer_selector <- shiny::renderUI({
    shiny::req(nrow(rv$layers) > 0)
    vector_layers <- rv$layers[rv$layers$layer_type == "vector", ]
    if (nrow(vector_layers) == 0) {
      return(shiny::div(style = "color: #999; font-size: 13px;",
                        "No vector layers available. Import polygon data first."))
    }
    choices <- stats::setNames(vector_layers$id, vector_layers$name)
    shiny::selectInput("analysis_layer_id", "Select Layer",
                       choices = choices, width = "100%")
  })

  # ---- Variable selectors (appear after layer selection) ----
  shiny::observeEvent(input$analysis_layer_id, {
    shiny::req(rv$conn, input$analysis_layer_id)
    lid <- input$analysis_layer_id
    layer_info <- rv$layers[rv$layers$id == as.integer(lid), ]
    if (nrow(layer_info) == 0) return()
    li <- as.list(layer_info[1, ])
    if (is.na(li$db_table_name)) return()

    tryCatch({
      sf_data <- layer_read_sf(rv$conn, li$db_table_name)
      numeric_cols <- names(sf_data)[sapply(sf_data, is.numeric)]
      numeric_cols <- setdiff(numeric_cols, sf::st_geometry_column(sf_data))

      output$analysis_variable_selectors <- shiny::renderUI({
        shiny::tagList(
          shiny::selectInput("dep_var", "Dependent Variable (Y)",
                             choices = numeric_cols, width = "100%"),
          shiny::selectInput("indep_vars", "Independent Variables (X)",
                             choices = numeric_cols,
                             multiple = TRUE,
                             width = "100%"),
          shiny::helpText("Hold Ctrl/Cmd to select multiple X variables.")
        )
      })
    }, error = function(e) {
      output$analysis_variable_selectors <- shiny::renderUI({
        shiny::div(style = "color: red;", sprintf("Error reading layer: %s", e$message))
      })
    })
  })

  # ---- Run Analysis ----
  shiny::observeEvent(input$run_analysis, {
    # Check analysis type (only regression implemented)
    if (!is.null(input$analysis_type) && input$analysis_type != "regression") {
      shiny::showNotification(sprintf("'%s' is not yet implemented. Coming in a future update.",
                                       input$analysis_type), type = "warning")
      return()
    }
    shiny::req(rv$conn, input$analysis_layer_id, input$dep_var, input$indep_vars)
    lid <- input$analysis_layer_id
    dep_var <- input$dep_var
    indep_vars <- input$indep_vars

    if (length(indep_vars) < 1) {
      shiny::showNotification("Select at least one independent variable", type = "warning")
      return()
    }

    shiny::showNotification("Running regression analysis...", type = "info", duration = NULL)
    message(sprintf("[SERVER] Running regression: layer=%s, y=%s, x=%s",
                    lid, dep_var, paste(indep_vars, collapse = ", ")))

    result <- full_regression_analysis(
      rv$conn, as.integer(lid), dep_var, indep_vars,
      run_spatial = input$run_spatial
    )

    shiny::removeNotification("Running regression analysis...")
    rv$analysis_result <- result

    if (!result$success) {
      output$analysis_results <- shiny::renderUI({
        shiny::div(style = "color: red;", result$message)
      })
      shiny::showNotification(result$message, type = "error")
      return()
    }

    shiny::showNotification("Analysis complete!", type = "message")

    # ---- Render analysis results UI ----
    output$analysis_results <- shiny::renderUI({
      shiny::req(result$ols)
      ols <- result$ols

      html <- shiny::tagList(
        shiny::h5("OLS Regression Results", style = "margin-top: 5px;"),
        shiny::div(
          class = "well well-sm",
          style = "font-size: 12px; padding: 8px; background: #fff; border: 1px solid #ddd; border-radius: 3px;",
          shiny::tags$b("Formula: "), shiny::span(ols$formula, style = "font-size: 11px;"),
          shiny::br(),
          shiny::tags$b("R-squared: "), shiny::span(as.character(ols$fit$r_squared)),
          shiny::br(),
          shiny::tags$b("Adj. R-squared: "), shiny::span(as.character(ols$fit$adj_r_squared)),
          shiny::br(),
          shiny::tags$b("F-statistic: "), shiny::span(as.character(ols$fit$f_statistic)),
          shiny::br(),
          shiny::tags$b("p-value: "), shiny::span(ols$fit$f_pvalue),
          shiny::br(),
          shiny::tags$b("Observations: "), shiny::span(as.character(ols$fit$n))
        ),
        shiny::h5("Coefficients"),
        DT::DTOutput("ols_coef_table")
      )

      # Spatial diagnostics
      if (!is.null(result$diagnostics)) {
        diag <- result$diagnostics
        diag_items <- shiny::tagList(
          shiny::h5("Spatial Diagnostics"),
          shiny::div(
            class = "well well-sm",
            style = "font-size: 12px; padding: 8px; background: #fff; border: 1px solid #ddd; border-radius: 3px;",
            if (!is.null(diag$moran_i)) {
              shiny::tagList(
                shiny::tags$b("Moran's I (residuals): "),
                shiny::span(as.character(diag$moran_i$statistic)),
                shiny::br(),
                shiny::tags$b("p-value: "),
                shiny::span(diag$moran_i$p_value),
                shiny::br(),
                shiny::tags$i(diag$moran_i$interpret),
                shiny::br(), shiny::br()
              )
            },
            if (!is.null(diag$LMerr)) {
              shiny::tagList(
                shiny::tags$b("LM (Error): "),
                shiny::span(sprintf("%s (p=%s)", diag$LMerr$statistic, diag$LMerr$p_value)),
                shiny::br(),
                shiny::tags$b("LM (Lag): "),
                shiny::span(sprintf("%s (p=%s)", diag$LMlag$statistic, diag$LMlag$p_value)),
                shiny::br(),
                shiny::tags$b("Robust LM (Error): "),
                shiny::span(sprintf("%s (p=%s)", diag$RLMerr$statistic, diag$RLMerr$p_value)),
                shiny::br(),
                shiny::tags$b("Robust LM (Lag): "),
                shiny::span(sprintf("%s (p=%s)", diag$RLMlag$statistic, diag$RLMlag$p_value))
              )
            }
          )
        )
        html <- shiny::tagList(html, diag_items)
      }

      # Spatial Lag Model
      if (!is.null(result$slm)) {
        html <- shiny::tagList(html,
          shiny::h5("Spatial Lag Model (SLM)"),
          shiny::div(
            class = "well well-sm",
            style = "font-size: 12px; padding: 8px; background: #fff; border: 1px solid #ddd; border-radius: 3px;",
            shiny::tags$b("Rho (spatial lag): "), shiny::span(as.character(result$slm$rho)),
            shiny::br(),
            shiny::tags$b("AIC: "), shiny::span(as.character(result$slm$fit$AIC)),
            shiny::br(),
            shiny::tags$b("BIC: "), shiny::span(as.character(result$slm$fit$BIC))
          ),
          DT::DTOutput("slm_coef_table")
        )
      }

      # Spatial Error Model
      if (!is.null(result$sem)) {
        html <- shiny::tagList(html,
          shiny::h5("Spatial Error Model (SEM)"),
          shiny::div(
            class = "well well-sm",
            style = "font-size: 12px; padding: 8px; background: #fff; border: 1px solid #ddd; border-radius: 3px;",
            shiny::tags$b("Lambda (spatial error): "), shiny::span(as.character(result$sem$lambda)),
            shiny::br(),
            shiny::tags$b("AIC: "), shiny::span(as.character(result$sem$fit$AIC)),
            shiny::br(),
            shiny::tags$b("BIC: "), shiny::span(as.character(result$sem$fit$BIC))
          ),
          DT::DTOutput("sem_coef_table")
        )
      }

      html <- shiny::tagList(html,
        shiny::br(),
        shiny::actionButton("map_residuals_btn", "Map OLS Residuals",
                            class = "btn-sm btn-warning", style = "width: 100%;")
      )

      html
    })
  })

  # Render coefficient tables (outside observeEvent so they respond to changes)
  output$ols_coef_table <- DT::renderDT({
    shiny::req(rv$analysis_result$success, rv$analysis_result$ols$coef_table)
    DT::datatable(rv$analysis_result$ols$coef_table,
                  options = list(dom = "t", pageLength = 20, scrollX = TRUE,
                                ordering = FALSE),
                  class = "compact stripe",
                  rownames = FALSE) |>
      DT::formatRound(columns = c("Estimate", "Std.Error", "t.value"), digits = 4)
  })

  output$slm_coef_table <- DT::renderDT({
    shiny::req(rv$analysis_result$slm, rv$analysis_result$slm$coef_table)
    DT::datatable(rv$analysis_result$slm$coef_table,
                  options = list(dom = "t", pageLength = 20, scrollX = TRUE,
                                ordering = FALSE),
                  class = "compact stripe",
                  rownames = FALSE) |>
      DT::formatRound(columns = c("Estimate", "Std.Error", "z.value"), digits = 4)
  })

  output$sem_coef_table <- DT::renderDT({
    shiny::req(rv$analysis_result$sem, rv$analysis_result$sem$coef_table)
    DT::datatable(rv$analysis_result$sem$coef_table,
                  options = list(dom = "t", pageLength = 20, scrollX = TRUE,
                                ordering = FALSE),
                  class = "compact stripe",
                  rownames = FALSE) |>
      DT::formatRound(columns = c("Estimate", "Std.Error", "z.value"), digits = 4)
  })

  # ---- Map Residuals ----
  shiny::observeEvent(input$map_residuals_btn, {
    shiny::req(rv$analysis_result$sf_ols)
    sf_resid <- rv$analysis_result$sf_ols
    resid_col <- "ols_residuals"

    if (!resid_col %in% names(sf_resid)) {
      shiny::showNotification("No residual data available", type = "warning")
      return()
    }

    pal <- leaflet::colorNumeric("RdYlBu", domain = sf_resid[[resid_col]], reverse = TRUE)
    labels <- sprintf("<strong>OLS Residual: %.4f</strong>", sf_resid[[resid_col]]) |>
      lapply(htmltools::HTML)

    leaflet::leafletProxy("main_map") |>
      leaflet::clearGroup("residuals") |>
      leaflet::addPolygons(
        data = sf_resid,
        group = "residuals",
        fillColor = pal(sf_resid[[resid_col]]),
        fillOpacity = 0.75,
        color = "#333",
        weight = 1,
        label = labels,
        labelOptions = leaflet::labelOptions(
          style = list("font-weight" = "normal", padding = "3px 8px"),
          textsize = "12px"
        ),
        highlightOptions = leaflet::highlightOptions(
          weight = 3, color = "#FF0000", fillOpacity = 0.9, bringToFront = TRUE
        )
      ) |>
      leaflet::addLegend(
        position = "bottomright",
        pal = pal,
        values = sf_resid[[resid_col]],
        title = "OLS Residuals",
        opacity = 0.7
      )

    shiny::showNotification("Residuals added to map", type = "message")
  })

  # ==========================================================================
  # SESSION END
  # ==========================================================================

  session$onSessionEnded(function() {
    db_disconnect(isolate(rv$conn))
    message("[SERVER] Session ended, database disconnected")
  })

}
