#' Map Module UI
#'
#' Creates the UI for the map view module including the map display,
#' zone selection controls, and clear selections button.
#'
#' @param id Module namespace ID
#' @return UI elements for the map module
#' @export
map_module_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      box(
        title = "Interactive Zone Map",
        status = "primary",
        solidHeader = TRUE,
        width = 9,
        collapsible = FALSE,
        leafletOutput(ns("map"), height = "600px")
      ),
      box(
        title = "Map Controls",
        status = "info",
        solidHeader = TRUE,
        width = 3,
        h4(icon("calendar"), " Time Range Selection"),
        dateRangeInput(
          ns("time_range"),
          "Select Date Range:",
          start = "2025-01-01",
          end   = "2025-12-31",
          min   = "2025-01-01",
          max   = "2025-12-31",
          format = "yyyy-mm-dd",
          startview = "month"
        ),
        tags$div(
          tags$b("Time of Day Range:"),
          fluidRow(
            column(6,
              numericInput(ns("hour_start"), "From hour (0–23):", value = 0, min = 0, max = 23, step = 1)
            ),
            column(6,
              numericInput(ns("hour_end"), "To hour (0–23):", value = 23, min = 0, max = 23, step = 1)
            )
          )
        ),
        verbatimTextOutput(ns("time_range_status")),
        hr(),
        h4(icon("check-square"), " Selected Zones"),
        verbatimTextOutput(ns("selected_zones_text")),
        hr(),
        h4(icon("lightbulb"), " Instructions"),
        tags$ul(
          tags$li("Select time range for analysis"),
          tags$li("Click a polygon to select/deselect a zone"),
          tags$li("Multiple zones can be selected"),
          tags$li("Switch to 'Data Selection' to explore records")
        )
      ),
      box(
        width = 3,
        div(
          style = "padding: 15px;",
          actionButton(ns("clear_selections"),
                       "Clear All Selections",
                       icon = icon("eraser"),
                       style = "width: 100%;"
          )
        )
      )
    )
  )
}

#' Map Module Server
#'
#' Handles the server logic for the map view module including zone selection,
#' map rendering, time range validation, and highlight updates.
#'
#' @param id Module namespace ID
#' @param zones_sf sf object with zone polygons
#' @return List of reactive values: selected_zones, time_range_validated
#' @export
map_module_server <- function(id, zones_sf) {
  moduleServer(id, function(input, output, session) {

    # Reactive value for selected zones
    selected_zones <- reactiveVal(character(0))
    
    # Validate and format time range with Europe/Copenhagen timezone
    time_range_validated <- reactive({
      req(input$time_range, !is.null(input$hour_start), !is.null(input$hour_end))
      
      start_date <- input$time_range[1]
      end_date <- input$time_range[2]
      hour_start <- as.integer(input$hour_start)
      hour_end <- as.integer(input$hour_end)
      
      # Convert to POSIXct with app timezone
      start_dt <- as.POSIXct(paste(start_date, "00:00:00"), tz = APP_TIMEZONE)
      end_dt <- as.POSIXct(paste(end_date, "00:00:00"), tz = APP_TIMEZONE)
      
      # Validate range against app constants
      if (start_dt < TEMPORAL_RANGE_MIN || end_dt > TEMPORAL_RANGE_MAX || start_dt >= end_dt) {
        return(NULL)
      }

      if (is.na(hour_start) || is.na(hour_end) || hour_start < 0 || hour_start > 23 || hour_end < 0 || hour_end > 23 || hour_start > hour_end) {
        return(NULL)
      }
      
      list(
        start = start_dt,
        end = end_dt,
        hour_start = hour_start,
        hour_end = hour_end
      )
    })
    
    # Display time range status
    output$time_range_status <- renderText({
      tr <- time_range_validated()
      if (is.null(tr)) {
        "Invalid time range"
      } else {
        paste0(
          "Valid: ", format(tr$start, "%Y-%m-%d"),
          " to ", format(tr$end, "%Y-%m-%d"),
          " | Hours: ", sprintf("%02d", tr$hour_start),
          "\u2013", sprintf("%02d", tr$hour_end)
        )
      }
    })
    
    # Clear selections button
    observeEvent(input$clear_selections, {
      selected_zones(character(0))
      proxy <- leafletProxy("map", data = zones_sf)
      proxy |> clearGroup("highlight")
      showNotification("All selections cleared", type = "message", duration = 3)
    })
    
    # Render the initial map
    output$map <- renderLeaflet({
      zones_sf_data <- zones_sf()
      pal <- colorFactor(rainbow(nrow(zones_sf_data)), zones_sf_data$sub_zone)
      leaflet(zones_sf_data) |>
        addProviderTiles("CartoDB.Positron") |>
        addPolygons(
          layerId = ~sub_zone,
          color = "black", weight = 1,
          fillColor = ~ pal(sub_zone),
          fillOpacity = 0.6,
          label = ~sub_zone
        )
    })
    
    # Handle polygon clicks for zone selection
    observeEvent(input$map_shape_click, {
      click_id <- input$map_shape_click$id
      if (is.null(click_id)) return()
      
      current_selection <- selected_zones()
      if (click_id %in% current_selection) {
        new_selection <- setdiff(current_selection, click_id)
      } else {
        new_selection <- union(current_selection, click_id)
      }
      selected_zones(new_selection)
    })
    
    # Update map highlights based on selection
    observe({
      s_zones <- selected_zones()
      zones_sf_data <- zones_sf()  # call the reactive
      proxy <- leafletProxy("map", data = zones_sf_data)
      proxy |> clearGroup("highlight")
      if (length(s_zones) > 0) {
        sel_polys <- zones_sf_data[zones_sf_data$sub_zone %in% s_zones, ]
        proxy |> addPolygons(
          data = sel_polys,
          group = "highlight",
          color = "grey", weight = 3,
          fillOpacity = 0.9
        )
      }
    })
    
    # Display selected zones text
    output$selected_zones_text <- renderText({
      s <- selected_zones()
      if (length(s) == 0) "None" else paste(s, collapse = ", ")
    })
    
    # Return selected zones and time range reactives
    return(list(
      selected_zones = selected_zones,
      time_range = time_range_validated
    ))
  })
}
