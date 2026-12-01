# app.R
# Main entry point for the Spatial Analytics Dashboard Shiny app

source("global.R")

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "DSM Selection"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Start", tabName = "start_tab", icon = icon("database")),
      menuItem("Map View", tabName = "map_tab", icon = icon("map")),
      menuItem("Data Selection", tabName = "data_tab", icon = icon("filter")),
      menuItem("Time Series Analysis", tabName = "time_tab", icon = icon("chart-line"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    tabItems(
      tabItem(tabName = "start_tab", db_module_ui("db")),
      tabItem(tabName = "map_tab", map_module_ui("map")),
      tabItem(tabName = "data_tab", data_module_ui("data")),
      tabItem(tabName = "time_tab", timeseries_module_ui("timeseries"))
    )
  )
)

server <- function(input, output, session) {
  db_outputs <- db_module_server("db")

  zones_data <- reactive({
    req(db_outputs$is_connected())

    db_outputs$reload_zones()
    conn <- db_outputs$db_connection()

    zones_from_db <- tryCatch(
      load_zone_geometries(conn),
      error = function(e) {
        showNotification(
          paste0("Could not load zone geometries: ", e$message),
          type = "warning",
          duration = 10
        )
        NULL
      }
    )

    if (is.null(zones_from_db) || nrow(zones_from_db) == 0) {
      return(NULL)
    }

    zones_from_db
  })

  observe({
    if (input$tabs == "map_tab" && !db_outputs$is_connected()) {
      showNotification(
        "Please connect to database in Start tab to use the application.",
        type = "warning",
        duration = 5
      )
    }
  })

  observeEvent(db_outputs$reload_zones(), {
    zones_data()
  })

  map_outputs <- map_module_server("map", zones_data)

  merged_data <- reactive({
    req(db_outputs$is_connected(), length(map_outputs$selected_zones()) > 0)

    tr <- map_outputs$time_range()
    if (is.null(tr)) {
      return(NULL)
    }

    conn <- db_outputs$db_connection()
    s_zones <- map_outputs$selected_zones()

    building_data <- query_building_data(conn, s_zones)

    daily_energy_use_data <- tryCatch(
      query_daily_energy_use(conn, s_zones, tr$start, tr$end),
      error = function(e) {
        message("query_daily_energy_use failed: ", e$message)
        data.table(shm_id = integer(), avg_daily_kwh = numeric())
      }
    )

    peak_contribution_data <- tryCatch(
      query_peak_contribution(conn, s_zones, tr$start, tr$end, tr$hour_start, tr$hour_end),
      error = function(e) {
        message("query_peak_contribution failed: ", e$message)
        data.table(shm_id = integer(), peak_value_kwh = numeric(), peak_contribution = numeric())
      }
    )

    merge_aggregated_data(building_data, daily_energy_use_data, peak_contribution_data)
  })

  data_outputs <- data_module_server(
    "data",
    map_outputs$selected_zones,
    merged_data,
    parcols
  )

  time_series_data <- reactive({
    req(db_outputs$is_connected(), !is.null(data_outputs$selected_building_group()))

    conn <- db_outputs$db_connection()
    bg <- data_outputs$selected_building_group()
    tr <- map_outputs$time_range()

    tryCatch(
      {
        cust_bbr <- query_customer_bbr(conn, c(bg))

        if (nrow(cust_bbr) == 0) {
          showNotification("No customer data found for selected building group", type = "warning", duration = 5)
          return(NULL)
        }

        if (!"shm_id" %in% names(cust_bbr)) {
          showNotification("shm_id column not found in customer data", type = "warning", duration = 5)
          return(NULL)
        }

        shm_ids <- unique(cust_bbr$shm_id)
        shm_data <- if (!is.null(tr)) {
          query_processed_shm(conn, shm_ids, tr$start, tr$end)
        } else {
          query_processed_shm(conn, shm_ids)
        }

        if (nrow(shm_data) == 0) {
          showNotification("No time series data found", type = "warning", duration = 5)
          return(NULL)
        }

        shm_data_copy <- copy(shm_data)
        required_cols <- c("shm_id", "time_rounded", "heat_energy_kwh")
        missing_cols <- setdiff(required_cols, names(shm_data_copy))

        if (length(missing_cols) > 0) {
          showNotification(
            paste("Missing required columns:", paste(missing_cols, collapse = ", ")),
            type = "warning"
          )
          return(NULL)
        }

        shm_data_copy[, record_id := as.character(shm_id)]
        setnames(shm_data_copy, c("time_rounded", "heat_energy_kwh"), c("datetime", "value"))
        shm_data_copy
      },
      error = function(e) {
        showNotification(paste("Error loading time series:", e$message), type = "warning", duration = 5)
        NULL
      }
    )
  })

  timeseries_module_server(
    "timeseries",
    data_outputs$selected_building_group,
    merged_data,
    time_series_data,
    map_outputs$time_range
  )
}

shinyApp(ui, server)
