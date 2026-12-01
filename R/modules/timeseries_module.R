#' Time Series Module UI
#'
#' Creates the UI for the time series analysis module including controls,
#' visualization, and records table.
#'
#' @param id Module namespace ID
#' @return UI elements for the time series module
#' @export
timeseries_module_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(
        3,
        box(
          title = "Time Series Controls",
          status = "warning",
          solidHeader = TRUE,
          width = 12,
          h5(icon("info-circle"), " Selected Building Group"),
          verbatimTextOutput(ns("ts_selected_group_info")),
          hr(),
          pickerInput(
            ns("ts_series_select"),
            label = tagList(icon("check-square-o"), "Select Time Series"),
            choices = NULL,
            options = list(`actions-box` = TRUE, `live-search` = TRUE),
            multiple = TRUE
          ),
          hr(),
          radioButtons(ns("ts_view"),
                       tagList(icon("cog"), " View Type:"),
                       choices = c("Raw time series" = "raw", "24-hour average profile" = "24h"),
                       selected = "raw"
          ),
          hr(),
          downloadButton(ns("download_plot"), "Download Plot (PNG)", icon = icon("download"), style = "width: 100%;")
        )
      ),
      column(
        9,
        box(
          title = "Time Series Visualization",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          plotlyOutput(ns("ts_plot"), height = "500px"),
          tags$p(style = "font-size: 12px; margin-top: 10px;", icon("info-circle"), " Use the range slider to zoom.")
        ),
        box(
          title = "Data Table for Smart Heat Meter in Selected Building Group",
          status = "info",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          DTOutput(ns("ts_records_table2"))
        ),
        box(
          title = "Data Table for Selected Building Group",
          status = "info",
          solidHeader = TRUE,
          width = 12,
          collapsible = TRUE,
          DTOutput(ns("ts_records_table"))
        )
      )
    )
  )
}

#' Time Series Module Server
#'
#' Handles the server logic for time series visualization including plot
#' generation, series selection, and download functionality.
#'
#' @param id Module namespace ID
#' @param selected_building_group Reactive value with selected building group ID
#' @param hierarchical_data data.table with hierarchical records
#' @param time_series data.table with time series data
#' @param time_range Reactive returning the Map tab's time range list
#'   (with fields \code{start}, \code{end}, \code{hour_start}, \code{hour_end}).
#'   Used to add a shaded region on the 24-hour profile plot indicating the
#'   peak-contribution hour window.  Defaults to \code{reactive(NULL)}.
#' @return NULL
#' @export
timeseries_module_server <- function(id, selected_building_group, hierarchical_data, time_series,
                                     time_range = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    # Get records for the selected building group
    records_for_ts_tab <- reactive({
      req(selected_building_group())
      bg_id <- selected_building_group()
      h_data <- hierarchical_data()$group_data
      
      if (is.null(h_data)) {
        return(data.table())
      }
      
      h_data[bldg_group == bg_id]
    })
    
    # Get meter-level (SHM) records for the selected building group.
    #
    # Displayed columns and their real source (per app.R's merged_data /
    # R/db_queries.R):
    #   - shm_id       -> "SHM ID"
    #   - avg_daily_kwh      -> "Avg Daily Usage (kWh)"       (query_daily_energy_use)
    #   - peak_contribution  -> "Peak Contribution (%)"       (query_peak_contribution, NA for daily-only meters)
    #   - peak_value_kwh      -> on-the-fly mean hourly kWh in the selected peak window
    #
    # DIAGNOSTIC LOGGING: every step below calls message() so the actual
    # cause of an empty/failed result is visible in the R console where the
    # app is running (as opposed to the UI, which always shows the same
    # generic "No Building Group selected." text regardless of *why* the
    # table is empty -- try-error, NULL data, missing columns, or a
    # genuinely empty filter all look identical in the UI). Once the real
    # cause is confirmed via these messages, this logging can be trimmed
    # back down.
    records_for_ts_tab2 <- reactive({
      req(selected_building_group())
      bg_id <- selected_building_group()
      message("[ts_records_table2] selected_building_group = '", bg_id, "'")
      
      h_data <- hierarchical_data()$meter_data
      
      if (is.null(h_data)) {
        message("[ts_records_table2] hierarchical_data()$meter_data is NULL")
        return(data.table())
      }
      
      message("[ts_records_table2] meter_data has ", nrow(h_data), " rows, columns: ",
              paste(names(h_data), collapse = ", "))
      
      if (nrow(h_data) == 0) {
        message("[ts_records_table2] meter_data has 0 rows")
        return(data.table())
      }
      
      if (!"bldg_group" %in% names(h_data)) {
        message("[ts_records_table2] 'bldg_group' column missing from meter_data")
        return(data.table())
      }
      
      message("[ts_records_table2] unique bldg_group values in meter_data: ",
              paste(head(unique(h_data$bldg_group), 20), collapse = ", "))
      
      h_data <- h_data[bldg_group == bg_id]
      message("[ts_records_table2] rows after filtering bldg_group == '", bg_id, "': ", nrow(h_data))
      
      if (nrow(h_data) == 0) {
        return(data.table())
      }
      
      wanted_cols <- c(
        "shm_id",
        "avg_daily_kwh",
        "peak_contribution",
        "peak_value_kwh"
      )
      existing_cols <- wanted_cols[wanted_cols %in% names(h_data)]
      message("[ts_records_table2] wanted columns found: ", paste(existing_cols, collapse = ", "),
              " | missing: ", paste(setdiff(wanted_cols, existing_cols), collapse = ", "))
      
      if (length(existing_cols) == 0) {
        return(data.table())
      }
      
      h_data <- h_data[, ..existing_cols]
      unique(h_data)
    })
    
    # Display selected building group info
    output$ts_selected_group_info <- renderText({
      bg_id <- try(selected_building_group(), silent = TRUE)
      if (inherits(bg_id, "try-error") || is.null(bg_id)) {
        "No Building Group selected from the table in the 'Data Selection' tab."
      } else {
        bg_id
      }
    })
    
    # Update picker input choices when building group changes
    # observe({
    #   df <- try(records_for_ts_tab(), silent = TRUE)
    #   if (!inherits(df, "try-error") && nrow(df) > 0) {
    #     choices <- df$record_id
    #     updatePickerInput(session, "ts_series_select", choices = choices, selected = choices)
    #   } else {
    #     updatePickerInput(session, "ts_series_select", choices = character(0), selected=character(0))
    #   }
    # })
    observe({
      ts_data <- try(time_series(), silent = TRUE)
      if (!inherits(ts_data, "try-error") && !is.null(ts_data) && nrow(ts_data) > 0) {
        # Get unique record_ids from the actual time series data
        choices <- unique(ts_data$record_id)
        updatePickerInput(session, "ts_series_select", choices = choices, selected = choices)
      } else {
        updatePickerInput(session, "ts_series_select", choices = character(0), selected = character(0))
      }
    })
    
    # Render records table for selected building group
    output$ts_records_table <- renderDT({
      df <- try(records_for_ts_tab(), silent = TRUE)
      if (inherits(df, "try-error") || is.null(df) || nrow(df) == 0) {
        return(datatable(data.frame(Message = "No Building Group selected."), options = list(dom = "t")))
      }
      
      epc_col <- if ("epc_label_id" %in% names(df)) "epc_label_id" else "epc_bldg_id"
      kpi_cols <- c(
        "bldg_representative_period",
        "bldg_is_renovated",
        "bldg_sup_heating_code",
        "energy_label_classification",
        "total_heat_loss_coefficient",
        "infiltration",
        "window_to_wall_share",
        "win_conductance_share",
        "time_constant",
        "volume_to_envelope_area_ratio",
        "epc_has_secondary_heating"
      )
      display_cols <- c("building_id_hash", epc_col, "bldg_type", kpi_cols)
      existing_cols <- unique(display_cols[display_cols %in% names(df)])
      dat <- df[, ..existing_cols]
      dat <- dat[, .SD, .SDcols = unique(names(dat))]
      sort_cols <- c("building_id_hash", epc_col)
      sort_cols <- sort_cols[sort_cols %in% names(dat)]
      if (length(sort_cols) > 0) {
        data.table::setorderv(dat, cols = sort_cols)
      }
      numeric_cols <- names(dat)[sapply(dat, is.numeric)]
      # Prettify at render time so displayed labels stay consistent with the
      # shared formatter used in the Data Selection tab and parcoords plot.
      col_labels <- prettify_names(names(dat))
      
      dtable <- datatable(
        as.data.frame(dat),
        colnames = col_labels,
        selection = "none",
        rownames = FALSE,
        escape = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = "tip",
          order = list(list(0, 'asc'), list(1, 'asc'))
        )
      ) |> 
        formatRound(columns = numeric_cols, digits = 2)
      
      dtable
      
    })
    
    
    output$ts_records_table2 <- renderDT({
      df <- try(records_for_ts_tab2(), silent = TRUE)
      
      if (inherits(df, "try-error")) {
        message("[ts_records_table2] ERROR: ", conditionMessage(attr(df, "condition")))
      }
      
      if (inherits(df, "try-error") || is.null(df) || nrow(df) == 0) {
        return(datatable(data.frame(Message = "No Building Group selected."), options = list(dom = "t")))
      }
      
      existing_cols <- unique(names(df))
      dat <- df[, .SD, .SDcols = existing_cols]
      # Prettify at render time so displayed labels stay consistent with the
      # shared formatter used in the Data Selection tab and parcoords plot.
      col_labels <- prettify_names(names(dat))
      
      # Percentage column formatted as %, remaining numeric columns rounded
      pct_cols <- intersect("peak_contribution", names(dat))
      round_cols <- setdiff(names(dat)[sapply(dat, is.numeric)], pct_cols)
      
      dtable <- datatable(
        as.data.frame(dat),
        colnames = col_labels,
        selection = "none",
        rownames = FALSE,
        escape = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = "tip",
          order = list(list(0, 'asc')),
          rowsGroup = list(0)
        )
      ) |> 
        formatRound(columns = round_cols, digits = 2)
      
      if (length(pct_cols) > 0) {
        dtable <- dtable |> formatPercentage(columns = pct_cols, digits = 1)
      }
      
      path <- "www"
      dep <- htmltools::htmlDependency(
        "RowsGroup", "2.0.0",
        path, 
        script = "dataTables.rowsGroup.js"
      )
      
      dtable$dependencies <- c(dtable$dependencies, list(dep))
      dtable
      
    })
    
    # Get time series data for selected series
    ts_data_to_plot <- reactive({
      req(input$ts_series_select)
      ts_data <- time_series()
      
      if (is.null(ts_data)) {
        return(data.table())
      }
      
      ts_data[record_id %in% input$ts_series_select]
    })
    
    # Render time series plot
    output$ts_plot <- renderPlotly({
      bg_id <- try(selected_building_group(), silent = TRUE)
      if (inherits(bg_id, "try-error") || length(input$ts_series_select) == 0) {
        return(plot_ly() |> layout(title = "Select a row in the 'Data Selection' table to see time series"))
      }
      
      ts_df <- ts_data_to_plot()
      
      if (input$ts_view == "raw") {
        p <- plot_ly(ts_df, x = ~datetime, y = ~value, color = ~record_id, type = "scatter", mode = "lines") |>
          layout(
            title = paste("Raw Time Series for", bg_id),
            xaxis = list(title = "Datetime", rangeslider = list(visible = TRUE)),
            yaxis = list(title = "Value"),
            showlegend = TRUE
          )
      } else {
        # Check temporal granularity for each record_id separately
        granularity_check <- ts_df[, .(unique_hours = length(unique(hour(with_tz(datetime, tzone = "UTC"))))), by = record_id]
        
        # Identify which series have sufficient hourly granularity (at least 12 distinct hours)
        hourly_series <- granularity_check[unique_hours >= 12, record_id]
        daily_series <- granularity_check[unique_hours < 12, record_id]
        
        if (length(hourly_series) == 0) {
          # No hourly data at all
          return(plot_ly() |> layout(
            title = "24-Hour Profile Not Available",
            annotations = list(
              text = paste(
                "The selected time series data has insufficient hourly granularity.<br>",
                "All selected series appear to be daily data.<br>",
                "Please switch to 'Raw time series' view."
              ),
              xref = "paper",
              yref = "paper",
              x = 0.5,
              y = 0.5,
              xanchor = "center",
              yanchor = "middle",
              showarrow = FALSE,
              font = list(size = 16)
            )
          ))
        }
        
        # Filter to only hourly series
        hourly_ts_df <- ts_df[record_id %in% hourly_series]
        
        # Show notification if some series were excluded
        if (length(daily_series) > 0) {
          showNotification(
            paste(
              "Excluded", length(daily_series), "daily-resolution series from 24-hour profile:",
              paste(daily_series, collapse = ", ")
            ),
            type = "warning",
            duration = 8
          )
        }
        
        avg_df <- hourly_ts_df[, .(mean_value = mean(value, na.rm = TRUE)), by = .(record_id, hour = hour(with_tz(datetime, tzone = "Europe/Copenhagen")))]
        avg_df <- avg_df[order(record_id, hour)]
        
        # Build shaded region for the peak-hour window selected on the Map tab.
        # The shading visually indicates which hours are used for the
        # Peak Contribution calculation in the Data Selection tab.
        tr_val  <- time_range()
        hour_s  <- if (!is.null(tr_val)) tr_val$hour_start else 0L
        hour_e  <- if (!is.null(tr_val)) tr_val$hour_end   else 23L
        
        # Only add the shape when the hour window is a strict subset of 0–23
        peak_shape <- if (!(hour_s == 0L && hour_e == 23L)) {
          list(list(
            type      = "rect",
            x0        = hour_s - 0.5,
            x1        = hour_e + 0.5,
            y0        = 0,
            y1        = 1,
            yref      = "paper",
            fillcolor = "rgba(255, 165, 0, 0.2)",
            line      = list(width = 0),
            layer     = "below"
          ))
        } else {
          list()
        }
        
        p <- plot_ly(avg_df, x = ~hour, y = ~mean_value, color = ~record_id, type = "scatter", mode = "lines+markers") |>
          layout(
            title = paste(
              "24-Hour Average Profile for", bg_id,
              if (length(daily_series) > 0) paste0(" (", length(hourly_series), " of ", length(hourly_series) + length(daily_series), " series)") else ""
            ),
            xaxis = list(
              title = "Hour of Day (Europe/Copenhagen)",
              range = c(-0.5, 23.5),
              dtick = 2
            ),
            yaxis = list(title = "Average Value"),
            shapes = peak_shape,
            showlegend = TRUE
          )
      }
      p
    })
    
    # Download handler for plot
    output$download_plot <- downloadHandler(
      filename = function() {
        sg <- try(selected_building_group(), silent = TRUE)
        if (inherits(sg, "try-error") || is.null(sg) || sg == "") sg <- "no_group"
        paste0("timeseries_", sg, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png")
      },
      content = function(file) {
        p <- try(plotly_build(output$ts_plot), silent = TRUE)
        if (!inherits(p, "try-error") && !is.null(p)) {
          tryCatch(
            {
              save_image(p, file, width = 1200, height = 700)
            },
            error = function(e) {
              png(file, width = 1200, height = 700, res = 100)
              plot(1, type = "n", xlab = "", ylab = "", main = "Error: Plotly export failed.\nInstall 'kaleido' package.")
              dev.off()
            }
          )
        } else {
          png(file, width = 800, height = 600)
          plot.new()
          text(0.5, 0.5, "No data to plot", cex = 2)
          dev.off()
        }
      }
    )
  })
}