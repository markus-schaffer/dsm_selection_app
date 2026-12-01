#' Data Module UI
#'
#' Creates the UI for the data selection module including parallel coordinates
#' plot and hierarchical data table with download functionality.
#'
#' @param id Module namespace ID
#' @return UI elements for the data module
#' @export
data_module_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      box(
        title = "Parallel Coordinates Plot",
        status = "info",
        solidHeader = TRUE,
        width = 12,
        collapsible = TRUE,
        plotlyOutput(ns("parcoords"), height = "400px"),
        tags$p(
          style = "font-size: 12px; margin-top: 10px;",
          icon("info-circle"),
          " Drag on axes to filter data. If a record is excluded, all related records from the same Building Group are removed."
        )
      )
    ),
    fluidRow(
      box(
        title = "Hierarchical Records Table",
        status = "success",
        solidHeader = TRUE,
        width = 12,
        collapsible = TRUE,
        fluidRow(
          column(
            3,
            selectInput(
              ns("dt_page_length"),
              "Rows per page:",
              choices = c(10, 25, 50, 100),
              selected = 25
            )
          )
        ),
        DTOutput(ns("records_table")),
        tags$p(
          style = "font-size: 12px; margin-top: 10px;",
          icon("mouse-pointer"),
          " Click a merged group cell to highlight all rows in that group. Click a row to select its Building Group for time series analysis."
        ),
        div(
          style = "text-align: right; margin-top: 10px;",
          downloadButton(ns("download_data"), "Download Data (CSV)", icon = icon("download"))
        )
      )
    )
  )
}

#' Data Module Server
#'
#' Handles the server logic for the data selection module including parallel
#' coordinates filtering, hierarchical table display, and data downloads.
#'
#' @param id Module namespace ID
#' @param selected_zones Reactive value containing selected zone IDs
#' @param hierarchical_data data.table with hierarchical records
#' @param parcols Character vector of column names for parallel coordinates
#' @return List of reactives: filtered_records, selected_building_group
#' @export
data_module_server <- function(id, selected_zones, hierarchical_data, parcols) {
  moduleServer(id, function(input, output, session) {
    
    # Track active constraints from parallel coordinates
    active_constraints <- reactiveVal(list())
    
    # Prepare data for parallel coordinates plot
    parcoords_df <- reactive({
      df <- hierarchical_data()$group_data
 
      if (is.null(df) || nrow(df) == 0) return(NULL)

      # Check if configured parallel coordinates columns exist in the data
      missing_cols <- setdiff(parcols, names(df))
      if (length(missing_cols) > 0) {
        showNotification(
          paste("Parallel coordinates columns not found in data:", 
                paste(missing_cols, collapse = ", "), 
                "\nPlease update 'parcols' in global.R to match your database schema."),
          type = "error",
          duration = 10
        )
        return(NULL)
      }
      
      df_copy <- copy(df)
      
      # Handle ordinal factors if they exist
      # Assume last column in parcols might be ordinal/categorical
    #   last_col <- parcols[length(parcols)]
    #   if (is.factor(df_copy[[last_col]]) || is.character(df_copy[[last_col]])) {
    #     factor_col_name <- paste0(last_col, "_num")
    #     df_copy[[factor_col_name]] <- as.numeric(as.factor(df_copy[[last_col]]))
    #   }
    
      df
   })
    
    # Render parallel coordinates plot
    output$parcoords <- renderPlotly({
      df <- parcoords_df()
      if (is.null(df) || nrow(df) == 0) {
        return(plot_ly() |> layout(title = "Select one or more Zones on the Map tab"))
      }
      
      # Prettify at render time so filtering/join logic continues to use raw
      # column names while all UI labels share the same central formatter.
      safe_range <- function(x) {
        vals <- x[is.finite(x)]
        if (length(vals) == 0) c(0, 0) else range(vals)
      }

      dims <- lapply(parcols, function(col_name) {
        col_data <- df[[col_name]]
        label <- prettify_names(col_name)

        if (is.factor(col_data) || is.character(col_data) || is.logical(col_data)) {
          factor_col_name <- paste0(col_name, "_num")
          if (factor_col_name %in% names(df)) {
            numeric_values <- df[[factor_col_name]]
            list(
              label = label,
              values = numeric_values,
              tickvals = sort(unique(numeric_values)),
              ticktext = if (is.factor(col_data)) levels(col_data)[sort(unique(numeric_values))] else sort(unique(as.character(col_data))),
              range = safe_range(numeric_values)
            )
          } else {
            list(label = label, values = as.numeric(as.factor(col_data)), range = c(1, length(unique(col_data))))
          }
        } else {
          list(label = label, values = col_data, range = safe_range(col_data))
        }
      })
      
      # Use first column for color scale
      first_col <- parcols[1]
    
      
      
      plot_ly(df, type = 'parcoords',
              line = list(color = df[[first_col]], showscale = TRUE, colorscale='Viridis'),
              dimensions = dims,
              source = "parcoords_source"
      )       |>
        layout(
          margin = list(l = 50, r = 50, t = 130, b = 30),
          font = list(size = 10)  # Smaller font for labels
        ) |>
        # plotly::parcoords has no native label angle option; rotate post-render.
        htmlwidgets::onRender("
          function(el, x) {
            function rotateParcoordsLabels() {
              var labels = new Set();
              (x.data || []).forEach(function(trace) {
                if (trace.type === 'parcoords' && trace.dimensions) {
                  trace.dimensions.forEach(function(dim) {
                    if (dim.label !== undefined && dim.label !== null) {
                      labels.add(String(dim.label));
                    }
                  });
                }
              });

              var textNodes = el.querySelectorAll('.parcoords text');
              textNodes.forEach(function(node) {
                var txt = (node.textContent || '').trim();
                if (!labels.has(txt)) return;
                var box = node.getBBox();
                // Pivot at the TOP-center of the label's bbox (not the
                // vertical center) so rotated text starts right above the
                // axis and fans outward/upward instead of stretching down
                // into the plot area.
                var cx = box.x + (box.width / 2);
                var cy = box.y;
                node.setAttribute('text-anchor', 'end');
                node.setAttribute('transform', 'rotate(-45 ' + cx + ' ' + cy + ')');
              });
            }

            rotateParcoordsLabels();
            el.on('plotly_afterplot', rotateParcoordsLabels);
          }
        ") |>
        event_register("plotly_restyle")
      
    })
    
    # Handle plotly_restyle events for constraint updates
    observe({
      event <- event_data("plotly_restyle", source = "parcoords_source")
      
      if (is.null(event)) {
        return()
      }
      
      # Extract event structure
      event_data_obj <- event[[1]]
      
      # Get current constraints
      constraints <- active_constraints()
      
      # Column names for parallel coordinates
      col_names <- parcols
      
      # Process each dimension
      for (i in seq_along(col_names)) {
        constraint_key <- paste0("dimensions[", i - 1, "].constraintrange")
        
        # Check if this dimension was updated in the event
        if (constraint_key %in% names(event_data_obj)) {
          col_name <- col_names[i]
          
          # Extract and parse the constraint
          raw_constraint <- event_data_obj[[constraint_key]]
          parsed_constraint <- extract_constraint_range(raw_constraint)
          
          if (is.null(parsed_constraint)) {
            # Remove constraint
            constraints[[col_name]] <- NULL
          } else {
            # Add/update constraint
            constraints[[col_name]] <- parsed_constraint
          }
        }
      }
      
      # Store updated constraints
      active_constraints(constraints)
    })
    
    # Apply filters based on parallel coordinates constraints
    filtered_records <- reactive({
      base_df <- hierarchical_data()$group_data
      if (nrow(base_df) == 0) return(base_df)
      
      # Get active constraints
      constraints <- active_constraints()
      
      # If no constraints are set, return base data
      if (length(constraints) == 0) return(base_df)
      
      # Create a copy and add numeric encodings for factor/character columns
      temp_df <- copy(base_df)
      
      # Add numeric encodings for any factor/character columns in parcols
      for (col_name in parcols) {
        if (col_name %in% names(temp_df)) {
          col_data <- temp_df[[col_name]]
          if (is.factor(col_data) || is.character(col_data)) {
            factor_col_name <- paste0(col_name, "_num")
            temp_df[[factor_col_name]] <- as.numeric(as.factor(col_data))
          }
        }
      }
      
      # Apply each constraint dynamically
      for (col_name in names(constraints)) {
        lo <- constraints[[col_name]][1]
        hi <- constraints[[col_name]][2]
        
        # Determine which column to filter on
        filter_col <- col_name
        
        # If this is a factor/character column, use the numeric encoding
        if (col_name %in% names(temp_df)) {
          col_data <- temp_df[[col_name]]
          if (is.factor(col_data) || is.character(col_data)) {
            filter_col <- paste0(col_name, "_num")
          }
        }
        
        # Apply the filter using data.table syntax
        if (filter_col %in% names(temp_df)) {
          temp_df <- temp_df[get(filter_col) >= lo & get(filter_col) <= hi]
        }
      }
      
      # Building group exclusion logic:
      # If any record in a building group was filtered out, exclude the entire group
      
      # Get original counts per building group
      orig_counts <- base_df[, .(orig_n = .N), by = bldg_group]
      
      # Get filtered counts per building group
      filt_counts <- temp_df[, .(filt_n = .N), by = bldg_group]
      
      # Join and find groups where all records passed the filter
      counts_merged <- merge(orig_counts, filt_counts, by = "bldg_group", all.x = TRUE)
      counts_merged[is.na(filt_n), filt_n := 0]
      
      # Keep only building groups where all records passed (orig_n == filt_n)
      kept_bgs <- counts_merged[orig_n == filt_n, bldg_group]
      
      # Return full records for kept building groups only
      result <- base_df[bldg_group %in% kept_bgs]
      
      return(result)
    })
    
    # Render hierarchical records table
    output$records_table <- renderDT({
      df <- filtered_records()
      if (nrow(df) == 0) {
        if(length(selected_zones()) == 0){
          msg <- "No Zone selected."
        } else {
          msg <- "All records were filtered out by the parallel coordinates selection."
        }
        return(datatable(data.frame(Message = msg), options = list(dom = "t")))
      }
      
      epc_col <- if ("epc_label_id" %in% names(df)) "epc_label_id" else "epc_bldg_id"
      hierarchy_cols <- c(
        "sub_zone", "bldg_group", "shm_id", "building_id_hash", epc_col,
        "avg_daily_kwh", "peak_contribution", "bldg_type"
      )

      kpi_cols <- setdiff(parcols, c("avg_daily_kwh", "peak_contribution", "bldg_type"))
      available_kpis <- kpi_cols[kpi_cols %in% names(df)]

      # Investigation note:
      # - parcols in global.R currently matches the live schema names
      #   (e.g. bldg_type, win_conductance_share), so this is not caused by a
      #   stale pre-rename parcols entry.
      # - The practical failure mode is that df can still carry duplicate
      #   column names after upstream merge/rename work; selecting by name from
      #   a data.table with duplicate names can return duplicated columns and
      #   break DT's internal colnames/escape validation.
      # Combine columns
      display_cols <- unique(c(hierarchy_cols, available_kpis))
      
      # Select only existing columns, defensively de-duplicated.
      existing_cols <- unique(display_cols[display_cols %in% names(df)])
      
      dat <- df[, ..existing_cols]
      # Extra safety: ensure no duplicate column names survived.
      dat <- dat[, .SD, .SDcols = unique(names(dat))]
      sort_cols <- c("sub_zone", "bldg_group", "shm_id", "building_id_hash", epc_col)
      sort_cols <- sort_cols[sort_cols %in% names(dat)]
      if (length(sort_cols) > 0) {
        data.table::setorderv(dat, cols = sort_cols)
      }

      # Prettify at render time so the same formatter is reused across
      # tables and plots without renaming the underlying data columns.
      col_labels <- prettify_names(names(dat))

      numeric_cols <- names(dat)[sapply(dat, is.numeric)]
      pct_cols <- intersect("peak_contribution", numeric_cols)
      round_cols   <- setdiff(numeric_cols, pct_cols)

      # rowsGroup column indices (0-based):
      #   0 sub_zone | 1 bldg_group | 2 SHM ID | 3 Bldg ID | 4 EPC ID |
      #   5 Daily Energy Use | 6 Peak Contribution | 7 Bldg Type | 8+ KPIs
      # Merge sub_zone, bldg_group, SHM ID, Daily Energy Use, and
      # Peak Contribution so that rows sharing the same meter are visually
      # consolidated into a single spanning cell.
      # Create datatable with rowsGroup - merge SHM-level columns
      dtable <- datatable(
        as.data.frame(dat),
        colnames = col_labels,
        selection = "single",
        rownames = FALSE,
        escape = FALSE,
        options = list(
          pageLength = as.integer(input$dt_page_length),
          scrollX = TRUE,
          dom = 'tip',
          order = list(list(0, 'asc'), list(1, 'asc'), list(2, 'asc'), list(3, 'asc'), list(4, 'asc')),
          rowsGroup = list(0, 1, 2, 5, 6),
          drawCallback = JS("
            function(settings) {
              var api = this.api();
              var table = $(api.table().node());
              
              // Remove previous click handlers
              table.off('click', 'td[rowspan]');
              
              // Add click handler to merged cells
              table.on('click', 'td[rowspan]', function() {
                var cell = $(this);
                var rowspan = parseInt(cell.attr('rowspan'));
                var row = cell.closest('tr');
                
                // Get all rows in this group
                var rows = api.rows({page: 'current'}).nodes();
                var startIdx = $(rows).index(row);
                
                // Toggle selection
                var isSelected = cell.hasClass('group-selected');
                
                // Clear all previous selections
                $('td.group-selected').removeClass('group-selected');
                $('tr.group-highlight').removeClass('group-highlight');
                
                if (!isSelected) {
                  // Select this group
                  cell.addClass('group-selected');
                  
                  // Highlight all rows in the group
                  for (var i = startIdx; i < startIdx + rowspan; i++) {
                    $(rows[i]).addClass('group-highlight');
                  }
                }
              });
            }
          ")
        )
      )
      
      # Apply column formatting:
      # - Peak contribution is stored as fraction (0..1) → display as percentage
      # - All other numeric columns → round to 2 decimal places
      if (length(pct_cols) > 0) {
        dtable <- dtable |> formatPercentage(columns = pct_cols, digits = 1)
      }
      if (length(round_cols) > 0) {
        dtable <- dtable |> formatRound(columns = round_cols, digits = 2)
      }
      
      # Add the rowsGroup plugin dependency
      path <- "www"
      dep <- htmltools::htmlDependency(
        "RowsGroup", "2.0.0",
        path, 
        script = "dataTables.rowsGroup.js"
      )
      
      dtable$dependencies <- c(dtable$dependencies, list(dep))
      dtable
    })
    
    # Track selected building group from table row selection
    selected_building_group_from_dt <- reactive({
      req(input$records_table_rows_selected)
      df <- filtered_records()
      if (nrow(df) == 0) return(NULL)
      
      # Reorder the df to match the DT order before selecting the row
      epc_col <- if ("epc_label_id" %in% names(df)) "epc_label_id" else "epc_bldg_id"
      sort_cols <- c("sub_zone", "bldg_group", "shm_id", "building_id_hash", epc_col)
      sort_cols <- sort_cols[sort_cols %in% names(df)]
      dat <- copy(df)
      if (length(sort_cols) > 0) {
        data.table::setorderv(dat, cols = sort_cols)
      }
      
      return(dat[input$records_table_rows_selected, bldg_group])
    })
    
    # Download handler for filtered data
    output$download_data <- downloadHandler(
      filename = function() {
        paste0("filtered_records_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
      },
      content = function(file) {
        fwrite(filtered_records(), file)
      }
    )
    
    # Return reactive values for use by other modules
    return(list(
      filtered_records = filtered_records,
      selected_building_group = selected_building_group_from_dt
    ))
  })
}
