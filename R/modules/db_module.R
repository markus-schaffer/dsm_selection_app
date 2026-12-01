#' Database Connection Module UI
#' @param id Module namespace ID
#' @return UI elements
#' @export
db_module_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(
        6, offset = 3,
        box(
          title = "Database Connection",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          h4(icon("database"), " PostgreSQL Connection Settings"),
          p("Enter your database credentials."),
          hr(),
          textInput(ns("db_host"), "Host:", value = "localhost"),
          numericInput(ns("db_port"), "Port:", value = 5432, min = 1, max = 65535),
          textInput(ns("db_name"), "Database Name:"),
          textInput(ns("db_user"), "Username:"),
          passwordInput(ns("db_password"), "Password:"),
          hr(),
          actionButton(
            ns("connect_btn"),
            "Connect to Database",
            icon = icon("plug"),
            class = "btn-success",
            style = "width: 100%;"
          ),
          hr(),
          h5(icon("info-circle"), " Connection Status"),
          verbatimTextOutput(ns("connection_status"))
        ),
        box(
          title = "Demo Database Setup",
          status = "warning",
          solidHeader = TRUE,
          width = 12,
          p("Connect first, then create demo data."),
          
          # ✅ FIX: always enabled button
          actionButton(
            ns("setup_demo_btn"),
            "Create Demo Database",
            icon = icon("magic"),
            class = "btn-warning",
            style = "width: 100%;"
          ),
          
          hr(),
          verbatimTextOutput(ns("demo_setup_status"))
        )
      )
    )
  )
}

#' Database Connection Module Server
#' @param id Module namespace ID
#' @return list(db_connection, is_connected, reload_zones)
#' @export
db_module_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    db_conn <- reactiveVal(NULL)
    is_connected <- reactiveVal(FALSE)
    connection_message <- reactiveVal("Not connected")
    demo_setup_message <- reactiveVal("Not started")
    
    reload_zones <- reactiveVal(0)
    
    # ✅ CONNECT
    observeEvent(input$connect_btn, {
      
      req(input$db_host, input$db_name, input$db_user)
      
      connection_message("Connecting...")
      
      tryCatch({
        conn <- DBI::dbConnect(
          RPostgres::Postgres(),
          host = input$db_host,
          port = input$db_port,
          dbname = input$db_name,
          user = input$db_user,
          password = input$db_password
        )
        
        DBI::dbGetQuery(conn, "SELECT 1")
        
        db_conn(conn)
        is_connected(TRUE)
        
        connection_message(
          sprintf("Connected!\nHost: %s\nDB: %s", input$db_host, input$db_name)
        )
        
        showNotification("Database connected", type = "message")
        
      }, error = function(e) {
        
        is_connected(FALSE)
        db_conn(NULL)
        
        msg <- paste("Connection failed:", e$message)
        connection_message(msg)
        
        showNotification(msg, type = "error", duration = 10)
      })
    })
    
    output$connection_status <- renderText({
      connection_message()
    })
    
    # ✅ CREATE DEMO DB
    observeEvent(input$setup_demo_btn, {
      
      req(is_connected(), db_conn())
      
      showModal(
        modalDialog(
          title = "Setting up demo database...",
          "Please wait...",
          footer = NULL,
          easyClose = FALSE
        )
      )
      
      # ✅ FIX: no onFlushed
      on.exit(removeModal(), add = TRUE)
      
      tryCatch({
        
        result <- setup_demo_db(db_conn())
        
        demo_setup_message(result$message)
        
        if (isTRUE(result$success)) {
          showNotification(result$message, type = "message", duration = 8)
          
          # trigger downstream updates
          reload_zones(reload_zones() + 1)
          
        } else {
          showNotification(result$message, type = "error", duration = 10)
        }
        
      }, error = function(e) {
        
        msg <- paste("Demo DB failed:", e$message)
        demo_setup_message(msg)
        
        showNotification(msg, type = "error", duration = 10)
      })
      
    })
    
    output$demo_setup_status <- renderText({
      demo_setup_message()
    })
    
    # ✅ CLEANUP
    session$onSessionEnded(function() {
      conn <- db_conn()
      if (!is.null(conn)) {
        try(DBI::dbDisconnect(conn), silent = TRUE)
      }
    })
    
    # ✅ RETURN
    list(
      db_connection = db_conn,
      is_connected = is_connected,
      reload_zones = reload_zones
    )
  })
}