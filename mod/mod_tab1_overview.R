# --- mod/mod_tab1_overview.R ---

tab1UI <- function(id) {
  ns <- NS(id)
  
  tagList(
    # CALL THE FILTER MODULE HERE
    filterBarUI(ns("global_filters")),
    
    # KPI Cards (Top Row)
    fluidRow(
      bs4ValueBox(value = textOutput(ns("kpi_total")), subtitle = "Total Dockets", icon = icon("folder-open"), color = "primary", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_pending")), subtitle = "Pending", icon = icon("clock"), color = "warning", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_resolved")), subtitle = "Resolved", icon = icon("check"), color = "success", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_reopened")), subtitle = "Reopened", icon = icon("undo"), color = "danger", width = 3)
    ),
    fluidRow(
      bs4ValueBox(value = textOutput(ns("kpi_unassigned")), subtitle = "Unassigned", icon = icon("user-slash"), color = "secondary", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_failed")), subtitle = "Failed", icon = icon("exclamation-triangle"), color = "danger", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_age_median")), subtitle = "Med. Resolution Time", icon = icon("stopwatch"), color = "info", width = 3),
      bs4ValueBox(value = textOutput(ns("kpi_restime")), subtitle = "Avg. Resolution Time", icon = icon("stopwatch"), color = "navy", width = 3)
    ),


     # --- TREND ROW (SPARKLINES) ---
    fluidRow(
      column(3, 
        bs4Card(
          title = "Created Today", status = "white", width = 12, 
          maximizable = FALSE, collapsible = FALSE, closable = FALSE,
          h4(textOutput(ns("txt_created_today")), style = "margin: 0; text-align: center; font-weight: bold;"),
          plotlyOutput(ns("spark_today"), height = "50px")
        )
      ),
      column(3, 
        bs4Card(
          title = "Created This Week", status = "white", width = 12,
          maximizable = FALSE, collapsible = FALSE, closable = FALSE,
          h4(textOutput(ns("txt_created_week")), style = "margin: 0; text-align: center; font-weight: bold;"),
          plotlyOutput(ns("spark_week"), height = "50px")
        )
      ),
      column(3, 
        bs4Card(
          title = "Created This Month", status = "white", width = 12,
          maximizable = FALSE, collapsible = FALSE, closable = FALSE,
          h4(textOutput(ns("txt_created_month")), style = "margin: 0; text-align: center; font-weight: bold;"),
          plotlyOutput(ns("spark_month"), height = "50px")
        )
      ),
      column(3, 
        bs4Card(
          title = "Resolved This Month", status = "white", width = 12,
          maximizable = FALSE, collapsible = FALSE, closable = FALSE,
          h4(textOutput(ns("txt_resolved_month")), style = "margin: 0; text-align: center; font-weight: bold;"),
          plotlyOutput(ns("spark_resolved"), height = "50px")
        )
      )
    ),
    # -----------------------------------


    
    # Charts Row
    fluidRow(
      bs4Card(title = "Status Distribution", status = "primary", width = 4, plotlyOutput(ns("chart_donut"))),
      bs4Card(title = "Daily Creation Trend", status = "primary", width = 8, plotlyOutput(ns("chart_trend")))
    ),
    
    # Aged Dockets Table
    fluidRow(
      bs4Card(
        title = "Aged Dockets (Pending > 7 Days)", 
        status = "danger", 
        width = 12, 
        DTOutput(ns("tbl_aged"))
      )
    )
  )
}

tab1Server <- function(id, con) {
  moduleServer(id, function(input, output, session) {
    
    # CALL THE FILTER MODULE SERVER
    # This captures the list(date_from, date_to, fy) returned by the filter module
    filters <- filterBarServer("global_filters")
    
    # --- KPIs ---
    kpi_data <- reactive({
      # req() ensures we don't run the SQL until filters are applied
      req(filters()) 
      get_kpi_data(con, filters()$date_from, filters()$date_to)
    })

    data <- testQuery(con)
    
    
    output$kpi_total <- renderText({ format(kpi_data()$TOTAL, big.mark = ",") })
    output$kpi_pending <- renderText({ kpi_data()$PENDING })
    output$kpi_resolved <- renderText({ kpi_data()$RESOLVED })
    output$kpi_reopened <- renderText({ kpi_data()$REOPENED })
    output$kpi_unassigned <- renderText({ kpi_data()$UNASSIGNED })
    output$kpi_age_median <- renderText({ kpi_data()$MEDIAN_RES_TIME })
    output$kpi_failed <- renderText({ kpi_data()$FAILED })
    output$kpi_restime <- renderText({ paste(kpi_data()$AVG_RES_TIME, "d") })
    


     # ---TREND ROW (SPARKLINES) LOGIC ---
    
    # 1. Render the large numbers
    spark_data <- reactive({
      get_sparkline_data(con)
    })
    
    output$txt_created_today <- renderText({ format(spark_data()$CREATED_TODAY, big.mark = ",") })
    output$txt_created_week  <- renderText({ format(spark_data()$CREATED_WEEK, big.mark = ",") })
    output$txt_created_month <- renderText({ format(spark_data()$CREATED_MONTH, big.mark = ",") })
    output$txt_resolved_month<- renderText({ format(spark_data()$RESOLVED_MONTH, big.mark = ",") })
    
    # 2. Helper function to create a clean sparkline
    # Helper function to create a clean sparkline
    create_sparkline <- function(color, data_vector) {
      # 1. Handle Empty Data
      if (length(data_vector) == 0 || all(is.na(data_vector))) {
        return(
          plotly_empty(type = "scatter", mode = "lines") %>%
            layout(
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE),
              margin = list(l = 0, r = 0, b = 0, t = 0),
              annotations = list(
                text = "No Data", showarrow = FALSE,
                xref = "paper", yref = "paper", x = 0.5, y = 0.5,
                font = list(size = 12, color = "grey")
              )
            )
        )
      }
      
      # 2. Handle Single Data Point (Plotly won't draw a line with 1 point)
      if (length(data_vector) == 1) {
        data_vector <- c(data_vector, data_vector) # duplicate to draw a flat line
      }
      
      # 3. Render normal sparkline
      plot_ly(x = 1:length(data_vector), y = data_vector, type = 'scatter', mode = 'lines', 
              fill = 'tozeroy', fillcolor = paste0(color, "33"),
              line = list(color = color, width = 2)) %>%
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          margin = list(l = 0, r = 0, b = 0, t = 0), 
          showlegend = FALSE,
          hovermode = FALSE 
        )
    }
    
    # 3. Render the sparklines
    # (For demo purposes, we generate a pseudo-trend using the last 7 days of your daily_trend query)
    output$spark_today <- renderPlotly({
      df <- get_daily_trend(con, Sys.Date() - 7, Sys.Date())
      create_sparkline("#007bff", df$COUNT) # Blue
    })
    
    output$spark_week <- renderPlotly({
      df <- get_daily_trend(con, Sys.Date() - 30, Sys.Date())
      create_sparkline("#28a745", df$COUNT) # Green
    })
    
    output$spark_month <- renderPlotly({
      df <- get_daily_trend(con, Sys.Date() - 90, Sys.Date())
      create_sparkline("#ffc107", df$COUNT) # Yellow
    })
    
    output$spark_resolved <- renderPlotly({
      # Assuming you have a query for resolutions; for now, using creation trend as placeholder
      df <- get_daily_trend(con, Sys.Date() - 90, Sys.Date())
      create_sparkline("#dc3545", df$COUNT) # Red
    })
    # -----------------------------------------



    # --- Charts ---
    output$chart_donut <- renderPlotly({
      df <- get_status_dist(con, filters()$date_from, filters()$date_to)
      plot_ly(df, labels = ~DKT_STAT, values = ~COUNT, type = 'pie', hole = 0.6) %>%
        layout(showlegend = TRUE, margin = list(t = 0, b = 0, l = 0, r = 0))
    })
    
    output$chart_trend <- renderPlotly({
      df <- get_daily_trend(con, filters()$date_from, filters()$date_to)
      plot_ly(df, x = ~DAY, y = ~COUNT, type = 'scatter', mode = 'lines+markers',
              line = list(color = '#007bff', width = 2)) %>%
        layout(xaxis = list(title = ""), yaxis = list(title = "Dockets Created"))
    })
    
    # --- Table ---
    output$tbl_aged <- renderDT({
      df <- get_aged_dockets(con, age_days = 7)
      datatable(df, options = list(pageLength = 5, scrollX = TRUE), rownames = FALSE)
    })
  })
}