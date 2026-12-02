# --- mod/mod_tab1_overview.R ---

tab1UI <- function(id) {
  ns <- NS(id)
  
  tagList(
    

    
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

    # CALL THE FILTER MODULE HERE
    filterBarUI(ns("global_filters")),
    # -----------------------------------
    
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

    # 3. KPI ACCORDIONS FOR DRILL-DOWN
    br(),
    h4("Docket Records Drill-Down", style = "font-weight: bold; color: #333;"),
    
    bs4Accordion(
        id = ns("acc_dockets"),
        # 1. All Dockets
        bs4AccordionItem(
          title = tagList(icon("folder-open"), " All Dockets"), status = "primary",
          DTOutput(ns("tbl_all"))
        ),
        # 2. Pending Dockets
        bs4AccordionItem(
          title = tagList(icon("clock"), " Pending Dockets"), status = "warning",
          DTOutput(ns("tbl_pending"))
        ),
        # 3. Resolved Dockets
        bs4AccordionItem(
          title = tagList(icon("check"), " Resolved Dockets"), status = "success",
          DTOutput(ns("tbl_resolved"))
        ),
        # 4. Reopened Dockets
        bs4AccordionItem(
          title = tagList(icon("undo"), " Reopened Dockets"), status = "danger",
          DTOutput(ns("tbl_reopened"))
        ),
        # 5. Unassigned Dockets
        bs4AccordionItem(
          title = tagList(icon("user-slash"), " Unassigned Dockets"), status = "secondary",
          DTOutput(ns("tbl_unassigned"))
        ),
        # 6. Failed Dockets
        bs4AccordionItem(
          title = tagList(icon("exclamation-triangle"), " Failed Dockets"), status = "danger",
          DTOutput(ns("tbl_failed"))
        )
      ),
    br(),




    
     # 4. Charts Row
    fluidRow(
      # Left side: Status Distribution
      bs4Card(title = "Status Distribution", status = "primary", width = 4, plotlyOutput(ns("chart_donut"))),
      
      # Right side: Combined Grouped Bar Chart with Custom Controls
      bs4Card(
        title = "Daily / Monthly Trends (Created vs Resolved)",
        status = "primary",
        width = 8,
        fluidRow(
          column(3, 
            selectInput(ns("time_period"), "Quick Select:",
                        choices = c(
                          "Last 7 Days" = 7, 
                          "Last 1 Month" = 30, 
                          "Last 3 Months" = 90, 
                          "Last 6 Months" = 180, 
                          "Last 1 Year" = 365
                        ),
                        selected = 30)
          ),
          column(3, dateInput(ns("trend_start"), "Start Date", value = Sys.Date() - 30)),
          column(3, dateInput(ns("trend_end"), "End Date", value = Sys.Date())),
          column(3, 
                 br(),
                 actionButton(ns("apply_trend"), "Apply", class = "btn-primary", width = "100%")
          )
        ),
        plotlyOutput(ns("chart_combined_trend"), height = "400px")
      )
    ),
    
    # 5. New Horizontal Bar Charts Row
    fluidRow(
      bs4Card(
        title = "Module Distribution", 
        status = "info", 
        width = 6, 
        plotlyOutput(ns("chart_module_dist"))
      ),
      bs4Card(
        title = "Sub-Division Distribution", 
        status = "info", 
        width = 6, 
        plotlyOutput(ns("chart_subdiv_dist"))
      )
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
    
    # 1. CALL THE FILTER MODULE SERVER
    filters <- filterBarServer("global_filters")
    
    # ==========================================
    # KPI CARDS
    # ==========================================
    kpi_data <- reactive({
      req(filters()) 
      get_kpi_data(con, filters()$date_from, filters()$date_to)
    })
    
    output$kpi_total <- renderText({ format(kpi_data()$TOTAL, big.mark = ",") })
    output$kpi_pending <- renderText({ kpi_data()$PENDING })
    output$kpi_resolved <- renderText({ kpi_data()$RESOLVED })
    output$kpi_reopened <- renderText({ kpi_data()$REOPENED })
    output$kpi_unassigned <- renderText({ kpi_data()$UNASSIGNED })
    output$kpi_failed <- renderText({ kpi_data()$FAILED })
    output$kpi_age_median <- renderText({ paste(kpi_data()$MEDIAN_RES_TIME, "d") })
    output$kpi_restime <- renderText({ paste(kpi_data()$AVG_RES_TIME, "d") })
    

        # ==========================================
    # DRILL-DOWN ACCORDIONS (TABLES)
    # ==========================================
    
    # 1. All Dockets
    output$tbl_all <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "TOTAL")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })
    
    # 2. Pending
    output$tbl_pending <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "P")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })
    
    # 3. Resolved
    output$tbl_resolved <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "S")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })
    
    # 4. Reopened
    output$tbl_reopened <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "R")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })
    
    # 5. Unassigned
    output$tbl_unassigned <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "N")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })
    
    # 6. Failed
    output$tbl_failed <- renderDT({
      req(filters())
      df <- get_kpi_records(con, filters()$date_from, filters()$date_to, "F")
      datatable(df, extensions = 'Buttons', 
                options = list(pageLength = 5, scrollX = TRUE, dom = 'Bfrtip',
                               buttons = c('csv', 'excel')), rownames = FALSE)
    })


    # ==========================================
    # TREND ROW (SPARKLINES)
    # ==========================================
    
    # 1. Render the large numbers
    spark_data <- reactive({
      get_sparkline_data(con)
    })
    
    output$txt_created_today <- renderText({ format(spark_data()$CREATED_TODAY, big.mark = ",") })
    output$txt_created_week  <- renderText({ format(spark_data()$CREATED_WEEK, big.mark = ",") })
    output$txt_created_month <- renderText({ format(spark_data()$CREATED_MONTH, big.mark = ",") })
    output$txt_resolved_month<- renderText({ format(spark_data()$RESOLVED_MONTH, big.mark = ",") })
    
    # 2. Render the sparklines (Using global helper functions)
    output$spark_today <- renderPlotly({
      start_d <- Sys.Date() - 2
      df <- get_daily_trend(con, start_d, Sys.Date())
      df <- fill_missing_dates(df, start_d, Sys.Date()) # From helpers.R
      create_sparkline("#007bff", df$COUNT)             # From helpers.R
    })
    
    output$spark_week <- renderPlotly({
      start_d <- Sys.Date() - 7
      df <- get_daily_trend(con, start_d, Sys.Date())
      df <- fill_missing_dates(df, start_d, Sys.Date())
      create_sparkline("#28a745", df$COUNT)
    })
    
    output$spark_month <- renderPlotly({
      start_d <- Sys.Date() - 30
      df <- get_daily_trend(con, start_d, Sys.Date())
      df <- fill_missing_dates(df, start_d, Sys.Date())
      create_sparkline("#ffc107", df$COUNT)
    })
    
    output$spark_resolved <- renderPlotly({
      start_d <- Sys.Date() - 30
      df <- get_daily_resolutions(con, start_d, Sys.Date())
      df <- fill_missing_dates(df, start_d, Sys.Date())
      create_sparkline("#dc3545", df$COUNT)
    })
    
     # ==========================================
    # CHARTS
    # ==========================================
    
    # 1. Donut Chart (Status)
    output$chart_donut <- renderPlotly({
      df <- get_status_dist(con, filters()$date_from, filters()$date_to)
      validate(need(nrow(df) > 0, "No data available for the selected filters."))
      
      plot_ly(df, labels = ~DKT_STAT, values = ~COUNT, type = 'pie', hole = 0.6) %>%
        layout(showlegend = TRUE, margin = list(t = 0, b = 0, l = 0, r = 0))
    })
    
    
    # 4. Module Distribution (Horizontal Bar)
    output$chart_module_dist <- renderPlotly({
      df <- get_module_dist(con, filters()$date_from, filters()$date_to)
      validate(need(nrow(df) > 0, "No data available."))
      
      df <- df[order(df$COUNT), ] 
      
      plot_ly(df, x = ~COUNT, y = ~MODULE_NAME, type = 'bar', orientation = 'h',
              marker = list(color = '#17a2b8')) %>%
        layout(
          xaxis = list(title = "Number of Dockets"),
          yaxis = list(title = ""),
          margin = list(l = 100)
        )
    })
    
    # 5. Sub-Division Distribution (Horizontal Bar)
    output$chart_subdiv_dist <- renderPlotly({
      df <- get_subdiv_dist(con, filters()$date_from, filters()$date_to)
      validate(need(nrow(df) > 0, "No data available."))
      
      # Sort ascending so the largest bar appears at the top
      df <- df[order(df$COUNT), ]
      
      plot_ly(
        df, 
        x = ~COUNT, 
        y = ~SUB_DIV, 
        type = 'bar', 
        orientation = 'h',
        marker = list(color = ~SUB_DIV), 
        text = ~paste("Sub-Div:", SUB_DIV, "<br>Dockets:", COUNT),
        hoverinfo = "text"
      ) %>%
        layout(
          xaxis = list(title = "Number of Dockets"),
          yaxis = list(title = ""),
          margin = list(l = 100),
          showlegend = FALSE 
        )
    })


    # ==========================================
    # COMBINED TREND CHART LOGIC
    # ==========================================
    
    # 1. Dropdown shortcut: Update date inputs when dropdown changes
    observeEvent(input$time_period, {
      days <- as.numeric(input$time_period)
      updateDateInput(session, "trend_start", value = Sys.Date() - days)
      updateDateInput(session, "trend_end", value = Sys.Date())
    })
    
    # 2. Reactive trigger: Only run when "Apply" is clicked
    trend_filters <- eventReactive(input$apply_trend, {
      list(
        start = format(input$trend_start, "%Y-%m-%d"),
        end = format(input$trend_end, "%Y-%m-%d")
      )
    }, ignoreNULL = FALSE)
    
    # 3. Render the chart
    output$chart_combined_trend <- renderPlotly({
      req(trend_filters())
      
      start_d <- trend_filters()$start
      end_d <- trend_filters()$end
      
      # Fetch data using the new dynamic query
      df <- get_combined_trend_dynamic(con, start_d, end_d)
      
      # Fill missing dates/months accurately
      df <- fill_missing_dates_grouped(df, start_d, end_d)
      
      validate(need(nrow(df) > 0, "No data available for the selected range."))
      # print(df)
      plot_ly(
        df, 
        x = ~DAY, 
        y = ~COUNT, 
        color = ~TYPE, 
        type = 'bar',
        colors = c("Created" = "#007bff", "Resolved" = "#28a745"),
        hoverinfo = "text",
        text = ~paste("Date:", DAY, "<br>Type:", TYPE, "<br>Count:", COUNT)
      ) %>%
        layout(
          barmode = 'group',
          xaxis = list(title = "", tickangle = -45),
          yaxis = list(title = "Number of Dockets"),
          legend = list(title = list(text = "<b>Status</b>")),
          margin = list(b = 80)
        )
    })
    
    # ==========================================
    # TABLE
    # ==========================================
    output$tbl_aged <- renderDT({
      df <- get_aged_dockets(con, age_days = 7)
      
      datatable(
        df, 
        options = list(
          pageLength = 5, 
          scrollX = TRUE,
          language = list(emptyTable = "No aged dockets found. Great job!")
        ), 
        rownames = FALSE
      )
    })
  })
}