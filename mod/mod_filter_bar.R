# --- mod/mod_filter_bar.R ---
library(lubridate) # Ensure lubridate is loaded for %m-%

filterBarUI <- function(id) {
  ns <- NS(id)
  bs4Card(
    title = "Global Filters", status = "primary", solidHeader = TRUE, width = 12, collapsible = TRUE,
    fluidRow(
      # Set default to 6 months ago
      column(3, dateInput(ns("date_from"), "Date From", value = Sys.Date() %m-% months(6))),
      column(3, dateInput(ns("date_to"), "Date To", value = Sys.Date())),
      column(3, selectInput(ns("fy"), "FY", choices = c("2023-24", "2024-25"))),
      column(3, 
             br(),
             actionButton(ns("apply"), "Apply Filters", class = "btn-primary"),
             actionButton(ns("reset"), "Reset", class = "btn-default")
      )
    )
  )
}

filterBarServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Reset logic
    observeEvent(input$reset, {
      # Reset back to 6 months ago
      updateDateInput(session, "date_from", value = Sys.Date() %m-% months(6))
      updateDateInput(session, "date_to", value = Sys.Date())
    })
    
    # Return the reactive filters when "Apply" is clicked
    # Note: ignoreNULL = FALSE means it loads immediately on app start
    eventReactive(input$apply, {
      list(
        date_from = format(input$date_from, "%Y-%m-%d"),
        date_to = format(input$date_to, "%Y-%m-%d"),
        fy = input$fy
      )
    }, ignoreNULL = FALSE)
  })
}