# app.R

# 1. Load Core Settings & Libraries
source("global.R")

# 2. Load Helpers & Utilities
source("R/helpers.R") 

# 3. Load All Queries
source("queries/common_queries.R")
source("queries/tab1_queries.R")
# source("queries/tab2_queries.R")
# source("queries/tab3_queries.R")
# source("queries/tab4_queries.R")

# 4. Load Modules (UI & Server)
source("mod/mod_filter_bar.R")
source("mod/mod_tab1_overview.R")
# source("mod/mod_tab2_user.R")
# source("mod/mod_tab3_module.R")
# source("mod/mod_tab4_jobsheet.R")

ui <- bs4DashPage(
  header = bs4DashNavbar(title = "PHED Docket Dashboard"),
  
  # CORRECTED SIDEBAR SYNTAX
  sidebar = bs4DashSidebar(
    bs4SidebarMenu(
      bs4SidebarMenuItem("Executive Overview", tabName = "tab1", icon = icon("chart-pie")),
      bs4SidebarMenuItem("User Performance", tabName = "tab2", icon = icon("users")),
      bs4SidebarMenuItem("Module Analysis", tabName = "tab3", icon = icon("layer-group")),
      bs4SidebarMenuItem("Job Sheet Analytics", tabName = "tab4", icon = icon("file-invoice"))
    )
  ),
  
  body = bs4DashBody(
    bs4TabItems(
      bs4TabItem(tabName = "tab1", tab1UI("tab1"))
      # bs4TabItem(tabName = "tab2", tab2UI("tab2")),  # Uncomment as you build them
      # bs4TabItem(tabName = "tab3", tab3UI("tab3")),
      # bs4TabItem(tabName = "tab4", tab4UI("tab4"))
    )
  )
)

server <- function(input, output, session) {
  # Establish ONE database connection for the whole app
  con <- get_db_connection()
  onStop(function() dbDisconnect(con))

  df <- get_test_data(con)
  # print(df)
  
  # Initialize Tab Modules
  tab1Server("tab1", con)
  # tab2Server("tab2", con)
  # tab3Server("tab3", con)
  # tab4Server("tab4", con)
}

shinyApp(ui, server)