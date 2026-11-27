# global.R
library(shiny)
library(bs4Dash)
library(DBI)
library(ROracle) # or odbc
library(dplyr)
library(plotly)
library(DT)
library(lubridate)

# Database Credentials
DB_HOST     <- "192.168.0.49"
DB_PORT     <- 1521
DB_SID      <- "orcl"
DB_USER     <- "phed_v2"
DB_PASSWORD <- "phed_v2"

# Connect to DB
get_db_connection <- function() {
  dbConnect(
    dbDriver("Oracle"),
    username = DB_USER,
    password = DB_PASSWORD,
    dbname = paste0("(DESCRIPTION=(ADDRESS=(PROTOCOL=tcp)(HOST=", DB_HOST, 
                    ")(PORT=", DB_PORT, "))(CONNECT_DATA=(SID=", DB_SID, ")))")
  )
}