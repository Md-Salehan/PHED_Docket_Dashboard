# --- queries/common_queries.R ---

# Get list of Modules for filter dropdowns
get_module_list <- function(con) {
  query <- "SELECT DISTINCT MODULE_NAME FROM sut_module_mst ORDER BY MODULE_NAME"
  return(dbGetQuery(con, query))
}

# Get list of Users for filter dropdowns
get_user_list <- function(con) {
  query <- "SELECT USER_ID, USER_NAME FROM sut_user_mst ORDER BY USER_NAME"
  return(dbGetQuery(con, query))
}

get_test_data <- function(con) {
  query <- "SELECT *
            FROM (
              SELECT h.*
              FROM   SUT_ISS_REP_HDR h
              ORDER  BY h.DKT_DT DESC
            )
            WHERE ROWNUM <= 10"
  return(dbGetQuery(con, query))
}