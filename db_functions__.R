# db_functions.R

# Example: Get KPI Data for Tab 1
get_kpi_data <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT 
      COUNT(DKT_NO) as TOTAL_DOCKETS,
      SUM(CASE WHEN DKT_STAT = 'P' THEN 1 ELSE 0 END) as PENDING,
      SUM(CASE WHEN DKT_STAT = 'S' THEN 1 ELSE 0 END) as RESOLVED,
      SUM(CASE WHEN DKT_STAT = 'F' THEN 1 ELSE 0 END) as FAILED,
      -- Add more KPIs here based on your DKT_STAT mapping
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
  ", date_from, date_to)
  
  dbGetQuery(con, query)
}

# Example: Get Chart Data (Status Distribution)
get_status_dist <- function(con) {
  query <- "
    SELECT DKT_STAT, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    GROUP BY DKT_STAT
  "
  dbGetQuery(con, query)
}


# --- db_functions.R ---

# 1. Get KPI Cards Data
get_kpi_tab1 <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT 
      COUNT(DKT_NO) as TOTAL,
      SUM(CASE WHEN DKT_STAT = 'P' THEN 1 ELSE 0 END) as PENDING,
      SUM(CASE WHEN DKT_STAT = 'S' THEN 1 ELSE 0 END) as RESOLVED,
      SUM(CASE WHEN DKT_STAT = 'F' THEN 1 ELSE 0 END) as FAILED,
      SUM(CASE WHEN DKT_STAT = 'R' THEN 1 ELSE 0 END) as REOPENED,
      SUM(CASE WHEN (LAST_TRACK_SL_NO = 0 OR LAST_TRACK_SL_NO IS NULL) AND DKT_STAT != 'S' THEN 1 ELSE 0 END) as UNASSIGNED,
      SUM(CASE WHEN DKT_STAT = 'A' THEN 1 ELSE 0 END) as IN_PROGRESS,
      ROUND(AVG(CASE WHEN DKT_STAT != 'S' THEN SYSDATE - DKT_DT END), 1) as AVG_AGE,
      ROUND(AVG(CASE WHEN DKT_STAT = 'S' THEN MOD_DT - DKT_DT END), 1) as AVG_RES_TIME
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}

# 2. Get Status Distribution (Donut Chart)
get_status_dist <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT DKT_STAT, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
    GROUP BY DKT_STAT
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}

# 3. Get Daily Creation Trend (Line Chart)
get_daily_trend <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT TRUNC(DKT_DT) as DAY, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
    GROUP BY TRUNC(DKT_DT)
    ORDER BY TRUNC(DKT_DT)
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}

# 4. Get Aged Dockets (Table at the bottom)
get_aged_dockets <- function(con, age_days = 7) {
  query <- sprintf("
    SELECT DKT_NO, DKT_DT, DKT_BY, PROBLEM_DESC, DKT_STAT, 
           ROUND(SYSDATE - DKT_DT, 1) as AGE_DAYS
    FROM sut_iss_rep_hdr
    WHERE DKT_STAT != 'S' 
      AND (SYSDATE - DKT_DT) > %d
    ORDER BY AGE_DAYS DESC
  ", age_days)
  return(dbGetQuery(con, query))
}