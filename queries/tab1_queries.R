# --- queries/tab1_queries.R ---

# 1. Get KPI Cards Data
get_kpi_data <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT 
      COUNT(DKT_NO) as TOTAL,
      SUM(CASE WHEN DKT_STAT = 'P' THEN 1 ELSE 0 END) as PENDING,
      SUM(CASE WHEN DKT_STAT = 'S' THEN 1 ELSE 0 END) as RESOLVED,
      SUM(CASE WHEN DKT_STAT = 'R' THEN 1 ELSE 0 END) as REOPENED,
      SUM(CASE WHEN DKT_STAT = 'N' THEN 1 ELSE 0 END) as UNASSIGNED,
      SUM(CASE WHEN DKT_STAT = 'F' THEN 1 ELSE 0 END) as FAILED,

      SUM(CASE WHEN DKT_STAT = 'A' THEN 1 ELSE 0 END) as IN_PROGRESS,
      ROUND(AVG(CASE WHEN DKT_STAT != 'S' THEN SYSDATE - DKT_DT END), 1) as AVG_AGE,
      ROUND(MEDIAN(CASE WHEN DKT_STAT = 'S' THEN MOD_DT - DKT_DT END), 1) as MEDIAN_RES_TIME,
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

# 3. Get Daily Creation Trend (Line Chart & Sparklines)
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

# 4. Get Daily Resolution Trend (for the 4th sparkline)
get_daily_resolutions <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT TRUNC(MOD_DT) as DAY, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_STAT = 'S' 
      AND MOD_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND MOD_DT <= TO_DATE('%s', 'YYYY-MM-DD')
    GROUP BY TRUNC(MOD_DT)
    ORDER BY TRUNC(MOD_DT)
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}

# 5. Get Aged Dockets (Table at the bottom)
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

# 6. Get Data for Sparkline Numbers
get_sparkline_data <- function(con) {
  query <- "
    SELECT
      SUM(CASE WHEN TRUNC(DKT_DT) = TRUNC(SYSDATE) THEN 1 ELSE 0 END) as CREATED_TODAY,
      SUM(CASE WHEN DKT_DT >= TRUNC(SYSDATE, 'IW') THEN 1 ELSE 0 END) as CREATED_WEEK,
      SUM(CASE WHEN DKT_DT >= TRUNC(SYSDATE, 'MM') THEN 1 ELSE 0 END) as CREATED_MONTH,
      SUM(CASE WHEN DKT_STAT = 'S' AND MOD_DT >= TRUNC(SYSDATE, 'MM') THEN 1 ELSE 0 END) as RESOLVED_MONTH
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TRUNC(SYSDATE, 'MM') - 30 
  "
  return(dbGetQuery(con, query))
}