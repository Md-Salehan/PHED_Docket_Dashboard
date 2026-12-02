# --- queries/tab1_queries.R ---


# Get Data for Sparkline Numbers
get_sparkline_data <- function(con) {
  query <- "
    SELECT
      SUM(CASE WHEN TRUNC(DKT_DT) = TRUNC(SYSDATE) THEN 1 ELSE 0 END) as CREATED_TODAY,
      SUM(CASE WHEN DKT_DT >= TRUNC(SYSDATE) - 6
  AND DKT_DT <  TRUNC(SYSDATE) + 1 THEN 1 ELSE 0 END) as CREATED_WEEK,
      SUM(CASE WHEN DKT_DT >= TRUNC(SYSDATE) - 29
  AND DKT_DT <  TRUNC(SYSDATE) + 1 THEN 1 ELSE 0 END) as CREATED_MONTH,
      SUM(CASE WHEN DKT_STAT = 'S' AND MOD_DT >= TRUNC(SYSDATE) - 29
  AND MOD_DT <  TRUNC(SYSDATE) + 1 THEN 1 ELSE 0 END) as RESOLVED_MONTH
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TRUNC(SYSDATE) - 29 AND DKT_DT <  TRUNC(SYSDATE) + 1 
  "
  return(dbGetQuery(con, query))
}


# Get Daily Creation Trend (Line Chart & Sparklines)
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

# Get KPI Cards Data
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


get_kpi_records <- function(con, date_from, date_to, status_filter) {
  # If status_filter is "TOTAL", we don't filter by status
  status_clause <- if (status_filter == "TOTAL") {
    "1=1"
  } else {
    sprintf("DKT_STAT = '%s'", status_filter)
  }
  
  query <- sprintf("
    SELECT *
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
      AND %s
    ORDER BY DKT_DT DESC
  ", date_from, date_to, status_clause)
  
  return(dbGetQuery(con, query))
}

# Combined Daily Creation and Resolution (Grouped Bar Chart)
get_combined_trend_dynamic <- function(con, date_from, date_to) {
  query <- sprintf("
    WITH DateParams AS (
      SELECT TO_DATE('%s', 'YYYY-MM-DD') as START_DT, 
             TO_DATE('%s', 'YYYY-MM-DD') as END_DT 
      FROM DUAL
    ),
    TrendData AS (
      SELECT 
        CASE 
          WHEN (END_DT - START_DT) > 30 THEN TO_CHAR(TRUNC(DKT_DT, 'MM'), 'YYYY-MM')
          ELSE TO_CHAR(TRUNC(DKT_DT), 'YYYY-MM-DD')
        END as GRP_DATE,
        'Created' as TYPE, 
        COUNT(*) as COUNT
      FROM sut_iss_rep_hdr, DateParams
      WHERE DKT_DT >= START_DT AND DKT_DT <= END_DT
      GROUP BY 
        CASE 
          WHEN (END_DT - START_DT) > 30 THEN TO_CHAR(TRUNC(DKT_DT, 'MM'), 'YYYY-MM')
          ELSE TO_CHAR(TRUNC(DKT_DT), 'YYYY-MM-DD')
        END
        
      UNION ALL
      
      SELECT 
        CASE 
          WHEN (END_DT - START_DT) > 30 THEN TO_CHAR(TRUNC(MOD_DT, 'MM'), 'YYYY-MM')
          ELSE TO_CHAR(TRUNC(MOD_DT), 'YYYY-MM-DD')
        END as GRP_DATE,
        'Resolved' as TYPE, 
        COUNT(*) as COUNT
      FROM sut_iss_rep_hdr, DateParams
      WHERE DKT_STAT = 'S' 
        AND MOD_DT >= START_DT AND MOD_DT <= END_DT
      GROUP BY 
        CASE 
          WHEN (END_DT - START_DT) > 30 THEN TO_CHAR(TRUNC(MOD_DT, 'MM'), 'YYYY-MM')
          ELSE TO_CHAR(TRUNC(MOD_DT), 'YYYY-MM-DD')
        END
    )
    SELECT GRP_DATE as DAY, TYPE, COUNT
    FROM TrendData
    ORDER BY DAY
  ", date_from, date_to)
  
  return(dbGetQuery(con, query))
}

# Get Status Distribution (Donut Chart)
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


# Get Daily Resolution Trend (for the 4th sparkline)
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

# Get Aged Dockets (Table at the bottom)
get_aged_dockets <- function(con, age_days = 7) {
  query <- sprintf("
    SELECT DKT_NO, DKT_DT, DKT_BY, PROBLEM_DESC, DKT_STAT, 
           ROUND(SYSDATE - DKT_DT, 1) as AGE_DAYS
    FROM sut_iss_rep_hdr
    WHERE DKT_STAT = 'P' 
      AND (SYSDATE - DKT_DT) > %d
    ORDER BY AGE_DAYS DESC
  ", age_days)
  return(dbGetQuery(con, query))
}



# 7. Daily Creation (for Bar Chart)
get_daily_creation_bar <- function(con, days) {
  query <- sprintf("
    SELECT TO_CHAR(TRUNC(DKT_DT), 'YYYY-MM-DD') as DAY, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TRUNC(SYSDATE) - %d
    GROUP BY TRUNC(DKT_DT)
    ORDER BY TRUNC(DKT_DT)
  ", days)
  return(dbGetQuery(con, query))
}

# 8. Daily Resolution (for Bar Chart)
get_daily_resolution_bar <- function(con, days) {
  query <- sprintf("
    SELECT TO_CHAR(TRUNC(MOD_DT), 'YYYY-MM-DD') as DAY, COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_STAT = 'S' 
      AND MOD_DT >= TRUNC(SYSDATE) - %d
    GROUP BY TRUNC(MOD_DT)
    ORDER BY TRUNC(MOD_DT)
  ", days)
  return(dbGetQuery(con, query))
}

# 9. Module Distribution
get_module_dist <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT 
      NVL(DKT_MOD_ID, 'Unassigned') as MODULE_NAME, 
      COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
    GROUP BY DKT_MOD_ID
    ORDER BY COUNT DESC
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}

# 10. Sub-division Distribution
get_subdiv_dist <- function(con, date_from, date_to) {
  query <- sprintf("
    SELECT 
      NVL(SUB_DIV_CD, 'Unassigned') as SUB_DIV, 
      COUNT(*) as COUNT
    FROM sut_iss_rep_hdr
    WHERE DKT_DT >= TO_DATE('%s', 'YYYY-MM-DD') 
      AND DKT_DT <= TO_DATE('%s', 'YYYY-MM-DD')
    GROUP BY SUB_DIV_CD
    ORDER BY COUNT DESC
  ", date_from, date_to)
  return(dbGetQuery(con, query))
}


