# --- R/helpers.R ---

#' Fill missing dates with 0s for Bar Charts / Line Charts
#' @param df A dataframe with columns DAY (character YYYY-MM-DD) and COUNT
#' @param start_date A Date object
#' @param end_date A Date object
# fill_missing_dates <- function(df, start_date, end_date) {
  
#   # Generate a complete sequence of dates
#   all_dates <- data.frame(
#     DAY = format(seq(as.Date(start_date), as.Date(end_date), by = "day"), "%Y-%m-%d")
#   )
  
#   # If the incoming dataframe is empty, create a dummy one with the right columns
#   if (nrow(df) == 0) {
#     df <- data.frame(DAY = character(), COUNT = numeric())
#   }
  
#   # Ensure the DAY column from Oracle (which might be a Date object) is converted to character
#   # to match all_dates for the merge.
#   df$DAY <- as.character(df$DAY)
  
#   # Merge with actual data
#   merged <- merge(all_dates, df, by = "DAY", all.x = TRUE)
  
#   # Replace NA counts with 0
#   merged$COUNT[is.na(merged$COUNT)] <- 0
  
#   return(merged)
# }
fill_missing_dates_grouped <- function(df, start_date, end_date) {
  # Determine if we are dealing with Monthly or Daily data
  is_monthly <- (as.Date(end_date) - as.Date(start_date)) > 30
  
  if (is_monthly) {
    all_dates <- data.frame(
      DAY = format(seq(as.Date(start_date), as.Date(end_date), by = "month"), "%Y-%m")
    )
  } else {
    all_dates <- data.frame(
      DAY = format(seq(as.Date(start_date), as.Date(end_date), by = "day"), "%Y-%m-%d")
    )
  }
  
  # Handle Empty Dataframe safely
  if (nrow(df) == 0) {
    # If completely empty, return a zeroed-out structure for BOTH types
    df <- data.frame(DAY = character(), TYPE = character(), COUNT = numeric())
  } else {
    df$DAY <- as.character(df$DAY)
  }
  
  # 🔥 THE FIX: Force BOTH types to exist in the combinations
  types <- c("Created", "Resolved") 
  all_combos <- expand.grid(DAY = all_dates$DAY, TYPE = types, stringsAsFactors = FALSE)
  
  # Merge and fill missing counts with 0
  merged <- merge(all_combos, df, by = c("DAY", "TYPE"), all.x = TRUE)
  merged$COUNT[is.na(merged$COUNT)] <- 0
  
  return(merged)
}

#' Generate a clean Plotly Sparkline
#' @param color Hex color string
#' @param data_vector Numeric vector of values
create_sparkline <- function(color, data_vector) {
  # Handle Empty Data
  if (length(data_vector) == 0 || all(is.na(data_vector))) {
    return(
      plotly_empty(type = "scatter", mode = "lines") %>%
        layout(
          xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
          margin = list(l = 0, r = 0, b = 0, t = 0),
          annotations = list(
            text = "No Data", showarrow = FALSE,
            xref = "paper", yref = "paper", x = 0.5, y = 0.5,
            font = list(size = 12, color = "grey")
          )
        )
    )
  }
  
  # Handle Single Data Point (Plotly won't draw a line with 1 point)
  if (length(data_vector) == 1) {
    data_vector <- c(data_vector, data_vector) 
  }
  
  # Render normal sparkline
  plot_ly(x = 1:length(data_vector), y = data_vector, type = 'scatter', mode = 'lines', 
          fill = 'tozeroy', fillcolor = paste0(color, "33"),
          line = list(color = color, width = 2)) %>%
    layout(
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
      margin = list(l = 0, r = 0, b = 0, t = 0), 
      showlegend = FALSE, hovermode = FALSE 
    )
}