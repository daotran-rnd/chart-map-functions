#' @title Plot Interactive Column Chart (Grouped or Stacked)
#' 
#' @description
#' Generates an interactive column chart. Supports both 
#' non-stacked (default) and stacked layouts with custom color palettes.
#' @author daotq 
#'
#' @param data A data frame containing the variables.
#' @param x_var The unquoted column name for the X-axis (categorical).
#' @param y_var The unquoted column name for the Y-axis (numeric).
#' @param group_var Optional: The unquoted column name for grouping (stacking/side-by-side).
#' @param stacked Logical, if TRUE, columns are stacked. Default is FALSE.
#' @param colors A character vector of hex colors. If NULL, uses theme defaults.
#' @param sort Sort data from highest to lowest columns.
#' @param drop_na_x Remove NA from the summarised data.
#' @export

PlotColumnChart <- function(data, x_var, y_var,
                           group_var = NULL,
                           title = "Column Chart",
                           stacked = TRUE,
                           sort = TRUE,
                           colors = NULL,
                           drop_na_x = TRUE) {
  
  # Setup
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(echarts4r, dplyr, rlang)
  
  # Capture vars
  x_quo <- enquo(x_var)
  y_quo <- enquo(y_var)
  group_quo <- enquo(group_var)
  
  x_nm <- as_name(x_quo)
  y_nm <- as_name(y_quo)
  data_name <- deparse(substitute(data))
  
  has_group <- !quo_is_null(group_quo)
  
  #  Remove NA and summarise data
  df_agg <- data
  if (drop_na_x) {
    df_agg <- df_agg %>% filter(!is.na(!!x_quo))
  }
  
  if (has_group) {
    df_agg <- df_agg %>%
      group_by(!!x_quo, !!group_quo) %>%
      summarise(!!y_nm := sum(!!y_quo, na.rm = TRUE), .groups = "drop")
  } else {
    df_agg <- df_agg %>%
      group_by(!!x_quo) %>%
      summarise(!!y_nm := sum(!!y_quo, na.rm = TRUE), .groups = "drop")
  }
  
  # Sorting
  if (isTRUE(sort)) {
    order_levels <- df_agg %>%
      group_by(!!x_quo) %>%
      summarise(.total_y = sum(.data[[y_nm]], na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(.total_y)) %>%
      pull(!!x_quo)
    
    df_agg <- df_agg %>%
      mutate(!!x_quo := factor(as.character(!!x_quo), levels = as.character(order_levels))) %>%
      arrange(!!x_quo)
  }
  
  # Plot chart
  if (has_group) {
    p <- df_agg %>%
      group_by(!!group_quo) %>%
      e_charts_(x_nm)
    
    if (isTRUE(stacked)) {
      p <- p %>% e_bar_(y_nm, stack = "grp")
    } else {
      p <- p %>% e_bar_(y_nm)
    }
  } else {
    p <- df_agg %>%
      e_charts_(x_nm) %>%
      e_bar_(y_nm)
  }
  
  if (!is.null(colors)) {
    p <- p %>% e_color(colors)
  }
  
  # Styling
  p %>%
    e_tooltip(trigger = "axis", axisPointer = list(type = "shadow")) %>%
    e_title(title, paste("Dataset:", data_name)) %>%
    e_x_axis(axisLabel = list(interval = 0, rotate = 30)) %>%
    e_theme("walden") %>%
    e_legend(bottom = 0) %>%
    e_grid(bottom = "15%") %>%
    e_datazoom(type = "inside")
}
