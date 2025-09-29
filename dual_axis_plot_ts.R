' Create a dual-axis time series plot
#' 
#' This function creates a ggplot with dual y-axes for comparing two time series
#' with different scales. The left axis shows the primary series, and the right
#' axis shows the secondary series.
#' 
#' @param data A data frame containing the time series data
#' @param date_col Name of the date/time column (unquoted)
#' @param primary_col Name of the primary series column (unquoted)
#' @param secondary_col Name of the secondary series column (unquoted)
#' @param primary_name Label for primary series (default: column name)
#' @param secondary_name Label for secondary series (default: column name)
#' @param primary_color Color for primary series (default: "steelblue")
#' @param secondary_color Color for secondary series (default: "darkred")
#' @param title Plot title
#' @param subtitle Plot subtitle
#' @param x_label X-axis label
#' @param primary_label Left y-axis label
#' @param secondary_label Right y-axis label
#' @param date_breaks Date breaks for x-axis (e.g., "1 month", "3 months")
#' @param date_labels Date format for x-axis (e.g., "%Y-%m", "%b %Y")
#' 
#' @return A ggplot object with dual y-axes
#' 
#' @examples
#' # Example usage:
#' # sample_data <- tibble(
#' #   date = seq(as.Date("2020-01-01"), as.Date("2023-12-01"), by = "month"),
#' #   sales = runif(48, 1000, 5000),
#' #   temperature = runif(48, -10, 35)
#' # )
#' # 
#' # dual_axis_plot(sample_data, date, sales, temperature,
#' #                primary_name = "Sales ($)",
#' #                secondary_name = "Temperature (°C)",
#' #                title = "Sales vs Temperature Over Time")

library(tidyverse)

dual_axis_plot <- function(data, 
                           date_col, 
                           primary_col, 
                           secondary_col,
                           primary_name = NULL,
                           secondary_name = NULL,
                           primary_color = "steelblue",
                           secondary_color = "darkred",
                           title = "Dual-Axis Time Series",
                           subtitle = NULL,
                           x_label = "Date",
                           primary_label = NULL,
                           secondary_label = NULL,
                           date_breaks = "3 months",
                           date_labels = "%b %Y") {
  
  # Convert column names to strings for use in labels
  date_name <- deparse(substitute(date_col))
  primary_col_name <- deparse(substitute(primary_col))
  secondary_col_name <- deparse(substitute(secondary_col))
  
  # Set default labels if not provided
  if (is.null(primary_name)) primary_name <- primary_col_name
  if (is.null(secondary_name)) secondary_name <- secondary_col_name
  if (is.null(primary_label)) primary_label <- primary_name
  if (is.null(secondary_label)) secondary_label <- secondary_name
  
  # Prepare data with proper column selection
  plot_data <- data %>%
    select(date = {{ date_col }}, 
           primary = {{ primary_col }}, 
           secondary = {{ secondary_col }}) %>%
    filter(!is.na(date), !is.na(primary), !is.na(secondary))
  
  # Calculate scaling factor for secondary axis
  primary_range <- range(plot_data$primary, na.rm = TRUE)
  secondary_range <- range(plot_data$secondary, na.rm = TRUE)
  
  # Scale secondary values to primary range
  secondary_scaled <- scales::rescale(plot_data$secondary, 
                                      to = primary_range, 
                                      from = secondary_range)
  
  plot_data$secondary_scaled <- secondary_scaled
  
  # Calculate transformation functions for secondary axis
  scale_factor <- diff(primary_range) / diff(secondary_range)
  offset <- primary_range[1] - secondary_range[1] * scale_factor
  
  # Create the plot
  p <- ggplot(plot_data, aes(x = date)) +
    
    # Primary series (left axis)
    geom_line(aes(y = primary, color = "primary"), 
              linewidth = 1, alpha = 0.8) +
    geom_point(aes(y = primary, color = "primary"), 
               size = 1.5, alpha = 0.7) +
    
    # Secondary series (right axis, using scaled values)
    geom_line(aes(y = secondary_scaled, color = "secondary"), 
              linewidth = 1, alpha = 0.8) +
    geom_point(aes(y = secondary_scaled, color = "secondary"), 
               size = 1.5, alpha = 0.7) +
    
    # Custom color scale
    scale_color_manual(
      name = "Series",
      values = c("primary" = primary_color, "secondary" = secondary_color),
      labels = c("primary" = primary_name, "secondary" = secondary_name)
    ) +
    
    # Primary y-axis (left)
    scale_y_continuous(
      name = primary_label,
      labels = scales::comma_format(),
      # Secondary y-axis (right)
      sec.axis = sec_axis(
        transform = ~ (. - offset) / scale_factor,
        name = secondary_label,
        labels = scales::comma_format()
      )
    ) +
    
    # X-axis formatting
    scale_x_date(
      name = x_label,
      date_breaks = date_breaks,
      date_labels = date_labels,
      expand = expansion(mult = 0.02)
    ) +
    
    # Themes and formatting
    labs(
      title = title,
      subtitle = subtitle
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 12, hjust = 0.5),
      axis.title.y.left = element_text(color = primary_color, size = 11),
      axis.title.y.right = element_text(color = secondary_color, size = 11),
      axis.text.y.left = element_text(color = primary_color),
      axis.text.y.right = element_text(color = secondary_color),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "grey90"),
      panel.grid.major.y = element_line(color = "grey90")
    )
  
  return(p)
}

# Helper function to create sample data for testing
create_sample_data <- function(n_months = 48, seed = 123) {
  set.seed(seed)
  
  tibble(
    date = seq(as.Date("2020-01-01"), 
               by = "month", 
               length.out = n_months),
    sales = cumsum(rnorm(n_months, 100, 50)) + 1000,
    temperature = 15 + 10 * sin(2 * pi * (1:n_months - 1) / 12) + rnorm(n_months, 0, 3),
    stock_price = cumsum(rnorm(n_months, 0.5, 2)) + 50
  )
}

# Example usage:
sample_data <- create_sample_data()