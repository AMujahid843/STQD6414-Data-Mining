# Install packages if you haven't already
# install.packages(c("tidyverse", "lubridate", "forecast", "gridExtra"))
install.packages("forecast")

library(tidyverse)
library(lubridate)
library(forecast)
library(gridExtra)

# 1. Load the data
# Make sure the file is in your working directory
df <- read_csv(file.choose())

# 2. Preprocessing: Aggregate daily data to monthly
df_monthly <- df %>%
  # mutate(date = ymd(date)) %>%                # <--- DELETE or COMMENT OUT this line
  mutate(month_start = floor_date(date, "month")) %>% # Identify the month
  group_by(blood_type, month_start) %>%
  summarise(total_donations = sum(donations), .groups = 'drop') %>%
  complete(blood_type, month_start = seq(min(month_start), max(month_start), by = "month"), 
           fill = list(total_donations = 0)) %>%  # Ensure no missing months
  arrange(blood_type, month_start)

# 3. Define a helper function to fit ARIMA and create a plot
get_forecast_plot <- function(b_type, data) {
  # Filter data for specific blood type
  subset_data <- data %>% 
    filter(blood_type == b_type)
  
  # Create Time Series object (Frequency 12 for monthly)
  start_year <- year(min(subset_data$month_start))
  start_month <- month(min(subset_data$month_start))
  
  ts_data <- ts(subset_data$total_donations, 
                start = c(start_year, start_month), 
                frequency = 12)
  
  # Fit ARIMA model and forecast 24 months ahead
  fit <- auto.arima(ts_data)
  fc <- forecast(fit, h = 24)
  
  # Create plot using autoplot (compatible with ggplot2)
  p <- autoplot(fc) +
    labs(title = paste("Forecast:", b_type),
         x = "Year",
         y = "Donations") +
    theme_minimal()
  
  return(p)
}

# 4. Generate the "All" Graph with the Target Line
plot_all <- get_forecast_plot("all", df_monthly) +
  geom_hline(yintercept = 60000, color = "red", linetype = "dashed", size = 1) +
  annotate("text", x = min(year(df_monthly$month_start)), y = 62000, 
           label = "Requirement (60k)", color = "red", hjust = 0)

print(plot_all)

# 5. Generate the Subplots for A, B, AB, O
plot_a  <- get_forecast_plot("a", df_monthly)
plot_b  <- get_forecast_plot("b", df_monthly)
plot_ab <- get_forecast_plot("ab", df_monthly)
plot_o  <- get_forecast_plot("o", df_monthly)

# Arrange them in a 2x2 grid
grid.arrange(plot_a, plot_b, plot_ab, plot_o, ncol = 2)