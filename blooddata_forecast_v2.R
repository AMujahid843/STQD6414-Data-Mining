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
  
  # CHANGE: Return a list containing both the plot and the fit object
  return(list(plot = p, model = fit))
}

# 4. Generate the "All" Graph with the Target Line
# --- For "All" ---
# Run the function
res_all <- get_forecast_plot("all", df_monthly)

# Access the model summary
summary(res_all$model)

# Access the plot (and add your target line)
plot_all <- res_all$plot + 
  geom_hline(yintercept = 60000, color = "red", linetype = "dashed", size = 1) +
  annotate("text", x = min(year(df_monthly$month_start)), y = 62000, 
           label = "Requirement (60k)", color = "red", hjust = 0)

print(plot_all)


# --- For Subplots (A, B, AB, O) ---
res_a  <- get_forecast_plot("a", df_monthly)
res_b  <- get_forecast_plot("b", df_monthly)
res_ab <- get_forecast_plot("ab", df_monthly)
res_o  <- get_forecast_plot("o", df_monthly)

# Example: Check model for Type A
summary(res_a$model)
summary(res_b$model)
summary(res_ab$model)
summary(res_o$model)

# Plotting the grid (referencing the $plot component)
grid.arrange(res_a$plot, res_b$plot, res_ab$plot, res_o$plot, ncol = 2)