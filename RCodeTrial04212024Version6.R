# Load necessary libraries
library(dplyr)
library(ggplot2)
library(lubridate)
library(forecast)
# Read the dataset
climate_data <- read.table("GlobalLandTemperaturesByCity.csv", header = TRUE, sep = ",")

# Check the structure of the data
str(climate_data)

# Convert Latitude and Longitude to numeric
climate_data$Latitude <- as.numeric(sub("[A-Za-z]", "", climate_data$Latitude))
climate_data$Longitude <- as.numeric(sub("[A-Za-z]", "", climate_data$Longitude))

# Convert 'dt' to date format
climate_data$dt <- as.Date(climate_data$dt)

# Plot the trends over time using ggplot2
ggplot(climate_data, aes(x = dt)) +
  geom_line(aes(y = AverageTemperature, color = "Average Temperature")) +
  geom_line(aes(y = AverageTemperatureUncertainty, color = "Average Temperature Uncertainty")) +
  labs(x = "Year", y = "Value", color = "Variable") +
  theme_minimal()
# Forecast future climate for the next 10 years
model <- forecast::auto.arima(climate_data$AverageTemperature)
# Forecast future climate for the next 10 years
forecast_values <- forecast(model, h = 10)

# Extract forecasted years and corresponding mean values
forecast_years <- time(forecast_values)
forecast_means <- forecast_values$mean


# Find the minimum and maximum forecasted temperatures
min_temp <- min(forecast_means)
max_temp <- max(forecast_means)

# Plot the forecast
plot(forecast_values, ylim = c(min_temp - 1, max_temp + 1))


# Add the forecasted line
lines(forecast_years, forecast_means, col = "blue")
ggtitle(NULL)
# Add title and axis labels
title("Forecasted Climate for the Next 10 Years")
xlabel <- "Year"
ylabel <- "Average Temperature"

# Add legend
legend("topright", legend = "Forecast", col = "blue", lty = 1)



library(ggplot2)

# Assuming climate_data contains your historical temperature data and forecast_df contains your forecasted data

# Plot the trends over time using ggplot2
ggplot() +
  geom_line(data = climate_data, aes(x = dt, y = AverageTemperature, color = "Average Temperature")) +
  geom_line(data = climate_data, aes(x = dt, y = AverageTemperatureUncertainty, color = "Average Temperature Uncertainty")) +
  geom_line(data = forecast_df, aes(x = years, y = mean, color = "Forecasted Temperature")) +  # Add forecasted line
  labs(x = "Year", y = "Value", color = "Variable") +
  theme_minimal()


# Plot the trends over time using ggplot2 (simplified)
ggplot() +
  geom_line(data = climate_data, aes(x = dt, y = AverageTemperature, color = "Average Temperature")) +
  labs(x = "Year", y = "Average Temperature", color = "Variable") +
  theme_minimal()



# Assuming your latitude and longitude columns are named "Latitude" and "Longitude"
min_lat <- 40
max_lat <- 50
min_lon <- -120
max_lon <- -110

# Subset data within the specified spatial area
subset_data <- subset(climate_data, Latitude >= min_lat & Latitude <= max_lat & Longitude >= min_lon & Longitude <= max_lon)

# Assuming your date column is named "Date"
start_date <- as.Date("2010-01-01")
end_date <- as.Date("2030-12-31")

# Subset data within the specified time range
subset_data <- subset(climate_data, dt >= start_date & dt <= end_date)

# Fit ARIMA model with optimization parameters
model <- auto.arima(subset_data$AverageTemperature, approximation = FALSE, stepwise = FALSE)

# Forecast future climate for the years 2010 to 2030
forecast_values <- forecast(model, h = 2030 - 2010 + 1)

# Extract forecasted years and corresponding mean values
forecast_years <- seq(as.Date("2010-01-01"), by = "year", length.out = 2030 - 2010 + 1)
forecast_means <- forecast_values$mean

# Create a data frame for forecasted data
forecast_df <- data.frame(years = forecast_years, mean = forecast_means)

# Plot the historical data and forecasted values
plot(subset_data$dt, subset_data$AverageTemperature, type = "l", 
     main = "Forecasted Climate for 2010-2030", xlab = "Year", ylab = "Average Temperature",
     xlim = c(as.Date("2010-01-01"), as.Date("2030-12-31")))
lines(forecast_df$years, forecast_df$mean, col = "blue")
legend("topright", legend = c("Historical", "Forecasted"), col = c("black", "blue"), lty = 1)



# Forecast future climate for the years 2020 to 2023
forecast_values <- forecast(model, h = 10)  # Forecasting for 4 years (2020 to 2023)

# Print the predicted values
print(forecast_values$mean)
