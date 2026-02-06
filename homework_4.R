## Homework 4
# Question 7.2

temps <- read.table(
  "temps.txt", 
  header = TRUE
)

# Approach 1 -- Applying Holt-Winters on all data 

#View(temps[, -1])
temps_vector <- as.vector(as.matrix(temps[, -1]))

time_series_temps <- ts(
  temps_vector, 
  frequency = 123
)

holt_winters_model <- HoltWinters(time_series_temps)
holt_winters_model

# Plot
seasonal_coefficients <- holt_winters_model$coefficients[-(1:2)]
plot(1:123, seasonal_coefficients, type = "l",
     xlab = "Day 1 = July 1", ylab = "Seasonal Deviation from Baseline",
     main = "Seasonal Component (Day 1 - Day 123)")
abline(h = 0, col = "red", lty = 2)

holt_winters_fitted <- fitted(holt_winters_model)
smoothed_temps <- holt_winters_fitted[, "xhat"]
smoothed_temps_matrix <- matrix(smoothed_temps, nrow = 123, ncol = 19)
#smoothed_temps_matrix

# Method 1.1 -- Last day above 80°F threshold

end_of_summer_above_80 <- numeric(19)
for (i in 1:19) {
  days_above_80 <- which(smoothed_temps_matrix[, i] > 80)
  end_of_summer_above_80[i] <- max(days_above_80)
}

end_of_summer_above_80

all_19_years <- 1997:2015
model1 <- lm(end_of_summer_above_80 ~ all_19_years)
summary(model1)

#Plot
plot(years_19, end_of_summer_above_80, 
     xlab = "Year", ylab = "Last Day Above 80°F",
     main = "Approach 1.1: Last Day Above 80°F using Holt-Winters")
abline(model1, col = "red")

# Method 1.2 -- Cooling rate (slope per year)

slopes <- numeric(19)
for (i in 1:19) {
  days <- 1:123
  temps <- smoothed_temps_matrix[, i]
  model <- lm(temps ~ days)
  slopes[i] <- coef(model)[2]
}
slopes

model2 <- lm(slopes ~ all_19_years)
summary(model2)

#Plot
plot(all_19_years, slopes, 
     xlab = "Year", ylab = "Cooling Rate (degrees/day)",
     main = "Approach 1.2: Cooling Rate Over Time")
abline(model2, col = "red")

# Approach 2 -- Per-year smoothing

raw_data <- as.matrix(temps[, -1])

end_of_summer_by_year <- numeric(20)
cooling_rates <- numeric(20)

for (i in 1:20) {
  year_temps <- ts(raw_data[, i])
  hw <- HoltWinters(year_temps, beta = FALSE, gamma = FALSE)
  smoothed <- fitted(hw)[, "xhat"]
  end_of_summer_by_year[i] <- max(which(smoothed > 80))
  
  days <- 1:length(smoothed)
  rate_model <- lm(smoothed ~ days)
  cooling_rates[i] <- coef(rate_model)[2]
  
}

end_of_summer_by_year
cooling_rates

all_20_years <- 1996:2015
model_per_year <- lm(end_of_summer_by_year ~ all_20_years)
cooling_rate_model <- lm(cooling_rates ~ all_20_years)

summary(cooling_rate_model)
summary(model_per_year)

#plot
plot(all_20_years, end_of_summer_by_year, 
     xlab = "Year", ylab = "Last Day Above 80°F",
     main = "Approach 2.2 -- Per Year Smoothing")
abline(model_per_year, col = "red")

#plot
plot(all_20_years, cooling_rates,
     xlab = "Year", ylab = "Cooling Rate (degrees/day)",
     main = "Approach 2.2 -- Cooling Rate Over Time (Per-Year Smoothing)")
abline(cooling_rate_model, col = "red")
