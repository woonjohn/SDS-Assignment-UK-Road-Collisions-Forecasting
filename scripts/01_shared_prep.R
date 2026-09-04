# ==========================================
# SCRIPT 01: SHARED DATA PREP & SPLIT
# ==========================================

# 1. Load the required libraries
library(dplyr)
library(lubridate)
library(forecast)
library(ggplot2)

# 2. Read the pre-aggregated monthly dataset
monthly_data <- read.csv("data/UK_Monthly_Collisions_10_Years.csv")
monthly_data$YearMonth <- as.Date(monthly_data$YearMonth)

# 3. Convert to a Time Series object (Monthly frequency = 12)
start_year <- year(min(monthly_data$YearMonth))
start_month <- month(min(monthly_data$YearMonth))
ts_data <- ts(monthly_data$Total_Collisions, start = c(start_year, start_month), frequency = 12)

# 4. Plot the Raw Time Series
plot(ts_data, main = "Raw UK Monthly Road Collisions (10 Years)", 
     ylab = "Total Collisions", xlab = "Year", col = "darkred", lwd = 1)

# 5. Contextual Outlier Treatment (NA Interpolation)
ts_data_clean <- ts_data

# Inject NA into the historically documented UK lockdown periods
window(ts_data_clean, start = c(2020, 3), end = c(2020, 5)) <- NA   # Lockdown 1
window(ts_data_clean, start = c(2020, 11), end = c(2020, 11)) <- NA # Lockdown 2
window(ts_data_clean, start = c(2021, 1), end = c(2021, 3)) <- NA   # Lockdown 3

# Mathematically interpolate the missing gaps
ts_data_clean <- na.interp(ts_data_clean)

# Plot to visually validate the interpolation
plot(ts_data, col = "gray", main = "Contextual NA Seasonal Interpolation", ylab = "Collisions", xlab = "Year")
lines(ts_data_clean, col = "darkblue", lwd = 2)
legend("bottomleft", legend = c("Raw Data", "Interpolated Outliers"), 
       col = c("gray", "darkblue"), lty = 1, lwd = c(1,2), cex = 0.75, bty = "n")

# 6. Descriptive Statistics (ON CLEANED DATA)
# Push the cleaned time series back into the dataframe for accurate reporting
monthly_data$Cleaned_Collisions <- as.numeric(ts_data_clean)

# Calculate seasonal metrics for the group report based on CLEAN data
monthly_stats <- monthly_data %>%
  mutate(Month_Name = lubridate::month(YearMonth, label = TRUE)) %>%
  group_by(Month_Name) %>%
  summarise(
    Mean_Collisions = round(mean(Cleaned_Collisions), 0),
    Min = round(min(Cleaned_Collisions), 0),
    Max = round(max(Cleaned_Collisions), 0),
    SD = round(sd(Cleaned_Collisions), 2)
  )
print(monthly_stats)

# Export the descriptive statistics table for the report
write.csv(monthly_stats, "data/descriptive_statistics.csv", row.names = FALSE)

# Generate seasonal boxplot on the CLEAN data
boxplot(Cleaned_Collisions ~ lubridate::month(YearMonth, label = TRUE), data = monthly_data,
        main = "Seasonal Variation in UK Road Collisions (Cleaned)",
        xlab = "Month", ylab = "Total Collisions", col = "lightblue")

# 7. Train-Test Split (96 months train / 24 months test)
# Using window() ensures the time series attributes are strictly preserved
train_ts <- window(ts_data_clean, end = c(2022, 12))
test_ts  <- window(ts_data_clean, start = c(2023, 1))

# 8. Export the Data for Group Members
# Save as RDS objects to perfectly preserve the Time Series formatting
saveRDS(ts_data_clean, "data/clean_collision_data.rds")
saveRDS(train_ts, "data/train_ts.rds")
saveRDS(test_ts, "data/test_ts.rds")

# ==========================================
# END OF SHARED FOUNDATION
# ==========================================