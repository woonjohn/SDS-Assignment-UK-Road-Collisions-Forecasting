# ==========================================
# SCRIPT 01: SHARED DATA PREP & SPLIT
# ==========================================

# 1. Load the required libraries
library(dplyr)
library(lubridate)
library(forecast)
library(ggplot2)
library(data.table)

# 2. Read ONLY the 'date' column using fread() to prevent memory crashes
# (Ensure the CSV is inside the 'data' folder in your repository)
df <- fread("data/UK_Collisions_10_Years.csv", select = "date")

# 3. Aggregate the daily data into Monthly totals
monthly_data <- df %>%
  mutate(date = ymd(date)) %>%
  mutate(YearMonth = floor_date(date, "month")) %>%
  group_by(YearMonth) %>%
  summarise(Total_Collisions = n()) %>%
  arrange(YearMonth)

# 4. Convert to a Time Series object (Monthly frequency = 12)
start_year <- year(min(monthly_data$YearMonth))
start_month <- month(min(monthly_data$YearMonth))
ts_data <- ts(monthly_data$Total_Collisions, start = c(start_year, start_month), frequency = 12)

# 5. Treat the COVID-19 Outliers
# Use tsclean() to interpolate and smooth out the massive pandemic drop
ts_data_clean <- tsclean(ts_data)

# 6. Descriptive Statistics
# Calculate seasonal metrics for the group report
monthly_stats <- monthly_data %>%
  mutate(Month_Name = month(YearMonth, label = TRUE)) %>%
  group_by(Month_Name) %>%
  summarise(
    Mean_Collisions = round(mean(Total_Collisions), 0),
    Min = min(Total_Collisions),
    Max = max(Total_Collisions),
    SD = round(sd(Total_Collisions), 2)
  )
print(monthly_stats)

# Generate seasonal boxplot for the group report
boxplot(Total_Collisions ~ month(YearMonth, label = TRUE), data = monthly_data,
        main = "Seasonal Variation in UK Road Collisions (10 Years)",
        xlab = "Month", ylab = "Total Collisions", col = "lightblue")

# 7. Train-Test Split (80:20)
# Split the CLEANED data for all models
n <- length(ts_data_clean)
train_size <- floor(0.8 * n)
train_ts <- subset(ts_data_clean, end = train_size)
test_ts  <- subset(ts_data_clean, start = train_size + 1)

# ==========================================
# END OF SHARED FOUNDATION
# 'train_ts' and 'test_ts' are now ready to be used in your separate model scripts.
# ==========================================