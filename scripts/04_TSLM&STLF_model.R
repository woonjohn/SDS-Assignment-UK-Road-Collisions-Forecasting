# ==========================================
# SCRIPT 04: TSLM vs STLF FORECASTING
# ==========================================
library(forecast)

# ------------------------------------------
# PART A: Time Series Linear Model (TSLM)
# ------------------------------------------
# Fit the model using a deterministic trend and categorical seasonal dummies
tslm_model <- tslm(train_ts ~ trend + season)
fc_tslm <- forecast(tslm_model, h = length(test_ts))

cat("\n--- TSLM Accuracy ---\n")
print(accuracy(fc_tslm, test_ts))

# ------------------------------------------
# PART B: STL Decomposition Forecasting (STLF)
# ------------------------------------------
# Apply STLF which automatically extracts a flexible trend and forecasts
fc_stlf <- stlf(train_ts, h = length(test_ts))

cat("\n--- STLF Accuracy ---\n")
print(accuracy(fc_stlf, test_ts))

# ------------------------------------------
# PART C: Visualizations
# ------------------------------------------
# 1. Plot the STL Decomposition to show the "White-Box" transparency
# Note: You can use this chart in your report to prove how the model works
plot(stl(train_ts, s.window = "periodic"), main = "STL Decomposition of UK Road Collisions")

# 2. Split the plot window for the forecast comparison
par(mfrow = c(2, 1), mar = c(3, 4, 3, 8))

# Plot TSLM
plot(fc_tslm, main = "TSLM Forecast vs Actual UK Road Collisions", 
     ylab = "Total Collisions", xlab = "", flty = 1)
lines(test_ts, col = "red", lwd = 2)
legend("topright", inset = c(-0.15, 0), xpd = TRUE, 
       legend = c("TSLM", "Actual"), col = c("blue", "red"), lty = 1, lwd = 2, bty = "n")

# Plot STLF
plot(fc_stlf, main = "STLF Forecast vs Actual UK Road Collisions", 
     ylab = "Total Collisions", xlab = "Year", flty = 1)
lines(test_ts, col = "red", lwd = 2)
legend("topright", inset = c(-0.15, 0), xpd = TRUE, 
       legend = c("STLF", "Actual"), col = c("blue", "red"), lty = 1, lwd = 2, bty = "n")

# Reset plotting parameters back to default
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)