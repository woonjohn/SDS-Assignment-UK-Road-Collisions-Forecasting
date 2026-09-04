library(forecast)
library(tseries)

# 1. First, check if seasonal or regular differencing is mathematically required
ndiffs(train_ts)
nsdiffs(train_ts)

# 2. Run the ADF test on the raw training data
adf.test(train_ts)

# 3. Apply Seasonal Differencing (D=1)
SDiff <- ts(diff(train_ts, lag=12))

# 4. Check the results of the Seasonal Difference
layout(matrix(c(1,1,2,3), 2, 2, byrow = TRUE))
plot.ts(SDiff, main="Seasonally Differenced Data")
acf(SDiff, main="ACF of SDiff", lag.max=36)
pacf(SDiff, main="PACF of SDiff", lag.max=36)
adf.test(SDiff)

# 5. Apply Non-seasonal Differencing (d=1) to the Seasonally Differenced data
Diff <- ts(diff(SDiff, lag=1))

# 6. Check the final Stationarity results
layout(matrix(c(1,1,2,3), 2, 2, byrow = TRUE))
plot.ts(Diff, main="First and Seasonally Differenced Data")
acf(Diff, main="ACF of Diff", lag.max=36)
pacf(Diff, main="PACF of Diff", lag.max=36)
adf.test(Diff)

# 7. Estimate the manually identified SARIMA candidate model
# SARIMA(0,1,0)(0,1,1)[12]
manual_model <- arima(train_ts, order=c(0,1,0), seasonal=list(order=c(0,1,1), period=12))

# 8. Check the model summary to extract the AIC value
summary(manual_model)

# 9. Run auto.arima to find the algorithmic champion
# Use trace=TRUE to see all the models it tests
auto_model <- auto.arima(train_ts, ic="aic", trace=TRUE)

# 10. View the final summary of the auto model
summary(auto_model)

# 11. Diagnostic checking of the champion manual model
checkresiduals(manual_model)

# 12. Load the unseen testing dataset
test_ts <- readRDS("data/test_ts.rds")

# 13. Generate the out-of-sample forecast for the 24-month test window
sarima_forecast <- forecast(manual_model, h=24)

# 14. Plot the forecast against the actual test data
layout(matrix(c(1,1)))
plot(sarima_forecast, main="SARIMA(0,1,0)(0,1,1)[12] Forecast vs Actual")
lines(test_ts, col="red", lwd=2)
legend("bottomleft", legend=c("Forecast", "Actual Test Data"), 
       col=c("blue", "red"), lty=1, lwd=2, bty="n")

# 15. Calculate the definitive out-of-sample accuracy metrics
accuracy(sarima_forecast, test_ts)