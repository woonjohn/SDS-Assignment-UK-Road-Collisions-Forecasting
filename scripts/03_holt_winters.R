# ==========================================
# SCRIPT 03: HOLT-WINTERS EXPONENTIAL SMOOTHING
# ==========================================

library(forecast)

# ------------------------------------------
# STEP 1: Visual check — additive vs multiplicative seasonality
# ------------------------------------------
# Additive: seasonal swing stays roughly constant regardless of level
# Multiplicative: seasonal swing grows/shrinks proportionally with the level
plot(train_ts, main = "Training Series: Monthly Collisions",
     ylab = "Collisions", xlab = "Year")
# Look at whether the peak-to-trough gap within each year shrinks/grows
# alongside the overall level. Decide your expectation here BEFORE fitting,
# then let the accuracy numbers below confirm or overturn it.

# ------------------------------------------
# STEP 2: Fit both variants (and the unconstrained default for reference)
# ------------------------------------------

# Default: HoltWinters() optimizes alpha, beta, gamma itself (additive by default)
hw_default <- HoltWinters(train_ts)

# Explicit additive
hw_add <- HoltWinters(train_ts, seasonal = "additive")

# Explicit multiplicative
hw_mult <- HoltWinters(train_ts, seasonal = "multiplicative")

# Inspect the fitted smoothing parameters for each
hw_default
hw_add
hw_mult
# alpha = weight on most recent level, beta = weight on trend,
# gamma = weight on seasonal factor. Values near 1 = heavily reactive to
# recent data; values near 0 = relies more on historical pattern.

# SSE (sum of squared errors) for each fitted model 
cat("SSE (Additive):", hw_add$SSE, "\n")
cat("SSE (Multiplicative):", hw_mult$SSE, "\n")

# ------------------------------------------
# STEP 3: Residual diagnostics
# ------------------------------------------
checkresiduals(hw_add)
checkresiduals(hw_mult)
# roughly normal histogram, and a Ljung-Box test p-value > 0.05
# (fails to reject "residuals are independent" = good, model captured the structure)

# ------------------------------------------
# STEP 4: Forecast the test period and compare accuracy
# ------------------------------------------
h <- length(test_ts)

fc_add  <- forecast(hw_add,  h = h)
fc_mult <- forecast(hw_mult, h = h)

cat("\n--- Additive Holt-Winters accuracy ---\n")
print(accuracy(fc_add, test_ts))

cat("\n--- Multiplicative Holt-Winters accuracy ---\n")
print(accuracy(fc_mult, test_ts))

# Test set RMSE:  Additive = 642.58   |  Multiplicative = 632.60
# Test set MAE:   Additive = 570.81   |  Multiplicative = 550.43
# Test set MAPE:  Additive = 6.61%    |  Multiplicative = 6.28%
# Theil's U:      Additive = 0.935    |  Multiplicative = 0.906
# --> Multiplicative wins on every metric. Confirmed as the chosen final model.

# ------------------------------------------
# STEP 5: Plot forecast vs actual (multiplicative — the winning model)
# ------------------------------------------
# Add extra space on the right for the legend
par(mar = c(5, 4, 4, 8))   # bottom, left, top, right margins (default right is ~2)

plot(fc_mult, main = "Holt-Winters (Multiplicative) Forecast vs Actual",
     ylab = "Collisions", xlab = "Year")
lines(test_ts, col = "red", lwd = 2)

# xpd = TRUE lets the legend draw outside the plot region
# inset moves it further right, beyond the plot border
legend("topright", inset = c(-0.35, 0), xpd = TRUE,
       legend = c("Forecast", "Actual"),
       col = c("blue", "red"), lty = 1, lwd = 2, bty = "n")

# Reset margins back to default afterwards so it doesn't affect later plots
par(mar = c(5, 4, 4, 2) + 0.1)
