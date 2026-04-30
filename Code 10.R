library(fGarch)
library(rugarch)
library(quantmod)

# 1. Simulating ARCH and GARCH Processes
set.seed(123)
n <- 1000  # Number of observations
omega <- 0.1
alpha1 <- 0.5
beta1 <- 0.4
alpha2 <- 0.3

# Simulate ARCH(1)
arch1 <- garchSim(spec = garchSpec(model = list(omega = omega, alpha1 = alpha1, beta = 0)), n = n)
plot.ts(arch1, main = "Simulated ARCH(1) Process", col = "blue")

# Simulate ARCH(2)
arch2 <- garchSim(spec = garchSpec(model = list(omega = omega, alpha1 = alpha1, alpha2 = alpha2, beta = 0)), n = n)
plot.ts(arch2, main = "Simulated ARCH(2) Process", col = "red")

# Simulate GARCH(1,1)
garch11 <- garchSim(spec = garchSpec(model = list(omega = omega, alpha1 = alpha1, beta1 = beta1)), n = n)
plot.ts(garch11, main = "Simulated GARCH(1,1) Process", col = "darkgreen")

# Simulate GARCH(2,1)
garch21 <- garchSim(spec = garchSpec(model = list(omega = omega, alpha1 = alpha1, alpha2 = alpha2, beta1 = beta1)), n = n)
plot.ts(garch21, main = "Simulated GARCH(2,1) Process", col = "purple")

# Simulate ARMA(1,2) + GARCH(1,1)
arma_order <- list(ar = 0.7, ma = c(-0.4, 0.3))
arma_garch <- garchSim(spec = garchSpec(model = list(ar = arma_order$ar, ma = arma_order$ma, omega = omega, alpha1 = alpha1, beta1 = beta1)), n = n)
plot.ts(arma_garch, main = "Simulated ARMA(1,2) + GARCH(1,1) Process", col = "orange")

# 2. Analyzing NYSE Data
# Fetch NYSE Composite Index data
getSymbols("^NYA", src = "yahoo", from = "2010-01-01", to = Sys.Date())
nyse_close <- Cl(NYA)  # Extract closing prices
nyse_returns <- diff(log(nyse_close)) * 100  # Compute daily returns
# Remove NA values from nyse_returns
nyse_returns <- na.omit(nyse_returns)

# Fit the GARCH(1,1) model
fit_nyse <- ugarchfit(spec = spec_nyse, data = nyse_returns, solver = "hybrid")

# Summarize the results
summary(fit_nyse)

# Plot the returns
plot.ts(nyse_returns, main = "NYSE Daily Returns", col = "blue", ylab = "Returns (%)")

# 3. Fitting GARCH Models to NYSE Returns
# Specify GARCH(1,1) model
spec_nyse <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE)
)

# Fit the model
fit_nyse <- ugarchfit(spec = spec_nyse, data = nyse_returns, solver = "hybrid")
summary(fit_nyse)

# Plot conditional variance
plot(fit_nyse, which = 3)

# 4. Forecasting Volatility for NYSE
forecast_nyse <- ugarchforecast(fit_nyse, n.ahead = 10)
plot(forecast_nyse, which = 1)  # Plot volatility forecast

# 5. Fitting ARMA(1,2) + GARCH(1,1) Model
spec_arma_garch <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 2), include.mean = TRUE)
)
fit_arma_garch <- ugarchfit(spec = spec_arma_garch, data = nyse_returns, solver = "hybrid")
summary(fit_arma_garch)

# Plot ARMA+GARCH results
plot(fit_arma_garch, which = 3)

# 6. Exercises: Experimenting with Parameters
# Modify alpha, beta, and ARMA orders to explore their impact on results.

#Another Real Dataset

library(quantmod)
library(rugarch)

# Fetch Bitcoin price data from Yahoo Finance
getSymbols("BTC-USD", src = "yahoo", from = "2020-01-01", to = Sys.Date())

# Extract closing prices
btc_close <- Cl(`BTC-USD`)

# Compute daily log returns
btc_returns <- diff(log(btc_close)) * 100  # Percentage log returns
btc_returns <- na.omit(btc_returns)  # Remove missing values

# Plot the log returns
plot(btc_returns, type = "l", col = "blue", 
     main = "Bitcoin Daily Log Returns", ylab = "Log Returns (%)", xlab = "Date")

# Define a GARCH(1,1) specification
spec_btc <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "norm"  # Assume normally distributed residuals
)

# Fit the GARCH(1,1) model
fit_btc <- ugarchfit(spec = spec_btc, data = btc_returns)

# Summarize the model results
summary(fit_btc)

# Plot diagnostics
plot(fit_btc, which = "all")

# Forecast the next 10 days of volatility
forecast_btc <- ugarchforecast(fit_btc, n.ahead = 10)

# Plot the forecast
plot(forecast_btc, which = 1)  # Conditional volatility forecast

# Define an ARMA(1,1) + GARCH(1,1) specification
spec_arma_garch <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 1), include.mean = TRUE),
  distribution.model = "std"  # Assume t-distributed residuals
)

# Fit the ARMA(1,1) + GARCH(1,1) model
fit_arma_garch <- ugarchfit(spec = spec_arma_garch, data = btc_returns)

# Summarize the model results
summary(fit_arma_garch)

# Plot diagnostics
plot(fit_arma_garch, which = "all")

# Forecast the next 10 days of volatility
forecast_btc <- ugarchforecast(fit_btc, n.ahead = 10)

# Plot the forecast
plot(forecast_btc, which = 1)  # Conditional volatility forecast

