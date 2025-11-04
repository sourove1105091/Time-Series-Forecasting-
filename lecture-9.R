# Load required libraries
library(forecast)
library(fable)
library(tsibble)
library(ggplot2)
library(ARIMAANN)
library(forecastHybrid)


# Step 1: Load and Inspect the Data

data = read.csv("C:/Users/souro/Downloads/Rice_Production_Dataset.csv", stringsAsFactors = FALSE)

# Check the structure of the data
str(data)
head(data)

# Ensure the Production column is numeric
data$Production = as.numeric(data$Production)

# Create a year-season combination and sort the data
data =data[order(data$Year, data$Season), ]

# Convert to a time series with frequency = 3 (3 seasons per year)
data_ts = ts(data$Production, frequency = 3, start = c(min(data$Year), 1))
summary(data_ts)

# Inspect the time series
print(data_ts)
# Check the time series object
start(data_ts)
end(data_ts)
class(data_ts)
str(data_ts)
frequency(data_ts)
cycle(data_ts)
tsoutliers(data_ts)

N=length(data_ts)
N


### Time Plot, ACF plot, Seasonal Sub series plot
ts.plot(data_ts, main="Bangladesh Rice Production", xlab="Time (1970-2023)", ylab="Production (Lakh MT)")

acf(data_ts, lag.max=50, main="ACF plot of Bangladesh Rice Production",  xlab="Lag", ylab="corr coefficient")
pacf(data_ts, lag.max=50,  main="PACF plot of Bangladesh Rice Production",  xlab="Lag", ylab="partial corr coefficient")


# Clean the time series
data_ts_cleaned <- tsclean(data_ts)

# Time Plot
ts.plot(data_ts_cleaned, 
        main = "Bangladesh Rice Production (Cleaned)", 
        xlab = "Time (1970-2023)", 
        ylab = "Production (Lakh MT)", 
        col = "blue", 
        lwd = 2)

# ACF Plot
acf(data_ts_cleaned, 
    main = "ACF of Cleaned Bangladesh Rice Production", 
    lag.max = 50)

# Seasonal Subseries Plot
seasonplot(data_ts_cleaned, 
           main = "Seasonal Subseries Plot (Cleaned)", 
           ylab = "Production (Lakh MT)", 
           xlab = "Month/Season", 
           col = rainbow(12), 
           year.labels = TRUE, 
           year.labels.left = TRUE, 
           cex = 0.8)




# Clean the time series
data_ts_cleaned = tsclean(data_ts)

# Plot the cleaned data
autoplot(data_ts_cleaned, main = "Cleaned Seasonal Time Series")

# Training data until 2022
train_data = window(data_ts_cleaned, end = c(2015, 3))

# Test data from 2023 onwards
test_data = window(data_ts_cleaned, start = c(2016, 1))

acf(train_data)
plot(train_data, main="training dataset", ylab="Production(Lakh MT)")
length(train_data)
idx=112



ts.plot(train_data,test_data, col=c('blue','red'),main="Training (blue) and Test (red) Dataset", ylab="Production(Lakh MT)")
legend(5,5, legend=c("Train Dataset", "Test Dataset"),fill = c("blue","red"))
length(test_data)

####   stationarity check
library(tseries)
adf.test(train_data)     # p-value = 0.01 < 0.05, null hypo is rejected, hence stationary
kpss.test(train_data)    #p-value = 0.1 >0.05, hence null hypo not rejected, stationary

dtrain_data=diff(train_data, differences = 1)
adf.test(dtrain_data) 

# Fit ARIMA model
arima_model = auto.arima(
  
  train_data,
  trace = TRUE,      
  stepwise = TRUE,  
  approximation = TRUE,
  seasonal = TRUE
)

# Display the best model
cat("Best ARIMA Model:\n")
print(arima_model)
summary(arima_model)
# Test residuals of the best model
cat("\nResiduals Diagnostic Tests:\n")
library(itsmr)
test(arima_model$residuals) 
shapiro.test(arima_model$residuals)

# Forecast using the ARIMA model
frcst_arima_model = forecast::forecast(arima_model, h =length(test_data))
frcst_arima_model
plot(frcst_arima_model)
frcst_arima_model=frcst_arima_model$mean

# Plotting the forecast
plot(frcst_arima_model, xlab = "Time", ylab = "Production (Lakh MT)", main = "Forecast with ARIMA Model")
lines(test_data, col = "darkgreen", lwd = 2)  # Overlay actual test data

# Additional Plots for Analysis
# Forecasted mean vs. test data
ts.plot(frcst_arima_model, test_data, col = c("red", "darkgreen"),
        main = "Forecast vs Test Data (Red: Forecast, Green: Test)",
        ylab = "Production (Lakh MT)")

# Train, forecasted, and test data
ts.plot(train_data, frcst_arima_model, test_data, col = c("blue", "red", "darkgreen"),
        main = "Train, Forecast, and Test Data (Blue: Train, Red: Forecast, Green: Test)",
        ylab = "Production (Lakh MT)")

# Confidence intervals and test data
ts.plot(frcst_arima_model$lower, frcst_arima_model$upper, test_data,
        col = c("red", "blue", "red", "blue", "darkgreen"),
        main = "Forecast with Confidence Intervals (Red & Blue: 80% & 95% CI, Green: Test Data)",
        ylab = "Production (Lakh MT)")

### Accuracy Measures Function


# Calculate errors
error =test_data - frcst_arima_model  # Replace `frcst_M4$mean` with the forecasted values of your model

# Accuracy metrics
ME <- sum(error) / n  # Mean Error
MSE <- sum(error^2) / n  # Mean Squared Error
RMSE <- sqrt(MSE)  # Root Mean Squared Error
MAE <- sum(abs(error)) / n  # Mean Absolute Error
PE <- (error / testData) * 100  # Percentage Error
MPE <- sum(PE) / n  # Mean Percentage Error
MAPE <- sum(abs(PE)) / n  # Mean Absolute Percentage Error

# Display the results
cat("Accuracy Measures:\n")
cat("MSE:", MSE, "\n")
cat("RMSE:", RMSE, "\n")
cat("MAE:", MAE, "\n")
cat("MPE:", MPE, "\n")
cat("MAPE:", MAPE, "\n")
