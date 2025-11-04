
library(forecast)
library(fable)
library(tsibble)
library(ggplot2)

plot(JohnsonJohnson)
JohnsonJohnson
length(JohnsonJohnson)

# Check the structure of the data
str(JohnsonJohnson)
head(JohnsonJohnson)

# Inspect the time series
print(JohnsonJohnson)
# Check the time series object
start(JohnsonJohnson)
end(JohnsonJohnson)
class(JohnsonJohnson)

frequency(JohnsonJohnson)
cycle(JohnsonJohnson)
tsoutliers(JohnsonJohnson)

### Time Plot, ACF plot, Seasonal Sub series plot
ts.plot(JohnsonJohnson, main="Time Series", xlab="Time ", ylab="johnsonJohnson")

acf(JohnsonJohnson, lag.max=50, main="Time Series",  xlab="Lag", ylab="corr coefficient")
pacf(JohnsonJohnson, lag.max=50,  main="Time Series",  xlab="Lag", ylab="partial corr coefficient")


# Clean the time series
data_ts_cleaned <- tsclean(JohnsonJohnson)

# Time Plot
ts.plot(data_ts_cleaned, 
        main = "Time Series", 
        xlab = "Time ", 
        ylab = "JohnsonJohnson", 
        col = "blue", 
        lwd = 2)

# ACF Plot
acf(data_ts_cleaned, 
    main = "ACF of JohnsonJohnson", 
    lag.max = 50)

# Seasonal Subseries Plot
seasonplot(data_ts_cleaned, 
           main = "Seasonal Subseries Plot (Cleaned)", 
           ylab = "PJohnsonJohnson", 
           xlab = "Month/Season", 
           col = rainbow(12), 
           year.labels = TRUE, 
           year.labels.left = TRUE, 
           cex = 0.8)



84*.7 # 58.8== 59

JohnsonJohnson[1:59]
traindata=ts(JohnsonJohnson[1:59], frequency = 4, start = c(1960,1))
plot(traindata)
testdata=ts(JohnsonJohnson[60:84], frequency = 4, start = ,c(1974,4))
plot(testdata)
k=length(testdata)
k
plot(traindata)

Ctraindata=(traindata)^(1/3) ## Cubic Root
plot(Ctraindata)
Straindata=(traindata)^(1/2) ## Sq Root
plot(Straindata)

### BoxCox Transformation
library(forecast)
Btraindata=BoxCox(traindata, lambda = BoxCox.lambda(traindata))
plot(Btraindata)
################ Lemda###################
BoxCox.lambda(JohnsonJohnson)

library(tseries)
## Original Data
adf.test(traindata)## p-value = 0.99, Not-stationary
kpss.test(traindata)## p-value = 0.01, Not-stationary
 ## Difference
Dtraindata=diff(traindata, differences = 1)

adf.test(Dtraindata)## p-value = 0.01, Stationary
kpss.test(Dtraindata)## p-value = 0.01, Not-stationary
plot(Dtraindata)
tsdisplay(Dtraindata)
### From ACF and PACF ARIMA(p=1,d=1,q=1)(P=2,D=0,Q=3)[4]
M1=Arima(traindata, order = c(1,1,1), seasonal= c(2,0,3))
M1 ##AIC=15.27   AICc=18.21   BIC=31.75
library(itsmr)
test(M1$residuals)

### Cubic Root
adf.test(Ctraindata)## p-value = 0.5679, NonStationary
kpss.test(Ctraindata)## p-value = 0.01, Not-stationary
plot(Ctraindata)
DCtraindata=diff(Ctraindata, differences = 1)
adf.test(DCtraindata)## p-value = 0.01, Stationary
kpss.test(DCtraindata)## p-value = 0.02847, Not-stationary
tsdisplay(DCtraindata)
M2=Arima(Ctraindata, order = c(3,1,1), seasonal= c(1,0,4))
M2###AIC=-192.74   AICc=-188.06   BIC=-172.13
library(itsmr)
test(M2$residuals)

frcst_M2 = forecast::forecast(M2, h =length(testdata))

frcst_M2
##Back  Transformation
original_data = exp(frcst_M2$mean) - 1
plot(original_data)
frcst_arima_model=frcst_M2$mean

# Plotting the forecast
plot(original_data, xlab = "Time", ylab = "Data", main = "Forecast with ARIMA Model")
lines(testdata, col = "darkgreen", lwd = 2)  # Overlay actual test data

# Additional Plots for Analysis
# Forecasted mean vs. test data
ts.plot(original_data, testdata, col = c("red", "darkgreen"),
        main = "Forecast vs Test Data (Red: Forecast, Green: Test)",
        ylab = "Data")

# Train, forecasted, and test data
ts.plot(traindata, original_data, testdata, col = c("blue", "red", "darkgreen"),
        main = "Train, Forecast, and Test Data (Blue: Train, Red: Forecast, Green: Test)",
        ylab = "Data")



### BoxCox Transformed DATA
adf.test(Btraindata)## p-value = 0.5192, NonStationary
kpss.test(Btraindata)## p-value = 0.01, Not-stationary
plot(Btraindata)
DBtraindata=diff(Btraindata, differences = 1)
adf.test(DBtraindata)## p-value = 0.01, Stationary
kpss.test(DBtraindata)## p-value = 0.03908, Not-stationary
tsdisplay(DBtraindata)
M3=Arima(Btraindata, order=c(3,1,1), seasonal = c(1,0,3))
M3##AIC=-68.11   AICc=-64.36   BIC=-49.57
library(itsmr)
test(M3$residuals)

### Forecasting Accuracy Measures
k=length(testdata)
plot(forecast::forecast(M1, h=k))
F_M1=forecast::forecast(M1, h=k)$mean ### Original
err=testdata-F_M1
ME=sum(err)/k
ME
MSE=sum((err)**2)/k
MSE
RMSE=sqrt(MSE)
RMSE
MAE=sum(abs(err))/k
MAE
PE=(err/testdata)*100
PE
MPE=sum(PE)/k
MPE
MAPE=sum(abs(PE))/k
MAPE
print(MSE)
print(RMSE)
print(MAE)
print(MAPE)


plot(forecast::forecast(M2, h=k))
F_M2=forecast::forecast(M2, h=k)$mean ### Cubic
F_M2=(F_M2)^3
err=testdata-F_M2
ME=sum(err)/k
MSE=sum((err)**2)/k
RMSE=sqrt(MSE)
MAE=sum(abs(err))/k
PE=(err/testdata)*100
MPE=sum(PE)/k
MAPE=sum(abs(PE))/k
print(MSE)
print(RMSE)
print(MAE)
print(MAPE)




