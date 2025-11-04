library(fpp3)
library(forecast)  
bangladesh_economy <- global_economy |> filter(Country == "Bangladesh")

plot(bangladesh_economy)
fit <- bangladesh_economy |>
  model(ANN = ETS(Population~ error("A") + trend("N") + season("N") ))

report(fit)

####ETS Model
plot(bangladesh_economy$GDP)
summary(bangladesh_economy$GDP)
data=bangladesh_economy$GDP
start(data)
end(data)
train_data <- ts(data[1:50], start = 1960, frequency = 1)
testdata   <- ts(data[51:58], start = 2010, frequency = 1)
fit_1=ets(train_data)
summary(fit_1) ## ETS(A,N,M)
library(itsmr)
test(fit_1$residuals)
n=length(testdata)
Ffit_1=forecast::forecast(fit_1, h=n)$mean

err=testdata-Ffit_1
ME=sum(err)/n
MSE=sum((err)**2)/n
RMSE=sqrt(MSE)
MAE=sum(abs(err))/n
PE=(err/testdata)*100
MPE=sum(PE)/n
MAPE=sum(abs(PE))/n
print(MSE)
print(RMSE) ##2.234481
print(MAE)
print(MAPE)

