

library(fpp3)
library(tsibbledata)

us_employment |>
  filter(Title == "Retail Trade", !is.na(Employed)) |>
  model(classical_decomposition(Employed, type = "additive")) |>
  components() |>
  autoplot() +
  xlab("Year") +
  ggtitle("Classical additive decomposition of US Retail Trade employment")

plot(us_employment)



# Filter for Retail Trade employment only
retail_employment <- us_employment |>
  filter(Title == "Retail Trade", !is.na(Employed))

# X-11 decomposition
x11_dcmp <- retail_employment |>
  model(x11 = X_13ARIMA_SEATS(Employed ~ x11())) |>
  components()

# Plot the components
autoplot(x11_dcmp) +
  xlab("Year") +
  ggtitle("X-11 decomposition of US Retail Trade employment")

# SEATS decomposition
aus_retail |>
  filter(State == "Victoria", Industry == "Clothing retailing") |>
  model(seats = X_13ARIMA_SEATS(Turnover ~ seats())) |>
  components() |>
  autoplot() +
  ggtitle("SEATS decomposition of Clothing Retailing in Victoria") +
  xlab("Year")


# Apply STL decomposition
retail_employment |>
  model(STL(Employed ~ season(window = 9), robust = TRUE)) |>
  components() |>
  autoplot() +
  labs(title = "STL decomposition: US Retail Employment",
       x = "Year", y = "Employment")

# STL decomposition with seasonal window = 5
retail_employment |>
  model(STL(Employed ~ season(window = 5))) |>
  components() |>
  autoplot() +
  labs(title = "STL decomposition (seasonal window = 5)", x = "Year", y = "Employed")

retail_employment |>
  model(STL(
    Employed ~ trend(window = 15) + season(window = "periodic"),
    robust = TRUE
  )) |>
  components() |>
  autoplot() +
  labs(title = "Robust STL with trend and periodic seasonality", x = "Year", y = "Employed")
