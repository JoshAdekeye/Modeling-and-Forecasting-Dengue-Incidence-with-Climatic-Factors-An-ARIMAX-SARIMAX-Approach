## Load libraries
library(forecast)
library(tseries)
library(ggplot2)
library(lmtest)
library(Metrics)
library(tidyverse)

## Import the data
data <- read_csv("C:/Users/ADMIN/Desktop/Time Series Session/Datasets/Dengue_ARIMAX_Dataset.csv")

## Inspect the data
glimpse(data)

## Visualize Dengue Cases
ggplot(data, aes(Date, Dengue_Cases)) +
  geom_line(color = "steelblue") +
  labs(
    title = "Monthly Dengue Cases",
    x = "Date",
    y = "Cases"
  ) +
  theme_minimal()

## Create Time Series Object
dengue_ts <- ts(
  data$Dengue_Cases,
  start = c(2016,1),
  frequency = 12
)

plot(
  dengue_ts,
  main="Monthly Dengue Cases",
  ylab="Cases",
  col = "steelblue"
)

## Check Stationarity
## ADF Test
adf.test(dengue_ts)

## The ADF test indicated that the original dengue cases series was non-stationary (ADF = -2.95, p = 0.183). Consequently, first-order differencing was applied to achieve stationarity before model estimation.

## Difference 
dengue_diff <- diff(dengue_ts)

plot(dengue_diff)

adf.test(dengue_diff)

## After applying first-order differencing, the Augmented Dickey-Fuller test confirmed stationarity of the dengue cases series (ADF = -6.27, p < 0.01). Therefore, the differenced series was considered suitable for ARIMA/ARIMAX model estimation.

## Examine ACF and PACF
par(mfrow=c(1,2))

acf(dengue_diff,
    main="ACF")

pacf(dengue_diff,
     main="PACF")

## Prepare Exogenous Variables
xreg <- as.matrix(
  data[,c("Rainfall_mm",
          "Temperature_C")]
)

head(xreg)

## Correlation Analysis
cor(
  data[,c(
    "Dengue_Cases",
    "Rainfall_mm",
    "Temperature_C"
  )]
)

## Rainfall and Dengue Cases (r = 0.566):
## There is a moderate positive relationship between rainfall and dengue cases, suggesting that higher rainfall levels tend to be associated with an increase in dengue incidence. This may be due to increased mosquito breeding sites created by accumulated water.

## Temperature and Dengue Cases (r = 0.184):
## There is a weak positive relationship between temperature and dengue cases, indicating that higher temperatures are associated with a slight increase in dengue incidence. The relationship is positive but relatively weak.

## Rainfall and Temperature (r = -0.065):
## There is a very weak negative relationship between rainfall and temperature, suggesting virtually no linear association between the two climatic variables.

## Fit ARIMAX Model Automatically
arimax_model <- auto.arima(
  dengue_ts,
  xreg = xreg,
  stepwise = FALSE,
  approximation = FALSE
)

summary(arimax_model)

## This model incorporates:
## A non-seasonal autoregressive component of order 1 [AR(1)]
## Seasonal moving average components of order 2 [SMA(2)]
## Rainfall and temperature as exogenous variables.

## Model Coefficients
## AR(1) Component, Coefficient = 0.8311
## Interpretation: The positive AR(1) coefficient indicates strong persistence in dengue cases, meaning that current dengue incidence is strongly influenced by the previous month's incidence.

## Seasonal MA Components
## SMA(1) = 0.1455
## SMA(2) = 0.2863
## Interpretation: The seasonal moving average terms suggest the presence of annual seasonal patterns in dengue transmission, which are being captured by the model.

## Rainfall Effect
## Coefficient = 1.8004
## Standard Error = 0.2819
## Interpretation: Holding temperature constant, a one-unit increase in rainfall is associated with an average increase of approximately 1.8 dengue cases. This indicates that rainfall is an important predictor of dengue transmission.

## Temperature Effect
## Coefficient = 3.0074
## Standard Error = 0.7075
## Interpretation: Holding rainfall constant, a one-degree Celsius increase in temperature is associated with an average increase of approximately 3 dengue cases, suggesting that warmer conditions favor dengue transmission.

## The model demonstrates strong predictive performance, with a Mean Absolute Percentage Error (MAPE) of 5.76%, indicating that forecasts deviate from actual values by approximately 5.8% on average. The low RMSE and MAE values further suggest good forecasting accuracy.

## The ARIMAX(1,0,0)(0,0,2)[12] model successfully captured both temporal and seasonal patterns in dengue incidence while accounting for the effects of rainfall and temperature. Both climatic variables showed positive associations with dengue cases, and the model exhibited excellent predictive accuracy, making it suitable for forecasting future dengue outbreaks.

## Residual Diagnostics
checkresiduals(arimax_model)

## The Ljung–Box test indicated that the residuals were not significantly autocorrelated (Q = 29.047, df = 21, p = 0.113). This suggests that the residuals behave like white noise and that the ARIMAX model adequately captured the underlying temporal structure of the dengue incidence series.

## Normality Test
shapiro.test(
  residuals(arimax_model)
)

## The Shapiro–Wilk test showed that the residuals were approximately normally distributed (W = 0.983, p = 0.124). Therefore, there was no evidence of a significant departure from normality, indicating that the ARIMAX model satisfied the normality assumption.

## Forecasting
## Suppose we want to forecast the next 12 months.
## Create Future Exogenous Variables
## These must be known or estimated.
future_xreg <- matrix(
  c(
    90,28,
    92,28,
    95,29,
    96,29,
    98,29,
    99,30,
    100,30,
    98,29,
    95,29,
    93,28,
    91,28,
    90,28
  ),
  ncol = 2,
  byrow = TRUE
)

colnames(future_xreg) <-
  c("Rainfall_mm",
    "Temperature_C")

## Generate Forecasts
future_forecast <- forecast(
  arimax_model,
  xreg = future_xreg,
  h = 12
)

future_forecast

## Trend Interpretation
## The forecasts suggest that dengue incidence is expected to increase gradually during the first half of 2026, rising from approximately 239 cases in January to a peak of about 267 cases in July. Thereafter, the number of cases is projected to decline steadily, reaching approximately 235 cases by December 2026.

## Prediction Intervals
## The model also provides uncertainty bounds around the forecasts:
## 80% Prediction Interval: Range within which future cases are expected to fall with 80% confidence.
## 95% Prediction Interval: Range within which future cases are expected to fall with 95% confidence.

## For example:
## July 2026 forecast: 267 cases
## 95% Prediction Interval: 214 to 320 cases
## Interpretation: Although the most likely number of dengue cases in July 2026 is approximately 267, the actual number could reasonably range from about 214 to 320 cases, reflecting uncertainty in future disease transmission and climatic conditions.

## Forecasts generated from the ARIMAX(1,0,0)(0,0,2)[12] model indicated that dengue incidence is expected to rise from approximately 239 cases in January 2026 to a peak of 267 cases in July 2026 before declining to about 235 cases by December 2026. The forecasted pattern suggests seasonal fluctuations in dengue transmission, with higher incidence occurring during the middle months of the year. Prediction intervals indicated moderate uncertainty around the forecasts, with wider intervals observed at longer forecast horizons.

## The ARIMAX model predicts a moderate increase in dengue cases during the first half of 2026, followed by a gradual decline toward the end of the year. Peak transmission is expected around July 2026, emphasizing the need for intensified vector control and public health interventions before and during the high-risk period.

## Plot Forecast
autoplot(future_forecast) +
  ggtitle("12-Month Dengue Forecast") +
  theme_minimal()

