# 1 load package

library(tidyverse)
library(fpp3)
library(BVAR)
library(tsibble)

library(forecast)
library(seasonal)
library(glmnet)

# 2 data preparation

exchange_raw <- read_csv("data/EXCHUS.csv",
                     na = ".",
                     col_types = cols(
                     observation_date = col_date(format = "%Y-%m-%d"),
                     EXCHUS = col_double()))


head(exchange_raw)
View(exchange_raw)
 
Exchange <- exchange_raw |>
  transmute(Month = yearmonth(observation_date), exchange_rate = EXCHUS) |>
  as_tsibble(index = Month) 

head(Exchange)

has_gaps(Exchange)
index_var(Exchange)

# 2.1 data summary

Exchange |>
  as_tibble() |>
  summarise(
    start = min(Month),
    end = max(Month),
    observations = n(),
    missing = sum(is.na(exchange_rate))
  )

# 3 Exploratory Data Analysis
# 3.1 time-series plot

Exchange |>
  autoplot(exchange_rate) +
  labs(
    title = "USD/CNY Exchange Rate",
    x = "Month",
    y = "CNY per USD"
  ) +
  theme_minimal()

# 3.2 trend analysis

Exchange |>
  autoplot(exchange_rate) +
  geom_smooth(method = "loess", se = FALSE) +
  labs(
    title = "USD/CNY Exchange Rate with Trend",
    x = "Month",
    y = "CNY per USD"
  ) +
  theme_minimal()

# 3.3 log transformation

Exchange <- Exchange |>
  mutate(log_exchange = log(exchange_rate))
Exchange |> autoplot(log_exchange)

# 3.4 growth rate

Exchange <- Exchange |>
  mutate(
    growth_direct = 100 * difference(exchange_rate) / lag(exchange_rate),
    growth_logdiff = 100 * difference(log_exchange)
  )

Exchange |> autoplot(growth_direct)
Exchange |> autoplot(growth_logdiff)

#3.5 ACF

Exchange |>
  ACF(log_exchange) |>
  autoplot()

Exchange |>
  ACF(growth_logdiff) |>
  autoplot()

# 3.6 Seasonal Analysis

# Season Plot

Exchange |>
  gg_season(log_exchange) +
  labs(
    title = "Seasonal Pattern in USD/CNY Exchange Rate",
    y = "Log Exchange Rate"
  ) +
  theme_minimal()

# Subseries Plot

Exchange |>
  gg_subseries(log_exchange) +
  labs(
    title = "Subseries Plot: USD/CNY Exchange Rate",
    y = "Log Exchange Rate"
  )

# 4 External Predictors
# 4.1 import predictors data

us_rate_raw <- read_csv(
  "data/IR3TIB01USM156N.csv",
  na = ".",
  col_types = cols(
    observation_date = col_date(format = "%Y-%m-%d"),
    IR3TIB01USM156N = col_double()
  )
)
cn_rate_raw <- read_csv(
  "data/IR3TIB01CNM156N.csv",
  na = ".",
  col_types = cols(
    observation_date = col_date(format = "%Y-%m-%d"),
    IR3TIB01CNM156N = col_double()
  )
)
cn_inflation_raw <- read_csv(
  "data/CPALTT01CNM659N.csv",
  na = ".",
  col_types = cols(
    observation_date = col_date(format = "%Y-%m-%d"),
    CPALTT01CNM659N = col_double()
  )
)

us_cpi_raw <- read_csv("data/CPIAUCNS.csv",
                       na = ".",
                       col_types = cols(
                         observation_date = col_date(format = "%Y-%m-%d"),
                         CPIAUCNS = col_double()))

# 4.2 data transformation

us_cpi <- us_cpi_raw |>
  transmute(Month = yearmonth(observation_date),
            cpi = CPIAUCNS) |>
  as_tsibble(index = Month)

head(us_cpi)

us_cpi <- us_cpi |>
  mutate(inflation = 100 * (cpi - lag(cpi, 12)) / lag(cpi, 12)) |>
  mutate(cpi_log = log(cpi))


us_cpi |> autoplot(inflation)

us_rate <- us_rate_raw |>
  transmute(Month = yearmonth(observation_date),
            us_rate = IR3TIB01USM156N) |>
  as_tsibble(index = Month)

head(us_rate)
has_gaps(us_rate)

cn_rate <- cn_rate_raw |>
  transmute(Month = yearmonth(observation_date),
            cn_rate = IR3TIB01CNM156N) |>
  as_tsibble(index = Month)

head(cn_rate)
has_gaps(cn_rate)

cn_inflation <- cn_inflation_raw |>
  transmute(Month = yearmonth(observation_date),
            cn_inflation = CPALTT01CNM659N) |>
  as_tsibble(index = Month)

head(cn_inflation)
has_gaps(cn_inflation)

cn_inflation |> autoplot(cn_inflation)

# 4.3 data merging

Exchange_data <- Exchange |>
  as_tibble() |>
  left_join(as_tibble(us_rate), by = "Month") |>
  left_join(as_tibble(cn_rate), by = "Month") |>
  left_join(as_tibble(us_cpi) |>
              select(Month, inflation), by = "Month") |>
  left_join(as_tibble(cn_inflation), by = "Month") |>
  as_tsibble(index = Month)

head(Exchange_data)

# 4.4 Predictor Construction

Exchange_data <- Exchange_data |>
  mutate(rate_diff = cn_rate - us_rate,
         inflation_diff = cn_inflation - inflation)

Exchange_data |> autoplot(rate_diff)
Exchange_data |> autoplot(inflation_diff)

summary(Exchange_data)

# 4.5 lagged predictors

Exchange_data <- Exchange_data |>
  mutate(
    rate_diff_lag = lag(rate_diff, 2),
    inflation_diff_lag = lag(inflation_diff, 2)
  )

head(Exchange_data)

# 5 model estimation
# 5.1 model specification

Exchange_fit <- Exchange_data |>
  model(arima = ARIMA(log(exchange_rate)),
        ets   = ETS(log(exchange_rate)),
        naive = NAIVE(log(exchange_rate)),
        tslm = TSLM(log(exchange_rate) ~ trend() + season()),
        dynamic = ARIMA(log(exchange_rate) ~ rate_diff_lag + inflation_diff_lag))

#5.2 model summary

Exchange_fit |> select(arima) |> report()
Exchange_fit |> select(ets) |> report()
Exchange_fit |> select(naive) |> report()
Exchange_fit |> select(tslm) |> report()
Exchange_fit |> select(dynamic) |> report()

# 5.3 fitted values

Exchange_fit  |> 
  select(arima) |>
  augment() |>
  ggplot(aes(x = Month)) +
  geom_line(aes(y = exchange_rate,color = "Actual")) +
  geom_line(aes(y = .fitted, color = "Fitted")) +
  labs(
    title = "Fitted Values from ARIMA Model",
    y = "CNY per USD")

# 6 model diagnostics
# 6.1 residual analysis

Exchange_fit |> select(tslm) |> gg_tsresiduals()
Exchange_fit |> select(arima) |> gg_tsresiduals()
Exchange_fit |> select(ets) |> gg_tsresiduals()
Exchange_fit |> select(naive) |> gg_tsresiduals()
Exchange_fit |> select(dynamic) |> gg_tsresiduals()

# 6.2 Ljung-Box Test

Exchange_fit |>
  select(arima) |>
  augment() |>
  features(.innov, ljung_box, lag = 24, dof = 2)

# 7 Time-Series Cross-Validation

Exchange_fit_fc <- Exchange_data |>
  filter(Month < max(Month)) |>
  stretch_tsibble(.init = 96, .step = 1) |>
  model(arima = ARIMA(log(exchange_rate)),
        ets = ETS(log(exchange_rate)),
        naive = NAIVE(log(exchange_rate)),
        tslm = TSLM(log(exchange_rate) ~ trend() + season()),
        dynamic = ARIMA(log(exchange_rate) ~
                          rate_diff_lag + inflation_diff_lag))

Exchange_fit_fc <- Exchange_fit_fc |>
  forecast(
    new_data = new_data(
      Exchange_data |>
        filter(Month < max(Month)) |>
        stretch_tsibble(.init = 96, .step = 1),
      n = 1
    ) |>
      left_join(
        Exchange_data |>
          as_tibble() |>
          select(Month, rate_diff_lag, inflation_diff_lag),
        by = "Month"
      )
  )

# 8 Forecast Accuracy
# 8.1 Point Forecast Evaluation

Exchange_fit_fc |>
  accuracy(Exchange_data,
           measures = list(MAE = MAE, RMSE = RMSE))

# 8.2 Interval Forecast Evaluation

Exchange_fit_fc |>
  accuracy(Exchange_data,
           measures = list(Winkler = winkler_score),
           level = 95)

# 8.3 Diebold-Mariano Test

errs <- Exchange_fit_fc |>
  as_tibble() |>
  left_join(as_tibble(Exchange_data) |>
              select(Month, actual = exchange_rate),
            by = "Month") |>
  mutate(e = actual - .mean) |>
  select(Month, .model, e) |>
  pivot_wider(names_from = .model, values_from = e)

forecast::dm.test(errs$arima,
                  errs$naive,
                  h = 1, power = 2)


# 9 Final Forecast

# 9.1 Preferred Model
Exchange_fc <- Exchange_fit |>
  select(arima) |>
  forecast(h = 1)

Exchange_fc

# 9.2 Forecast Plot
Exchange_fc |>
  autoplot(Exchange_data) +
  labs(title = "Final USD/CNY Exchange Rate Forecast",
       x = "Month",
       y = "CNY per USD")

# 9.3 Prediction Intervals
Exchange_fc |>
  hilo(level = c(80, 95)) |>
  as_tibble() |>
  select(Month, .mean, `80%`, `95%`) |>
  print(width = Inf)











Exchange_fit |> select(arima) |> gg_tsresiduals()
Exchange_fit |>
  select(arima) |>
  augment() |>
  features(.innov, ljung_box, lag = 24, dof = 2)




library(ggplot2)
library(plotly)
plot_exchange_rate <- ggplot(Exchange, aes(x = Month, y = exchange_rate)) +
  geom_line(color = "blue") +
  labs(
    title = "USD/CNY Exchange Rate (2015-05–2025-04)",
    x = "Date",
    y = "Chinese Yuan per US Dollar"
  ) +
  theme_minimal()

ggplotly(plot_exchange_rate)



Exchange |>
  gg_season(exchange_rate, period = "year")

Exchange_fit |> select(arima) |> report()
Exchange_fit |> select(ets) |> report()
