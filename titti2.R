tourist_tsbl <- tourist_tsbl |>
  select(`No of Tourists`) |>
  filter_index("2010 Q1" ~ .)

train <- tourist_tsbl |>
  select(`No of Tourists`) |>
  filter_index(. ~ "2017 Q4")

fit_arima <- train |> model(ARIMA(`No of Tourists`,stepwise = FALSE, approx = FALSE))
fit_sarima <- train |> model(ARIMA(`No of Tourists` ~ pdq(0,1,1) + PDQ(0,1,1)))
fit_ets <- train |> model(ETS(`No of Tourists`))
fit_tslm <- train |> model(TSLM(`No of Tourists` ~ trend() + season()))

# Generate forecasts and compare accuracy over the test set
bind_rows(
  fit_arima |> accuracy(),
  fit_sarima |> accuracy(),
  fit_ets |> accuracy(),
  fit_tslm |> accuracy(),
  fit_arima |> forecast(h = 8) |> accuracy(tourist_tsbl),
  fit_sarima |> forecast(h = 8) |> accuracy(tourist_tsbl),
  fit_ets |> forecast(h = 8) |> accuracy(tourist_tsbl),
  fit_tslm |> forecast(h = 8) |> accuracy(tourist_tsbl)
  
) |>
  select(-ME, -MPE, -ACF1)


p1<-fit_arima |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - ARIMA",
       y="",
       x = "") + theme_light()

p2<-fit_sarima |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - SARIMA",
       y="",
       x = "") + theme_light()

p3<-fit_ets |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - ETS",
       y="",
       x = "") + theme_light()

p4<-fit_tslm |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - TSLM",
       y="",
       x = "") + theme_light()

p1/p2/p3/p4

###

fit_arima_full <- tourist_tsbl |> model(ARIMA(`No of Tourists`,stepwise = FALSE, approx = FALSE))
fit_sarima_full <- tourist_tsbl |> model(ARIMA(`No of Tourists` ~ pdq(0,1,1) + PDQ(0,1,1)))
fit_ets_full <- tourist_tsbl |> model(ETS(`No of Tourists`))
fit_tslm_full <- tourist_tsbl |> model(TSLM(`No of Tourists` ~ trend() + season()))

p1f<-fit_arima_full |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - ARIMA",
       y="",
       x = "") + theme_light()

p2f<-fit_sarima_full |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - SARIMA",
       y="",
       x = "") + theme_light()

p3f<-fit_ets_full |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - ETS",
       y="",
       x = "") + theme_light()

p4f<-fit_tslm_full |> forecast(h=20) |>
  autoplot(tourist_tsbl) +
  labs(title = "Forecast turists in the UK - TSLM",
       y="",
       x = "") + theme_light()

p1f/p2f/p3f/p4f

fit_arima_full |> forecast(h=24) %>% print (n=30)
fit_sarima_full |> forecast(h=24) %>% print (n=30)
fit_ets_full |> forecast(h=24) %>% print (n=30)
fit_tslm_full |> forecast(h=24) %>% print (n=30)

