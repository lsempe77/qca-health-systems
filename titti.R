library(tsibble)
library(fable)
library(feasts)

Tourist_numbers <- read_excel("C:/Users/lucas/Downloads/Tourist numbers (1).xlsx", 
                                    range = "A1:C41")

tourist_tsbl <- Tourist_numbers %>% mutate(yq = yearquarter(as.character(Quarter))) %>%
  as_tsibble(index = yq)

tourist_tsbl |> 
  model(
    classical_decomposition(`No of Tourists`, type = "multiplicative")
  ) |>
  components() |>
  autoplot() +
  labs(title = "Classical multiplicative decomposition of total
                  number of tourists in UK") + theme_light()



###


fit<-tourist_tsbl |>
  model(
    arima011011 = ARIMA(`No of Tourists` ~ pdq(0,1,1) + PDQ(0,1,1)),
    arima012011 = ARIMA(`No of Tourists` ~ pdq(0,1,2) + PDQ(0,1,1)),
    arima210011 = ARIMA(`No of Tourists` ~ pdq(2,1,0) + PDQ(0,1,1)),
    arima210012 = ARIMA(`No of Tourists` ~ pdq(2,1,0) + PDQ(0,1,2)),
    auto = ARIMA(`No of Tourists`, stepwise = FALSE, approx = FALSE),
    ets = ETS(`No of Tourists`),
    tslm= TSLM(`No of Tourists` ~ trend() + season()))
    

glance(fit)
fit |> pivot_longer(everything(), names_to = "Model name",
                    values_to = "Orders")

fit |> select(arima011011) |> gg_tsresiduals(lag=12)

fit |> select(tslm) |> gg_tsresiduals(lag=12)


forecast(fit, h=20) |>
  filter(.model=='tslm') |>
  autoplot(tourist_tsbl) +
  labs(title = "Turists in the UK",
       y="Number of people (thousands)",
       x = "") + theme_light()


forecast(fit, h=20) |>
  filter(.model=='arima011011') |>
  autoplot(tourist_tsbl) +
  labs(title = "Turists in the UK",
       y="Number of people (thousands)",
       x = "") + theme_light()

