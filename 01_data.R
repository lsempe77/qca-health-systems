
initial_calibration <- read_excel("initial calibration.xlsx", sheet = "raw_selected_cols")

table(initial_calibration$out_raw)

Xplot(initial_calibration$out_raw, jitter = TRUE, cex = 0.8)

initial_calibration$out_cal <- calibrate(initial_calibration$out_raw, type = "fuzzy",
                                     thresholds = "e=0, c=0.1 , i=0.2",
                      logistic = T)

initial_calibration$out_d <- calibrate(initial_calibration$out_raw, type = "crisp",
                                         thresholds = "0.001")

plot(initial_calibration$out_raw,initial_calibration$out_cal)


plot(initial_calibration$out_cal)

plot(initial_calibration$out_d)

findTh(initial_calibration$`Indicators - calibrate`,3, hclustm = "single") # check values

initial_calibration$ind <- calibrate(initial_calibration$`Indicators - calibrate`, type = "fuzzy",
                                     thresholds = "i=1, c=25, e=50")

plot(initial_calibration$`Indicators - calibrate`,initial_calibration$ind)


Xplot(initial_calibration$`Indicators - calibrate`, jitter = TRUE, cex = 0.8)


Xplot(initial_calibration$ind, jitter = TRUE, cex = 0.8)

#




variable.names(initial_calibration)

both<-initial_calibration[,c(1,2,16,18,19,22,23,28,25,26,27)] %>% as.data.frame()

table(initial_calibration$`hw - calibrate`)
glimpse(both)

colnames(both)<-c("ID","Country",
                  "type",
                  "hw_pay_crisp", "facility_crisp",
                  "purch_fuzzy",
                  "target_fuzzy","ind_fuzzy",
                  "outcome_type", "out_cal",
                  "out_d")


#

anc<-both %>% filter (outcome_type == "anc")

#

institutional<-both %>% filter (outcome_type == "ins")

rm(initial_calibration)

