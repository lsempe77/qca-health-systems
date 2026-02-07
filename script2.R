NHA_indicators <- read_excel("C:/Users/lucas/Downloads/NHA indicators.xlsx")

NHA_indicators <- NHA_indicators[2:1399,]

countries<-unique(initial_calibration$Country)

countries[4]<-"United Republic of Tanzania"

ex<-NHA_indicators %>% 
  filter (Countries %in% countries) %>% select(-...3) %>%
  pivot_longer(`2010`:`2019`, names_to = "year") %>% 
  mutate(value=as.numeric(value)) %>%
  group_by(Countries,Indicators) %>%
  mutate(value=mean(value,na.rm=T)) %>% 
  filter (year =="2019")

in1 <- ex %>% group_by(Indicators) %>% tally() %>% filter (n==12) %>% pull (Indicators)

nha<-NHA_indicators %>% 
  filter (Countries %in% countries) %>% select(-...3) %>%
  filter (Indicators %in% in1) %>%
  pivot_longer(`2010`:`2019`, names_to = "year") %>% 
  mutate(value=as.numeric(value)) %>%
  group_by(Countries,Indicators) %>%
  mutate(value=mean(value,na.rm=T)) %>% 
  filter (year =="2019") %>%
  mutate(Indicators=dplyr::recode(Indicators,
                           `Current Health Expenditure (CHE) as % Gross Domestic Product (GDP)`="expend_gdp",
                           `Current Health Expenditure (CHE) per Capita in US$`="expend_capita_us",
                           `Domestic General Government Health Expenditure (GGHE-D)`="domestic_expend_usd",
                           `External Health Expenditure (EXT)`="external_expend_usd",
                           `External Health Expenditure (EXT) as % of Current Health Expenditure (CHE)`="external_expend_ratio_expend",
                           `Gross Domestic Product (GDP) per Capita in US$`="gdp_per_capita"
                           ))

nha<-nha %>%
  pivot_wider(names_from = Indicators) %>% select(-year)
