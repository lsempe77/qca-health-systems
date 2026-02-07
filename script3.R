assessment_score_Self_work <- read_excel("C:/Users/lucas/Downloads/assessment score_Self work.xlsx")

glimpse(assessment_score_Self_work)

table(assessment_score_Self_work$Inst)

rs<-assessment_score_Self_work %>% 
  filter (Inst=="NIH Toolbox Flanker Inhibitory Control and Attention Age 12+ v2.1 (Spanish for 18+)") %>% 
  filter (!is.na(RawScore))%>%
  pull (RawScore) 

m2 <- 10
s2 <- 3
s1 <- sd(rs)
m1 <-mean(rs)

rs2 <- m2 + (rs-m1)  * (s2/s1)

    # 10 + (3 -19)

mean (rs2)
sd(rs2)


ma<-max(rs)

mi<-min(rs)

(rs – mi) / (ma-mi)


rs2 %>% as.data.frame() %>% 
  ggplot + 
  geom_histogram(aes(.), bins = 100) + theme_light()

rs %>% as.data.frame() %>% 
  ggplot + 
  geom_histogram(aes(.), bins = 100) + theme_light()
