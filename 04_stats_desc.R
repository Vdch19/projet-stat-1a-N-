pisa <- read_sav("CY08MSP_STU_QQQ.SAV")
pisa_fr <- pisa %>% filter(CNT == "FRA")

summary(pisa_fr)
#hello hi 
