pisa <- read_sav("CY08MSP_STU_QQQ.SAV")
pisa_fr <- pisa %>% filter(CNT == "FRA")

summary(pisa_fr)

abs <- pisa_fr$ST261Q09JA
summary(abs)
sum(is.na(abs))  # 6212 sur 6770
sum(abs==1,na.rm=TRUE)  # 124 oui 
(sum(abs==1,na.rm=TRUE)/6770)*100 # 1,83%
sum(abs==2,na.rm=TRUE)  # 434 non 
(sum(abs==2,na.rm=TRUE)/6770)*100 # 6,41%
# Le mode est NA donc incomplétude importante

class(abs)

library(ggplot2)
x <- factor(as.numeric(unclass(abs)),exclude=NULL)
ggplot(data.frame(x),aes(x)) + geom_bar() # fait diagramme des réponses


