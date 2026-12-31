pisa <- read_sav("CY08MSP_STU_QQQ.SAV")
pisa_fr <- pisa %>% filter(CNT == "FRA")

summary(pisa_fr)

abs_insec <- pisa_fr$ST261Q09JA
summary(abs_insec)
str(abs_insec)
sum(is.na(abs_insec))  # 6212 sur 6770
sum(abs_insec==1,na.rm=TRUE)  # 124 oui 
(sum(abs_insec==1,na.rm=TRUE)/6770)*100 # 1,83%
sum(abs_insec==2,na.rm=TRUE)  # 434 non 
(sum(abs_insec==2,na.rm=TRUE)/6770)*100 # 6,41%
# Le mode est NA donc incomplétude importante
class(abs_insec)
library(ggplot2)
library(haven)
x <- factor(zap_labels(abs_insec),exclude=NULL)
ggplot(data.frame(x),aes(x)) + geom_bar() + geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5) 
# fait diagramme des réponses


abs_work <- pisa_fr$ST261Q07JA
summary(abs_work)
str(abs_work)
sum(is.na(abs_work))  # 6770 sur 6770 donc PAS INTERESSANTE


abs_prix <- pisa_fr$ST261Q10JA
summary(abs_prix)
str(abs_prix)
sum(is.na(abs_prix))  # 6228 sur 6770
sum(abs_prix==1,na.rm=TRUE)  # 40 oui 
(sum(abs_prix==1,na.rm=TRUE)/6770)*100 # 0,59%
sum(abs_prix==2,na.rm=TRUE)  # 502 non 
(sum(abs_prix==2,na.rm=TRUE)/6770)*100 # 7,41%
# Le mode est NA donc incomplétude importante
library(ggplot2)
library(haven)
y <- factor(zap_labels(abs_prix),exclude=NULL)
ggplot(data.frame(y),aes(y)) + geom_bar() + geom_text(stat = "count",aes(label = after_stat(count)), vjust = -0.5) 
# fait diagramme des réponses

bullied <- pisa_fr$BULLIED
summary(bullied)
str(bullied)
sum(is.na(bullied))  # 310 sur 6770
sum(bullied<0,na.rm=TRUE) # 3773 sur 6770
(sum(bullied<0,na.rm=TRUE)/6770)*100 # 55%  sont moins exposés que la moyenne
sum(bullied=0,na.rm=TRUE) # 0
sum(bullied>0,na.rm=TRUE) # 2687 sur 6770
(sum(bullied>0,na.rm=TRUE)/6770)*100 # 39,7% sont plus éxposés
