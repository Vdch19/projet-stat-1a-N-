pisa <- read_sav("CY08MSP_STU_QQQ.SAV")
pisa_fr <- pisa %>% filter(CNT == "FRA")

summary(pisa_fr)

abs_3 <- pisa_fr$MISSSC
summary(abs_3)
str(abs_3)
sum(is.na(abs_3))  # 153 sur 6770
sum(abs_3==1,na.rm=TRUE)  # 766 oui 
(sum(abs_3==1,na.rm=TRUE)/6770)*100 # 11,31%
sum(abs_3==0,na.rm=TRUE)  # 5851 non 
(sum(abs_3==0,na.rm=TRUE)/6770)*100 # 86,42%
var(abs_3,na.rm=TRUE)  #0,10
# Le mode est donc NON 
library(ggplot2)
library(haven)
z <- factor(zap_labels(abs_3),exclude=NULL)
ggplot(data.frame(z),aes(z)) + geom_bar() +
  geom_text(stat = "count",aes(label = after_stat(count)), vjust = -0.5) +
  labs(
    title = "Absentéisme de plus de 3 mois (France)",
    x = "Réponses",
    y = "Nombre d'élèves")
# fait diagramme des réponses


abs_insec <- pisa_fr$ST261Q09JA
summary(abs_insec)
str(abs_insec)
sum(is.na(abs_insec))  # 6212 sur 6770
sum(abs_insec==1,na.rm=TRUE)  # 124 oui 
(sum(abs_insec==1,na.rm=TRUE)/6770)*100 # 1,83%
sum(abs_insec==2,na.rm=TRUE)  # 434 non 
(sum(abs_insec==2,na.rm=TRUE)/6770)*100 # 6,41%
# Le mode est NA donc incomplétude importante
var(abs_insec,na.rm=TRUE)    #0,17
class(abs_insec)
library(ggplot2)
library(haven)
x <- factor(zap_labels(abs_insec),exclude=NULL)
ggplot(data.frame(x),aes(x)) + geom_bar() +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5) +
  labs(
    title = "Absentéisme de plus de 3 mois pour cause d'insécurité (France)",
    x = "Réponses",
    y = "Nombre d'élèves")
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
var(abs_prix,na.rm=TRUE)  # 0,07
library(ggplot2)
library(haven)
y <- factor(zap_labels(abs_prix),exclude=NULL)
ggplot(data.frame(y),aes(y)) + geom_bar() +
  geom_text(stat = "count",aes(label = after_stat(count)), vjust = -0.5) +
  labs(
    title = "Absentéisme de plus de 3 mois car coûts scolaires trop élevés (France)",
    x = "Réponses",
    y = "Nombre d'élèves")
# fait diagramme des réponses

abs_malade <- pisa_fr$ST261Q08JA
summary(abs_malade)
str(abs_malade)
sum(is.na(abs_malade))  # 6118 sur 6770
sum(abs_malade==1,na.rm=TRUE)  # 487 oui 
(sum(abs_malade==1,na.rm=TRUE)/6770)*100 # 7,19%
sum(abs_malade==2,na.rm=TRUE)  # 165 non 
(sum(abs_malade==2,na.rm=TRUE)/6770)*100 # 2,44%
# Le mode est NA donc incomplétude importante
var(abs_3,na.rm=TRUE) # 0,10
library(ggplot2)
library(haven)
t <- factor(zap_labels(abs_malade),exclude=NULL)
ggplot(data.frame(t),aes(t)) + geom_bar() +
  geom_text(stat = "count",aes(label = after_stat(count)), vjust = -0.5)+
  labs(
    title = "Absentéisme de plus de 3 mois pour cause de maladies (France)",
    x = "Réponses",
    y = "Nombre d'élèves")
# fait diagramme des réponses

bullied <- pisa_fr$BULLIED
summary(bullied)
str(bullied)
sum(is.na(bullied))  # 310 sur 6770
sum(bullied<0,na.rm=TRUE) # 3773 sur 6770
(sum(bullied<0,na.rm=TRUE)/6770)*100 # 55%  sont moins exposés que la moyenne
sum(bullied=0,na.rm=TRUE) # 0
sum(bullied>0,na.rm=TRUE) # 2687 sur 6770
(sum(bullied>0,na.rm=TRUE)/6770)*100 # 39,7% sont plus exposés
