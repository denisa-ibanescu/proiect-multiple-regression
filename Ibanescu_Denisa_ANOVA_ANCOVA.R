#PROIECT RM
#PARTEA 1 
############
setwd("C:/Users/Denisa/Desktop/an 2/regresie multipa - analiza variantei si covariantei/proiect")
tips <- read.csv("C:/Users/Denisa/Desktop/an 2/regresie multipa - analiza variantei si covariantei/proiect/tip.csv")

library(foreign)
library(psych)
library(pastecs)
library(tidyr)
library(lm.beta)
library(Hmisc)
library(dplyr)
library(caret)
library(fastDummies)
library(eatATA)
library(lubridate)
library(stringr)
library(editrules)
library(car)
library(carData)
library(nortest)
library(compute.es)
library(car)
library(ggplot2)
library(multcomp)
library(pastecs)
library(WRS2)
library(pwr)
library(effects)

#verificare variabile nule sau NA
sum(is.na(tips))
any(is.na(tips))
tips

#tipul variabilelor
sapply(tips,class)
#tips$tip<-as.numeric(as.character(tips$tip))
tips$sex<-as.factor(tips$sex)
tips$smoker<-as.factor(tips$smoker)
tips$day<-as.factor(tips$day)
tips$time<-as.factor(tips$time)
sapply(tips,class)

#tipul bazei de date
class(tips)  

#statistici descriptive
str(tips)
glimpse(tips)
summary(tips)
stat.desc(tips)

#statistici descriptive pe grupe
describeBy(tips$tip, tips$sex)
describeBy(tips$tip, tips$smoker)
describeBy(tips$tip, tips$day)
describeBy(tips$tip, tips$time)

#grafice variabile numerice
hist(tips$total_bill,
     main = "Total Bill",
     ylab = "Frequency",
     col = "lightpink")

hist(tips$tip,
     main = "Tip",
     ylab = "Frequency",
     col = "lightpink")

hist(tips$size,
     main = "Size of the party",
     ylab = "Frequency",
     col = "lightpink")

#grafice variabile calitative
barplot(table(tips$sex),
        main = "Gender",
        ylab = "Frequency",
        col = "lightblue")

barplot(table(tips$smoker),
        main = "Smoker",
        ylab = "Frequency",
        col = "lightblue")

barplot(table(tips$day),
        main = "Week day of the reservation",
        ylab = "Frequency",
        col = "lightblue")

barplot(table(tips$time),
        main = "Time of the reservation",
        ylab = "Frequency",
        col = "lightblue")


#####################################################################################
#ANOVA
#tip~day
#####################################################################################
attach(tips)
plot(tip~day, data=tips)

#Estimarea indicatorilor statistici descriptivi pentru grupele determinate de variabila day 
by(tips$tip, tips$day, stat.desc)

#Testarea ipotezei de homoscedasticitate
leveneTest(tips$tip, tips$day, center=median)

#Testarea ipotezei de normalitate
by(tips$tip, tips$day, shapiro.test)
#kolmogorov smirnov
by(tips$tip,tips$day, lillie.test)

##Estimarea modelului de regresie
#variabila predictor/independenta este variabila calitativa cu 4 categorii
tips$day <- factor(tips$day, ordered = FALSE)
tips$day <- relevel(tips$day, ref = "Sat")
ModelA<-lm(tip~day, data=tips)
summary(ModelA)

##Estimare ANOVA
ModelB<-aov(tip~day, data=tips)
summary(ModelB)
plot(ModelB)

##Contraste
#stabilirea contrastelor
contrasts(tips$day)<-contr.helmert(4)
tips$day
#propriile contraste
contrasts(tips$day)<-cbind(c(-2,1,1,0),c(0,-1,1,-2))
tips$day

ModelC<-aov(tip~day,data=tips)
summary.lm(ModelC)
summary(ModelC)

##Analiza trendului
contrasts(tips$day)<-contr.poly(4)
ModelT<-aov(tip~day, data=tips)
summary.lm(ModelT)

##Teste Post hoc
pairwise.t.test(tips$tip, tips$day, p.adjust.method="BH")
pairwise.t.test(tips$tip, tips$day, p.adjust.method="bonferroni")

ModelB<-aov(tip~day,data=tips)
postHocs<-glht(ModelB, linfct = mcp(day = "Tukey"))
summary(postHocs)
confint(postHocs)

ModelA<-lm(tip~day, data=tips)
postHocsd<-glht(ModelA, linfct = mcp(day = "Dunnett"))
summary(postHocsd)
confint(postHocsd)

##Calcularea dimensiunii efectului
#mes(meangroup1, meangroup2, sdgroup1, sdgroup2, ngroup1, ngroup2)
#sat mean:2.9931034 sd:1.6310143 n:87
#sun mean:3.2551316 sd:1.2348803 n:76  
#fri mean:2.7347368 sd:1.0195771 n:19
#thu mean:2.7714516 sd:1.2402232 n:62

#comparam saturday cu sunday
mes(2.9931034, 3.2551316, 1.6310143, 1.2348803, 87, 76)
#comparam saturday cu friday
mes(2.9931034, 2.7347368, 1.6310143, 1.0195771, 87, 19)
#comparam saturday cu thursday
mes(2.9931034, 2.7714516, 1.6310143, 1.2402232, 87, 62)
#comparam sunday cu friday
mes(3.2551316, 2.7347368, 1.2348803, 1.0195771, 76, 19)
#comparam sunday cu thursday
mes(3.2551316, 2.7714516, 1.2348803, 1.2402232, 76, 62)
#comparam friday cu thursday
mes(2.7347368, 2.7714516, 1.0195771, 1.2402232, 19, 62)

# ##ANOVA robusta
# tipsr<-unstack(tips, tip ~ day)
# tipsr
# #trimmed mean
# t1way(tip ~ day, data=tipsr,tr=.1)
# #compararea medianelor
# med1way(tip ~ day, data=tipsr)
# #bootstrap+trimmed mean
# t1waybt(tip ~ day, data=tipsr, tr=.2, nboot=599)


#####################################################################################
#ANCOVA
#tip~total_bill+day
#####################################################################################
attach(tips)
tips$day <- factor(tips$day, ordered = FALSE)
tips$day <- relevel(tips$day, ref = "Sat")

#Statistici descriptive pentru valoarea tipsului
by(tips$tip,tips$day,stat.desc)
#Statistici descriptive pentru valoarea totala a bonului
by(tips$total_bill,tips$day,stat.desc)

#tips$total_bill<-as.factor(tips$total_bill)
#Testarea ipotezei de homoscedasticitate
leveneTest(tips$tip, tips$day, center=median)

#Testarea ipotezei de normalitate
by(tips$tip, tips$day, shapiro.test)
#kolmogorov smirnov
by(tips$tip, tips$day, lillie.test)

#Covariata (total_bill) este independenta de variabila day?
ModelA2=aov(total_bill~day)
summary(ModelA2)

#Modelul ANOVA 
Model1=aov(tip~day, data=tips)
#Estimare model ANCOVA
ModelB2=aov(tip~total_bill+day, data=tips)
summary(ModelB2)
Anova(ModelB2, type="III")

ModelC2=aov(tip~day+total_bill, data=tips)
summary(ModelC2)
Anova(ModelC2, type="III")

#Estimarea legaturii dintre tip si factorii de influenta
#valoarea totala a bonului si ziua comenzii
ModelANC=lm(tip~total_bill+day, data=tips)
summary(ModelANC)

##Contraste
contrasts(tips$day)<-contr.helmert(4)

#contrasts(tips$day)<-cbind(c(-2,1,1,0),c(0,-1,1,-2))
ModelB2=aov(tip~total_bill+day, data=tips)	
summary.lm(ModelB2)
Anova(ModelB2, type="III")

##Teste Post hoc
postHocs2<-glht(ModelB2, linfct = mcp(day = "Tukey"))
summary(postHocs2)
confint(postHocs2)

postHocsd2<-glht(ModelB2, linfct = mcp(day = "Dunnett"))
summary(postHocsd2)
confint(postHocsd2)

##Testarea omogenitatii pantelor de regresie
#include interactiunea dintre covariata si variabila predictor
ModelD2<-aov(tip~total_bill+day+day:total_bill, data=tips)
Anova(ModelD2, type="III")

##Calcularea marimii efectului
#pt contraste ortogonale
contrasts(tips$day)<-contr.helmert(4)
ModelB2=aov(tip~total_bill+day, data=tips)	
summary.lm(ModelB2)

ModelB2=aov(tip~total_bill+day, data=tips)
adjustedMean2=effect("day",ModelB2,se=TRUE)
summary(adjustedMean2)

adjustedMean2$se
n=c(87,76,19,62)
adjustedMean2$se*sqrt(n)

##Calcularea dimensiunii efectului
#mes(meangroup1, meangroup2, sdgroup1, sdgroup2, ngroup1, ngroup2)
#sat mean:2.924497  sd:0.9601932  n:87
#sun mean:3.085137  sd:0.5159075  n:76  
#fri mean:3.010483  sd:2.2038981  n:19
#thu mean:2.991600  sd:1.0338365  n:62

#comparam saturday cu sunday
mes(2.924497, 3.085137, 0.9601932, 0.5159075, 87, 76)
#comparam saturday cu friday
mes(2.924497, 3.010483, 0.9601932, 2.2038981, 87, 19)
#comparam saturday cu thursday
mes(2.924497, 2.991600, 0.9601932, 1.0338365, 87, 62)
#comparam sunday cu friday
mes(3.085137, 3.010483, 0.5159075, 2.2038981, 76, 19)
#comparam sunday cu thursday
mes(3.085137, 2.991600, 0.5159075, 1.0338365, 76, 62)
#comparam friday cu thursday
mes(3.010483, 2.991600, 2.2038981, 1.0338365, 19, 62)


#####################################################################################
#ANOVA BIFACTORIALA
#tip~day+time
#####################################################################################
attach(tips)
tips$day <- factor(tips$day, ordered = FALSE)
tips$day <- relevel(tips$day, ref = "Sat")

#Estimarea indicatorilor statistici descriptivi
by(tips$tip,list(tips$time,tips$day), stat.desc)

#Testarea ipotezei de homoscedasticitate
leveneTest(tip,interaction(day,time),center=median)

##Estimarea modelului de regresie
ModelTip=lm(tip~day+time+day*time)
summary(ModelTip)

##Contrasts
contrasts(tips$day)<-contr.helmert(4)
tips$day

tips$time<-as.factor(as.character(tips$time))
contrasts(tips$time)=contr.helmert(2)
tips$time

ModelTip2=aov(tip~day+time+day*time, data=tips)
Anova(ModelTip2, type="III")
summary.lm(ModelTip2)

##Teste Post hoc
ModelTip2<-aov(tip~day+time+day*time, data=tips)

pairwise.t.test(tip, day, p.adjust.method="BH")
pairwise.t.test(tip, day, p.adjust.method="bonferroni")

postHocs3<-glht(ModelTip2, linfct = mcp(day = "Tukey"))
summary(postHocs3)
confint(postHocs3)

postHocsd3<-glht(ModelTip2, linfct = mcp(day = "Dunnett"))
summary(postHocsd3)
confint(postHocsd3)

#ANCOVA BIFACTORIALA ROBUSTA
#ANOVA bifactorială robustă bazată pe trimmed means nu poate fi aplicată 
#deoarece designul factorial este incomplet, 
#existând combinații lipsă între factorii day și time

##Calcularea marimii efectelor
#model incomplet nu se poate calcula
omega_factorial<-function(n, a, b, ssa, ssb, ssab, ssr)
{
  MSa<-SSa/(a-1)
  MSb<-ssb/(b-1)
  MSab<-SSab/((a-1)*(b-1))
  MSr<-SSr/(a*b*(n-1))
  varA<-((a-1) (MSa-MSr))/(n*a*b)
  varB<-((b-1) (MS-MS))/(n*a*b)
  varAB<-((a-1)* (b-1)* (MSab-MSr))/(n*a*b)
  varTotal <-varA + varB + varAB + MSr
  print(paste("Omega-Squared A: ", varA/varTotal))
  print(paste("Omega-Squared B: ", varB/varTotal))
  print(paste("Omega-Squared AB: ", varAB/varTotal))
}
omega_factorial (8, 2, 3, 169, 3332, 1978, 3488)

##Calcularea dimensiunii efectelor
#mes(meangroup1, meangroup2, sdgroup1, sdgroup2, ngroup1, ngroup2)

#lunch
#fri mean:2.3828571 sd:0.6629659  n:7
#thu mean:2.7677049 sd:1.2501618  n:61
#celelalte zile nu au lunch

#comparam friday cu thursday
mes(2.3828571, 2.7677049, 0.6629659, 1.2501618, 7, 61)

#dinner
#sat mean:2.9931034 sd:1.6310143  n:87
#sun mean:3.2551316 sd:1.2348803  n:76  
#fri mean:2.94      sd:1.1560985  n:12
#thu mean:3         sd:NA         n:1  - nu se poate compara

#comparam saturday cu sunday
mes(2.9931034, 3.2551316, 1.6310143, 1.2348803, 87, 76)
#comparam saturday cu friday
mes(2.9931034, 2.94, 1.6310143, 1.1560985, 87, 12)
#comparam saturday cu thursday
mes(2.9931034, 3, 1.6310143, NA, 87, 61)
#comparam sunday cu friday
mes(3.2551316, 2.94, 1.2348803, 1.1560985, 76, 12)
#comparam sunday cu thursday
mes(3.2551316, 3, 1.2348803, NA, 76, 61)
#comparam friday cu thursday
mes(2.94, 3, 1.1560985, NA, 12, 61)

