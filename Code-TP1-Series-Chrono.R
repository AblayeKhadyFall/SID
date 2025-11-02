#---- Chargement des packages ----
# Définir le fuseau horaire, nécessaire pour le bon chargement des packages

Sys.setenv(TZ = "UTC")
library(forecast)
library(USgas)
library(ggplot2)
library(tseries)
library(tidyverse)
library(TSstudio)
library(plotly)
library(stats)
library(dplyr)
library(dygraphs)
library(lubridate)
library(ggfortify)
library(urca)
library(zoo)
library(TSA)

# ----  chargement des donnees ----
donnees=read.table(file.choose(),sep=";",header=T)
str(donnees)
attach(donnees)

head(donnees, 5)
tail(donnees, 3)

class(IPC) # nature des donnees
is.ts(IPC) # est-ce une serie temporelle ? 

boxplot(IPC)

# ---- Conversion de la serie brute en TS ----

base=ts(IPC,start=c(2009,1), end=c(2015,12)
        ,frequency=12)
class(base)
is.ts(base)
ts_info(base)
str(base)

# Recuperation du temps comme vecteur 
# pas de temps: 1/12 pour le mois

temps=as.vector(time(base))
head(temps,3)

# Creation de la variable années
annees = trunc(temps)
head(annees,13)

# Combinaison du vecteur des donnees, 
# du mois et de l'annees en data.frame

base1=as.vector(base)
IP=as.data.frame(cbind(annees,base1))
head(IP,3)

# Creation de la variable mois: désignée ici par: mouth
# groupe d'annee

IP=IP %>%
  group_by(annees) %>%
  mutate(mouth = row_number())

head(IP)

# Ecriture de la base sous forme de matrice: anneé en colonne mois en ligne
mat= IP %>%
  spread(annees,base1)                                 

head(mat)

# min et max par annees
IP %>%
  group_by(annees) %>%
  summarise(min = min(base1),
            max = max(base1))


# ---- Representation graphique ----
# Analyse exploratoire des données

autoplot(base) + ggtitle("Indice Prix de Consommation") +
  xlab("Annes") + ylab("Francs")

plot_ly(data = donnees,
        x = ~ temps,
        y = ~ IPC, 
        type = "scatter",
        mode = "line") %>%
  layout(title = "Indice Prix de Consommation",
         yaxis = list(title = "Francs"),
         xaxis = list(title = "Source: ANSD"))

# ---- Etude de la saisonnalité ----

ts_seasonal(base, type = "all")

monthplot(base, col="blue", lwd=2)

# explorer un potentiel effet saison. 
# Ici, il s’agit des mois à l’intérieur des annees.

ggseasonplot(base,  season.labels="week") +
  ylab("Indice") +
  ggtitle("Seasonal plot: Indice pris de consommation") 

# Ici, il n’y a pas de saisonnalité, car on ne 
# voit pas un pic ou un creux spécifique 
# à un mois de l'annee.

ggseasonplot(base, polar=TRUE) +
  ylab("indice") +
  ggtitle("Seasonal plot: Indice pris de consommation") 

# pas de creux specifique à un mois de l'annee

# ---- Modele de decomposition ----

## ---- Methode analytique ----

# Nouvelle base avec moyenne et ecart-type par annees

base3= IP %>%
  group_by(annees) %>%
  summarise(ip_mean = mean(base1),
            ip_sd = sd(base1))

head(base3,4)

# regression lineaire de l'ecart-type sur la moyenne
m=lm(ip_sd~ip_mean, data=base3)
summary(m)
library(performance)
check_model(m)

# coefficient de la moyenne non significative
# ====> modele additif

#---- Description de serie----

ts_decompose(base,type='add')
d=decompose(base)
T=d$trend
S=d$seasonal
e=d$random

plot(T)
plot(S)

# Analyse de la saisonnalité

ts_lags(base) # par defaut les 12 premiers decalages

#En regardant les tracés de décalage de la série USgas, 
#vous pouvez voir que, du premier décalage au douxième 
#décalage, la relation entre la série et ses décalages 
#devient est linéaire avec une tendance à la hausse.

#Par exemple, nous pouvons tracer les décalages 
#saisonniers les plus récents (c’est-à-dire les 
#décalages 12, 24, 36 et 48) en définissant le 
#nombre de décalages avec l’argument décalages 
#sur les décalages correspondants :

ts_lags(base, lags = c(12, 24, 36, 48))

# Comparaison des deux tendances (add et mult)

dm=decompose(base,type='mult')
da=decompose(base,type='add')

Ta=da$trend
Tm=dm$trend
ea=da$random
em=dm$random

plot(Ta,col=2,lwd=2,ylab='Tendance',
     xlab='Annees',main='Comparaison de tendance')
lines(Tm,col=3,lty=5)
legend("bottomright",pch="sSvV", col = c(2,3),
       c('Tendance add','Tendance mult'))

# Comparaison des deux bruits (add ewt mult)

plot(ea,col=3,lwd=2,ylab='Bruit',
     xlab='Annees',main='Comparaison de bruit')
lines(em,col=4,lty=20)
legend("bottomright",lty=c(2,1),pch=c(3, 4),col = c(3,4),
       c('Bruit add','Bruit mult'))

#---- Décomposition saisonnière par moyennes mobiles----

k=12
mm12=stats::filter(base,rep(1/k,k))
mm12
length(na.omit(mm12))

plot(base,lwd=2, xlab='temps', 
     ylab='Consommation')
lines(mm12,col=2,lwd=4)
lines(Ta,col=3,lwd=4,lty=10)

plot(mm12)
lines(Ta,col=3,lwd=4,lty=10)

k=11
mm13=stats::filter(base,rep(1/k,k))
mm13
length(na.omit(mm13))

plot(base,lwd=2, xlab='temps', ylab='consommation')
lines(mm13,col=2,lwd=4)
lines(mm12,col=3,lwd=4)


par(mfrow=c(2,1))
plot(base,lwd=2, xlab='temps', 
     ylab='consommation', main='MM(12)')
lines(mm12,col=3,lwd=4)
plot(base,lwd=2, xlab='temps', 
     ylab='consommation', main='MM(13)')
lines(mm13,col=3,lwd=4)

x11()
par(mfrow=c(1,1))
plot(base,lwd=2, xlab='temps', 
     col=1, ylab='deces', main='MM')
lines(mm12,col=4,lwd=4)
lines(mm13,col=2,lwd=4)
legend("bottomright",legend=c("Brute","MM(12)","MM(13)"),col=c(1,4,2),lwd=c(2,2))

m12=na.omit(mm12)
hist(m12)
plot(density(m12))
shapiro.test(m12)
jarque.bera.test(m12)

m12bis=m12[m12>102]
plot(density(m12bis))
jarque.bera.test(m12bis)
m=mean(m12bis)
sig=var(m12bis)
z=rnorm(50,m,sig)
plot(density(z))
abline(v=m,lwd=2,col=5)
lines(density(m12bis),col=2)

write(z,file='normale.txt')

length(m12bis)

#---- Ajustement lineaire----

t=time(base)
t
y=as.vector(Ta)
y
ybis=as.vector(base)
x=as.vector(t)
x

m0=lm(y~x)
m0bis=lm(ybis~x)

AIC(m0)
AIC(m0bis)

BIC(m0)
BIC(m0bis)

summary(m0)
summary(m0bis)

x1=sin(x)
m1=lm(y~x+x1)
summary(m1)

nd=data.frame(x=c(2016.000,2016.083),
            x1=c(sin(2016.000),sin(2016.083)))
nd
prev=predict(m1,nd,interval='confidence',
             level = 0.90)
prev

# performance du modele
library(performance)
check_model(m1)
checkresiduals(m1)

m11=lm(Ta~poly(x,2))
summary(m11)

plot(base,lwd=2, xlab='temps', ylab='deces')
lines(predict(m1)~x, col='red',lwd=3)

m2=lm(y~poly(x,2)+cos(2*pi*x)+cos(4*pi*x)+sin(4*pi*x))
summary(m2)

m3=lm(y~poly(x,2)+cos(2*pi*x)+sin(4*pi*x))
summary(m3)

#---- Calculer des prévisions----

length(base)
# decomposer en apprentissage et test
base_bis = ts_split(base, sample.out = 20)
length(base_bis)
str(base_bis)

base_app = base_bis$train
base_app
length(base_app)
base_test = base_bis$test
base_test
length(base_test)

model = tslm(base_app ~ season + trend)
summary(model)

checkresiduals(model)

# predire les valeurs de l'ensemble test
prev = forecast(model, h = 20,level = 90) 
prev
accuracy(prev,base_test)
vp=prev$mean
vp

plot(base_test,lwd=2,ylim=c(100,110))
lines(vp,col=2)

i=sample(1:84,71,replace=F)
i
ba=base[i]
bt=base[-i]
bt
length(ba)
length(bt)

dbase = ts_split(ba, sample.out = NULL )

ma = tslm(ba ~ season + trend)
summary(model)



test_forecast(actual = base,
              forecast.obj = prev,
              test = base_test)

attributes(prev)
length(prev$mean)
prev20=prev$mean
length(prev20)
indice=1:20
plot(indice,base_test,type='l',col=1,lwd=3)
lines(indice,prev20,col=2,lty=10)

##----Approche de la moyenne----
#les prévisions de toutes les valeurs futures 
#sont égales à la moyenne des données passées
pmoy=meanf(base,15)
pmoy
meanf(base,5,level = 95)

##----Methode naive----
#les prévisions de toutes les valeurs futures 
#sont égales à la valeur de la dernière observation
pnaiv=naive(base,15)
naive(base,7,level = 95)

##----Methode naive saisonnière----
#chaque prévision est égale à la dernière 
#valeur observée de la même saison 
#(par exemple, le même mois de l’année 
#précédente)
psnaiv=snaive(base,15)
snaive(base,7,level = 95)

##----Methode naive avec dérive----
#variante de l’approche naïve qui permet aux 
#prévisions de varier (en croissant ou 
#décroissant) au cours du temps (derive ou drift)
pr=rwf(base,15, drift=TRUE)
pr
rwf(base,7, drift=TRUE, level=90)

#Visualisations des prévisions
x11()
plot(base,xlim=c(2009,2018))
lines(pmoy$mean,col=2)
lines(pnaiv$mean,col=3)
lines(psnaiv$mean,col=4)
lines(pr$mean,col=5)
legend("bottomright",c("Moy","Naiv","Snaiv","Drift"),
  pch = 2,text.col = 6,
       col=c(2,3,4,5),lty=c(2,2,2,2))

# Exercice
#1. Comparer graphiquemment les 4 methodes par 
# validation-apprentissage
#2. Calculer le MAE et le RMSE

b=ts_split(base,sample.out = 24)
a=b$train
t=b$test

psnaiv=snaive(a,24)
p1=psnaiv$mean
p1

p=rwf(a,24, drift=TRUE)
p2=p$mean
p2

pnaiv=naive(a,24)
p3=pnaiv$mean
p3

i=1:24
plot(i,t,lwd=2,type="l")
lines(i,p1,col="red",lwd=2)
lines(i,p2,col="blue",lwd=2)
lines(i,p3,col="green",lwd=2)

ap=base[1:60]
is.ts(ap)

app=ts(ap,start = c(2009,1),
       end=c(2013,12))
is.ts(app)

##----Lissage exponentiel----

train=window(base,start=2009,
             end=c(2014,12))
ts_info(train)
test=window(base,start=2015)
test
ts_info(test)

# Lissage exponentien simple
# Erreur, Tandance, Saisonnalite
#"N"=none, "A"=additive, 
#"M"=multiplicative, "Z"=automatically
les=ets(train,model="ANN")
summary(les)

preds=forecast(les,h=12)
preds
plot(preds)
points(test,type='l',col='darkgreen',lwd=2)
legend('bottomright',c("Valeurs observées","Prédictions"),
  col=c("darkgreen","blue"),lty=rep(1,2),
  lwd = rep(2,2))

# Lissage exponentiel double
led=ets(train,model="AAN")
summary(led)

predd=forecast(led,h=12)
plot(predd)
points(test,type='l',col='darkgreen',lwd=2)
legend('bottomright',c("Valeurs observées","Prédictions"),
       col=c("darkgreen","blue"),lty=rep(1,2),
       lwd = rep(2,2))

# Lissage exponentiel triple
let=ets(train,model="AAA")
summary(let)

predt=forecast(let,h=12)
predt
plot(predt)
points(test,type='l',col='darkgreen',lwd=2)
legend('bottomright',c("Valeurs observées","Prédictions"),
       col=c("darkgreen","blue"),lty=rep(1,2),
       lwd = rep(2,2))

# Selection automatique
lis=ets(train)
summary(lis)

predl=forecast(lis,h=12)
plot(predl)
points(test,type='l',col='darkgreen',lwd=2)
legend('bottomright',c("Valeurs observées","Prédictions"),
       col=c("darkgreen","blue"),lty=rep(1,2),
       lwd = rep(2,2))

# selection avec AIC
lis.aic=ets(train,ic="aic")
summary(lis.aic)

pred.aic=forecast(lis.aic,h=12)
plot(pred.aic)
points(test,type='l',col='darkgreen',lwd=2)
legend('bottomright',c("Valeurs observées","Prédictions"),
       col=c("darkgreen","blue"),lty=rep(1,2),
       lwd = rep(2,2))

# Comparaison des methodes

plot(test,col="darkgreen",lwd=2,ylab="IPC",xlab="Annees",
     main="Comparaison Methodes")
points(preds$mean,col="chocolate",lwd=2,type='l')
points(predd$mean,col="pink",lwd=2,type='l')
points(predt$mean,col="blue",lwd=2,type='l')
points(predl$mean,col="cadetblue",lwd=2,type='l')
points(pred.aic$mean,col="blueviolet",lwd=2,type='l')
legend("topleft",c("Vraies valeurs","LES","LED","LET","Mauto","Maic"),
       col=c("darkgreen","chocolate","pink","blue","cadetblue","blueviolet"),
       lty=rep(1,6),lwd=rep(2,6),cex=0.7)

# Exercice
# utiliser le meilleur modele pour calculer les
# vraies previsions de 2016 et 2017

####################################################################
# Exercice 1
library(USgas)
data(us_monthly)
str(us_monthly)
attach(us_monthly)
head(us_monthly,5) 
tail(us_monthly,3) 
plot.ts(y)
class(y)
is.ts(y)

# Exercice 2
data(AirPassengers)
x=AirPassengers
plot.ts(x)


