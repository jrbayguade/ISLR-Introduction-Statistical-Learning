library(MASS)
library(tidyverse)
library(ggplot2)

data("birthwt")
birthwt


###Solo interesan dos variables Bwt (peso al nacer) y smoke (estado tabaquismo, fumar o no)

#Ordenar por las variables de interés, primero smoke y luego peso
data<-birthwt %>%
  arrange(smoke,bwt)
data

#Considerar solo las variables de interés
long_data<-data %>% dplyr::select(smoke,bwt)
long_data

#Gráficos de densidad por cada grupo

library(lattice)

###Uso de kernel Gaussiano

densityplot(~bwt,data=long_data,groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)

####Uso de otras opciones de kernel

densityplot(~bwt,data=long_data,kernel="rectangular",groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)
densityplot(~bwt,data=long_data,kernel="triangular",groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)
densityplot(~bwt,data=long_data,kernel="epanechnikov",groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)
densityplot(~bwt,data=long_data,kernel="biweight",groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)

###Cambio de la regla de selección del bandwidth a SJ, que es más recomendado que nrdo que es el default
###con kernel Gaussiano
densityplot(~bwt,data=long_data,bw="SJ",groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)

##También podemos dar un número

#Menos suave
densityplot(~bwt,data=long_data,bw=200,groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)
#Más suave
densityplot(~bwt,data=long_data,bw=1000,groups=smoke,plot.points=TRUE,col=c("blue","red"),pch=19)
