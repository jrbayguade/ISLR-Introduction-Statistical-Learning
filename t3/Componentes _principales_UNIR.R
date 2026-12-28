##Componentes principales

library(graphics)
data(USJudgeRatings)
base<-USJudgeRatings
base

#setwd("C:/trabajo 2023/UNIR/Tratamiento de datos")
#write.table(base, file = "USJudgeRatings_con_nombres.csv",row.names=TRUE, na="",col.names=TRUE, sep=",")

#Esta base contiene 43 observaciones sobre 12 variables num?ricas.
#Tiene el registro de las calificaciones que los abogados dieron a jueces estatales en el 
#Tribunal Superior de Estados Unidos.

names(base)
#CONT: N?mero de contactos de abogado con el juez.
#INTG: Integridad judicial.
#DMNR: Conducta.
#DILG: Diligencia
#CFMG: Gesti?n del flujo de casos.
#DECI: Decisiones r?pidas.
#PREP: Preparaci?n para el juicio.
#FAMI: La familiaridad con la ley.
#ORAL: Sonido resoluciones orales.
#WRIT: Sonido resoluciones escritas.
#PHYS: Capacidad f?sica.
#RTEN: Digno de rentenci?n.

names(base)<-c("Contactos","Integridad","Conducta","Diligencia","G.casos",
		   "R.Desiciones","Preparacion","Familiaridad","S.R.Oral","S.R.Escrita",
		   "Capacidad.F","Retencion")
attach(base)

##An?lisis univariado
##Un an?lisis multivariado se justifica porque las variables est?n muy correlacionadas entre s?

library(ellipse)
cor(base)
#Este tipo de gr?fica en esta librer?a indica que al parecer menos un c?rculo la correlaci?n
#es m?s grande
plotcorr(cor(base), type="lower", diag=FALSE, main="Bivariate correlations",col=rainbow(6))

####################################Funci?n####################################

#Servira para generar los histogramas de cada variable en la diagonal de una gr?fica de panel
panel.hist <- function(x, ...)
{
    usr <- par("usr"); on.exit(par(usr))
    par(usr = c(usr[1:2], 0, 1.5) )
    h <- hist(x, plot = FALSE)
    breaks <- h$breaks; nB <- length(breaks)
    y <- h$counts; y <- y/max(y)
    rect(breaks[-nB], 0, breaks[-1], y, col="magenta", ...)
}

#Proporciona las correlaciones como un texto que se pondr?n en la diagonal superior del panel
#el tama?o del texto depende de que tan grande en valor absoulto es la correlci?n
panel.cor <- function(x, y)
{
par(usr = c(0, 1, 0, 1))
txt <- as.character(format(cor(x, y), digits=2))
text(0.5, 0.5, txt, cex = 6* abs(cor(x, y)))
}
###############################################################################

#Nuevamente vemos que las correlaciones son muy grandes
pairs(base,lower.panel=panel.smooth, upper.panel=panel.cor,diag.panel=panel.hist)
#Gr?fica de estrellas para representar a cada individuo, el tama?o de la estrella
#y forma dependen de los valores de cada variable para cada individuo, el c?rculo de
#lado indica que variable se representa en cada direcci?n
stars(base,col.stars=rainbow(43),main="Gr?fica de estrellas",key.loc=c(22,15))
#Caras de Chernoff para representar valores de cada individuo en todas las variables
library(TeachingDemos)
faces2(base)

##--C.P a mano

#1.Matriz de correlaci?n
S<-cor(base)
S

#2.Valores y vectores propios
#Valores propio asociados  a cada componente
valp<-eigen(S)$values
valp
#Vectores propios asociados a cada componente, es una matriz, donde cada columna
#es la del vector propio asociado a cada componente. Si analizmos por ejemplo el primer vector
#tiene un n?mero similar negativo para todas las variables excepto la primera 
vectp<-eigen(S)$vectors
vectp

#3.Varianza explicada por cada componente (valor propio de cada individuo dividido entre la suma de los valores propios)
varexp<-valp/sum(valp)
varexp

#4.?Cu?ntas componentes considerar?
#vemos que entre los dos primeros componentes explican m?s del 90% de la varianza
cumsum(varexp)
#Gr?fica de codo, vemos que cuando ya no hay mucho cambio en la pendiente es a partir del
#segundo o tercer componente
plot(valp,type="b")
valp

#5. Construcci?n de los puntajes
#Producto entre los datos (como matriz) y los vectores propios
#Matem?ticamente, cada rengl?n en una matriz A est? formado por los valores del
#vector propio asociado y obtenemos el valor asociado a cada vector propio y (vector de dimensi?n p)
#como y=Ax, donde x son los valores de las variables (vector de dimensi?n p). Esto es en general, pero se puede repetir para cada individuo
#Aqu? el producto corresponde al producto de dos matrices, los datos por los vectores propios que est?n como
#columnas, por eso est?n al rev?s, los datos primero y la matriz de vectores propios despu?s
Z<-as.matrix(base)%*%vectp
#Valores de los componentes para cada individuo
Z

#Gr?fica de componentes
#Estandarizamos los datos
base_esc<-scale(base,center=T,scale=T)
#Por ejemplo, el individuo 2 tiene valores positivos, que indicar?a que est? desviaciones arriba de 
#la media (cero), mientras que el 3 tiene valores cercanos a cero, o sea est? cerca de la media
base_esc
#Los componentes en la base estandarizda usan los mismos vectores propios, solo cambian los datos
Z1<-as.matrix(base_esc)%*%vectp
#valores de las componentes sobre los datos estandarizados, como es de 
Z1

###Gr?fica de solo la primer componente, o sea de Z1[,1]
#1 dimensi?n (graficamos los valores individuales, 43, con un color distinto para cada individuo)
#Como vimos que el primer componente tiene valores similares negativos, tendr?amos que
#los individuos con valores negativos tienen valores muy grandes para todas las variables estandarizadas (arriba de la media)
#mientras que los que tienen valores positivos est?n en general por abajo de la media en todas las variables
#menos la primera
plot(Z1[,1],main="Gr?fica con una componente",col=rainbow(43),ylab="Componente1")
text(Z1[,1],labels=1:43,col=rainbow(43))
abline(h=0,v=0)

#2 dimensiones
plot(Z1[,1],Z1[,2],main="Cruce de componentes",col=rainbow(43),ylab="Componente2",xlab="Componente1")
text(Z1[,1],Z1[,2],labels=1:43,col=rainbow(43))
abline(h=0,v=0)


#3 dimensiones (gr?fica de las tres primeras componentes)
library(rgl)
library(scatterplot3d)
scatterplot3d(Z1[,1],Z1[,2],Z1[,3],xlab="Componente1",ylab="Componente2",zlab="Componente3",color=rainbow(43),type="h",pch=19)
#Una alternativa de gr?fica
plot3d(Z1[,1],Z1[,2],Z1[,3],xlab="Componente1",ylab="Componente2",zlab="Componente3",col=rainbow(43),size=1)
text3d(Z1[,1],Z1[,2],Z1[,3], text=1:43,font=2,col=rainbow(43))

#Covarianza entre los datos ya cada componente Cov(x,Yi)=Cov(x_ij,\alpha_i' x)=\alpha_i'V[x]=\alpha_i'\Sigma
#con \Sigma la matriz de varianzas y covarianzas de los datos originales, pero por las ecuaciones
#de verosimilitud en las que justo sal?an los valores y vectores propios \\alpha_i'\Sigma=\lambda_i \alpha_i', y
# de aqui? sale.

matCV<-matrix(rep(0,36),12,3)
rownames(matCV)<-colnames(base)
colnames(matCV)<-c("Comp.1","Comp.2","Comp.3")
matCV #inicializamos con valores cero para matCV

for (i in 1:3)
{
for (j in 1:12)
{
matCV[j,i]<-sqrt(valp[i])*vectp[j,i]
}
}

#Como dec?amos desde antes, la primer componente est? muy relacionada con todas las variables
#menos la primera y de una forma similar, mientras que la segunda se relaciona con la primer variable
matCV

##--Componentes principales con R--##
C.P<-princomp(base_esc,cor=TRUE) #se st? usando la matriz de correlaci?n y no la de covarianza en los c?lculos
C.P
#?C?mo recupero la informaci?n anterior?
names(C.P)

#OBS: C.P$sdev corresponde a las desviaciones est?ndar de las componentes principales.

#Varianza explicada 
summary(C.P)

#Vectores propios (pesos de los componentes)
vectp2<-C.P$loadings
vectp2 #mismos resultados de antes
vectp
#Puntajes 
Z2<-C.P$scores
Z2

#Gr?fica Biplot. las flechas son los vectores asociados a los
#valores de PC1 y PC2 en los pesos asociados a cada variable, y nos indica los puntajes
#de los jueces a que variables se cargan 
biplot(C.P,cex=0.5)


