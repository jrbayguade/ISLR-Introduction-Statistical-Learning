#Establece el directorio trabajo

setwd("C:/Users/jbosc/Dropbox/JesusPersonal/Estudis/Grado en Ciencia de Datos/Aprendizaje Estadístico/Documentacion-presentaciones-temas/Tema 1-20261018")

#Lee los archivos .csv y los almacena

atraccion<-read.table("base_curso_nourbanosmas15_con_atraccion.csv",sep=",",header=TRUE)
 
#Seleccionar solo los elementos con atracci?n inferior a 50,000

atraccion_inf50k <- atraccion[which(atraccion$T_I<50000), ] 
atraccion_inf50k

# Muestra filas / columnas
dim(atraccion_inf50k)

# Mostrar la cabecera del dataframe
head(atraccion_inf50k)

# Estadística descriptiva de las distintas columnas
summary(atraccion_inf50k)
 
#Cargar la librer?as

library(lmtest) #para la prueba Durbin Watson
library(nortest) #Para la prueba de Lilliefors de normalidad 
library(MASS) #Si se quisiera usar la transformada de Box Cox

#Se usa attach para no usar el nombre de la base al llamar a las variables
attach(atraccion_inf50k)

# Ahora podemos operar con las columnas directametne
mean(POBTOT)

#Diagrama de dispersión
plot(T_I,ENT_SH_E,pch=20)

# Correlación Pearson
cor(T_I,ENT_SH_E)

#Regresi?n lineal simple, summary proporciona pruebas t y anova la prueba F  
modelo1=lm(ENT_SH_E~T_I, data=atraccion_inf50k) ##lm(y~x)
summary(modelo1)
anova(modelo1)

# Añadimos línea de regresión. en este caso el modelo solo explica el 7.5% de la variabilidad (valor R^2)
abline(modelo1, col = "red")

#Aplicar transformaciones, se prefiere la transformaci?n logar?tmica, ya est? en la variable LNTI, pero se puede aplicar
#la funci?n directamente:
atraccion_inf50k$LOGTI<- log(atraccion_inf50k$T_I)

#Nuevo modelo con esa transformaci?n
modelo2=lm(ENT_SH_E~LOGTI, data=atraccion_inf50k)
summary(modelo2)
anova(modelo2)

#Gr?fica de la recta ajustada sobre los puntos en un diagrama de dispersi?n
plot(atraccion_inf50k$LOGTI,atraccion_inf50k$ENT_SH_E, main="Recta ajustada", pch=19)
abline(modelo2)

#Intervalos de confianza parámetros  al 95% de confianza
confint(modelo2, level=0.95)

#Valores ajustados
atraccion_inf50k$vajustados<-fitted(modelo2)

#Por ejemplo para la primer observaci?n (que tiene LOGTI=6.9364)
atraccion_inf50k$vajustados[1]

#Comprobaci?n a partir de los par?metros
x0=atraccion_inf50k$LOGTI[1]
beta0=modelo2$coefficient[1]
beta1=modelo2$coefficient[2]
y0_fit=beta0+beta1*x0
y0_fit

#An?lisis de supuestos estad?sticos., se pueden dar los residuales brutos, estandarizados o estudentizados usando
#resid(modelo2), rstandar(modelo2), o rstudent(modelo2), respectivamente. As? que para agregarlos a la base
atraccion_inf50k$resm2<-resid(modelo2)
atraccion_inf50k$resestandarm2<-rstandard(modelo2)
atraccion_inf50k$resstudentm2<-rstudent(modelo2)

#Por ejemplo la columna de residuales estandarizados es

atraccion_inf50k$resestandarm2

#Observar que num?ricamente los residuales estandarizados calculados en R no coinciden con los residuales calculados
#en SPSS (Z scores). En SPSS se obtienen como resid(modelo2)/sd(modelo2), o sea a los residuales (que por la teor?a
#ya sabemos suman cero \Sum\hat{u_i}=0, as? que el promedio es cero) se les resta la media que es cero y se dividen 
#entre la desviaci?n est?ndar (o sea son como los vistos en clase). R hace c?lculos un tanto distintos considerando una correcci?n basada en la diagonal de 
#la llamada matriz sombrero. En Otras palabras, rstandard produce los residuos estudentizados (internos),
#mientras que rstudent los estudentizados externos, sacando la observaci?n i-?sima para cada individuo

#Gr?fica para ver si la varianza es constante entre los residuales estandarizados y la variable dependiente

plot(ENT_SH_E,atraccion_inf50k$resestandarm2, pch=20, main="Grafica para comprobar homoscedasticidad")
abline(h=0, col = "red")

#Gr?fica para ver si la varianza es constante entre los residuales estandarizados y los valores predichos

plot(atraccion_inf50k$vajustados,atraccion_inf50k$resestandarm2, pch=20, main="Grafica para comprobar homoscedasticidad")

#Histograma para comprobar el supuesto de normalidad junto con la curva normal  asociada

hist(atraccion_inf50k$resestandarm2, prob=TRUE, breaks=10, col="blue", main="Histograma de residuos", ylab="Densidad")
# Curva normal
curve(dnorm(x,mean(atraccion_inf50k$resestandarm2),sd(atraccion_inf50k$resestandarm2)),add=TRUE, col="red")

##Gr?fica probabilidad normal (QQ plot)

qqnorm(atraccion_inf50k$resestandarm2,main="QQ-Plot de Residuos", pch=19,xlab="Cuantiles Teoricos", ylab="Cuantiles Muestrales")
# Recta de cuantiles
qqline(atraccion_inf50k$resestandarm2)


#Otra forma de obtener las gr?ficas QQ plot y una gr?fica para probar varianza constante

par(mfrow=c(2,2))
plot(modelo2)

#prueba Lilliefors, la cual indica rechazar normalidad 

lillie.test(atraccion_inf50k$resestandarm2)

##Una prueba formal de homoscedasticidad
##Breusch-Pagan Test   (cuya hip?tesis nula es que la varianza es constante)
##Rechazamos homoscedasticidad si p-value<0.05

##Funciona a trav?s de ajustar una regresi?n y obtener los residuos \hat{u}_i.
##Como su esperanza es cero, la varianza es E[\hat{u}^2_i], la cual se supone
##debe ser constante. Remplazando los valores esperados por los observados
##se ajusta una regresi?n entre \hat{u}^2_i y los regresores, si hubiera homoscedasti
##cidad esta regresi?n no debiera ser significativa, lo cual puede hacerse con una prueba F
##de tal manera que al no rechazar H_0 hay homoscedasticidad. En otros casos, como R, se usa 
##una prueba tipo multiplicador de lagrange (LM) que tiene asint?ticamente una distribuci?n
##ji cuadrado con k-1 gl

bptest(modelo2)

#Prueba Durbin Watson de Autocorrelaci?n
## si el estad?stico d~4 -----> Se considera que existe autocorrelaci?n negativa
## si d~2 -----> Indica ausencia de autocorrelaci?n
## si d~0 -----> Se puede admitir que existe autocorrelaci?n positiva

dwtest(modelo2)  

#En este caso se rechaza la hip?tesis nula, la autocorrelaci?n es cero, por ejemplo a un nivel de confianza 0.05.

#Intervalo de confianza para valores individuales (o sea para E[yi*] o respuesta media)
#Se genera una matriz con tres columnas: la primera es la prediccion, las otras dos son los extremos
# del intervalo

ic_rm <- predict(modelo2, interval = "confidence")
attributes(ic_rm)
ic_rm

#As? que las columnas dos y tres en ic_rm son los l?mites inferior y superior del intervalo para la respuesta media
#Estos pueden graficarse de la siguiente forma

par(mfrow=c(1,1)) #Para que solo abarque una gr?fica
plot(atraccion_inf50k$LOGTI,atraccion_inf50k$ENT_SH_E, main="Recta ajustada", pch=19)
abline(modelo2)
lines(atraccion_inf50k$LOGTI, ic_rm[, 2])
lines(atraccion_inf50k$LOGTI, ic_rm[, 3])

#Si se quiere un intervalo de predicci?n, o sea para un valor futuro hay que dar el valor futuro o valores futuros
#que se quieren predecir o sea los valores de LOGTI que se quieren por ejemplo si se quieren los valores
# 10.8, 10.9 y 11.0  tenemos

nuevas.LOGTI <- data.frame(LOGTI = c(10.8,10.9,11))
nuevas.LOGTI

ic_pred <- predict(modelo2, nuevas.LOGTI, interval = "prediction")
ic_pred

#Si se quieren representar en la gr?fica usar lo siguiente (aunque aqu? se salen de la gr?fica, habr?a que reajustarla)

lines(nuevas.LOGTI$LOGTI, ic_pred[, 2], lty = 2, col = "red")
lines(nuevas.LOGTI$LOGTI, ic_pred[, 3], lty = 2, col = "red")

##Si se quisiera usar la transformaci?n Box-Cox  (solo se vale para variables dependientes positivas)

detach(atraccion_inf50k) 
atraccion_inf50kyEntpos <- atraccion_inf50k[which(atraccion_inf50k$ENT_SH_E>0), ] 

#Elegir la lambda que maximice la funci?n

transfboxcox<-boxcox(atraccion_inf50kyEntpos$ENT_SH_E~atraccion_inf50kyEntpos$LOGTI) # basic box-cox plot
transfboxcox
boxcox(atraccion_inf50kyEntpos$ENT_SH_E~atraccion_inf50kyEntpos$LOGTI, lambda=seq(-.2,.5,.01))    # finer resolution on lambda

#para obteer el valor de lambda que maximiza la transformaci?n:

max(boxcox(atraccion_inf50kyEntpos$ENT_SH_E~atraccion_inf50kyEntpos$LOGTI,plotit=F,interp = T)$x)

##se sugerir?a una lambda=2

#Supongamos que la idea no es explicar sino predecir, podemos evaluar el predictor de acuerdo
#al ECM y m?todos adecuados (m?todo a trav?s de un conjunto de validaci?n, validaci?n cruzada, validaci?n
#cruzada dejando uno fuera, etc.)

#Hay 1353 observaciones tomamos la muestra de entrenamiento de 677 observaciones y el resto
#en la de prueba (aproximadamente mitad y mitad)

train = sample (1353 ,677)

#Usamos la opci?n subset en lm() para ajustar el modelo solo en
#los elementos del conjunto de entrenamiento.

lm.fit=lm(ENT_SH_E~LOGTI, data=atraccion_inf50k,subset=train)
summary(lm.fit)

#predict() usado sobre los elementos en -train, -train es un ?ndice que selecciona solo observaciones
#que no est?n en el conjunto de entrenamiento, o sea est?n en el de prueba. Lo mismo para el valor de
#la respuesta
#Se calcula el ECM (MSE en ingl?s) como la media de la diferencia al cuadrado entre el valor real y el predicho 

#ECM para el conjunto de prueba es de 0.027
mean((atraccion_inf50k$ENT_SH_E- predict (lm.fit,atraccion_inf50k))[- train ]^2)

#Este ECM se podr?a evaluar contra otros modelos (e.g. ?rboles de regresi?n) o con modelos
#similares pero usando otras variables

#Validaci?n cruzada dejando uno afuera (LOOCV, leave-one-out cross validation)

###Aqu? lo que se hace es ajustar modelo sin una observaci?n (conjunto de entrenamiento) y predecir sobre esta
# (conjunto de prueba) y repetir
###sobre todas las observaciones. De esta forma se obtiene el ECM asociado a todas las predicciones.

#Una forma es usar el paquete boot

library(boot)

#Ajuste del MLG con distribuci?n normal, o sea de la regresi?n lineal, usando la funci?n glm,
#en lugar de lm
glm.fit =glm (ENT_SH_E~LOGTI,data=atraccion_inf50k)
summary(glm.fit)
#Ajustes similares a los obtenidos con lm
summary(modelo2)
#ECM 
cv.err =cv.glm (atraccion_inf50k,glm.fit)
#Los dos n?meros (aprox. 0.027) corresponden al ECM (uno es una versi?n insesgada), bajo LOOCV ambos coinciden
#(ECM, es la suma de la diferencia al cuadrado entre el valor real y el predicho
#para una observaci?n en el proceso de estimaci?n eliminando la observaci?n)
cv.err$delta

#Usando Validaci?n cruzada con k grupos (k-fold cross validation)

#Se ajusta el modelo en k-1 grupos y se evalua en el restante y esto se repite en 
#cada uno de los grupos
#Lo recmendable es usar una k de 5 o de 10, vamos a usar 10

glm.fit =glm (ENT_SH_E~LOGTI,data=atraccion_inf50k)
#ECM asociado al 1/10 de la muestra que es
#usado de prueba usando 9/10 como entrenamiento
cv.error=cv.glm (atraccion_inf50k,glm.fit ,K=10)$delta [1]
cv.error

#Se puede usar tambi?n la librer?a caret en todos los casos, por ejemplo bajo
#k-fold cross validation

library(caret)

#Semilla usada
set.seed(123) 
train.control <- trainControl(method = "cv", number = 10)
#Ejemplo de ajuste, usamos metod lm para indicar que es una regresi?
# Entrenar el modelo
model <- train(ENT_SH_E~LOGTI,data=atraccion_inf50k, method = "lm",
               trControl = train.control)
# Resultados
print(model)
#Los estad?sticos que proporciona son la raiz de ECM (RMSE), R cuadrada, y
#Mean Absolute Error (MAE), an alternative to the RMSE that is less sensitive to outliers. 
#It corresponds to the average absolute difference between observed and predicted outcomes.
#The lower the MAE, the better the model

#RMSE al cuadrado debe ser similar al valor obtenido arriba de 0.027

0.1656958^2# aprox. 0.0274

