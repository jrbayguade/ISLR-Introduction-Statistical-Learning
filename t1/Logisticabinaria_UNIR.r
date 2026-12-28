#Establece el directorio trabajo

setwd("C:/trabajo 2022/Cursos ciencia de datos")

#Lee los archivos .csv y los almacena

cv<-read.table("muestra cv2 vivom reg logistica.csv",sep=",",header=TRUE)

#Cargar la librer?as

library(nortest) #Para la prueba de Lilliefors de normalidad
library(nnet) #Para poder hacer el ajuste de la regresi?n log?stica multinomial
library(ResourceSelection) #Para poder hacer la prueba de Hosmer-Lemeshow

#Nombres de las variables

names(cv)

#Transformar las variables explicativas como factores (aunque todas las variables son binarias, pero no est?n
#codificadas todas como 0 y 1 as? que por ello es necesario definirlas como factor, en caso contrario pudiera
#ussarse la variable como tal). La variable respuesta es CV2COD que en R debe de valer 0 y 1 pero aqu? vale 1 y 2.
#Hay dos posibilidades la retiquetamos para que el 1 sea 0 y el 2 sea 1 o generamos un factor asociado, en cuyo
#caso se crea una variable dummy que por default toma la categor?a 1 como la de referencia (vale 0) y la categor?a
#2 vale 1, que es lo que necesitamos

cv$CV2COD<-factor(cv$CV2COD)
cv$EDADCOD6<-factor(cv$EDADCOD6)
cv$CV1CODIF<-factor(cv$CV1CODIF)
cv$FNEU<-factor(cv$FNEU)
cv$FRES<-factor(cv$FRES)
cv$QXURGENT<-factor(cv$QXURGENT)

#Fijamos la base de datos

attach(cv)

#Ajustamos el modelo con todas las variables y sin considerar interacciones. La liga cambia a binomial y cambiamos la
#codificaci?n para que la ?ltima sea la categor?a de referencia como en SPSS (as? que el segundo valor m?s grande
#es el que se usa en relevel en todos los casos) en todas las variables explicativas.
#La variable respuesta es la variable CV2COD que escribimos como factor as? que vale 0 y 1

model1<-glm(CV2COD~relevel(EDADCOD6,2)+relevel(CV1CODIF,2)+relevel(FNEU,2)+relevel(FRES,2)+relevel(QXURGENT,2),binomial)
summary(model1)

#Los par?metros estimados coinciden con los de SPSS. Aqu? no hay una prueba tipo Omnibus como en SPSS para probar la hip?tesis
#nula de que conjuntamente todos los coeficientes de las variables son cero. Sin embargo, aqu? se puede usar la devianza
#residual y vemos que es 275.82 con 241 grados de libertad as? que como est?n cerca no rechazao la hip?tesis nula
#de que la explicaci?n de este modelo y el saturado es similar (o alternativamente no rechazo que los par?metros fuera
#de este modelo contenidos en el modelo saturado son cero). El p valor correspondiente es

1-pchisq(275.82,241)

#as? que el p valor es 0.06>0.05 as? que no rechazo la hip?tesis nula. Adem?s la ventaja de obtener la devianza residual
#es que podemos ver si hay sobredispersi?n. En este caso el coeficiente de dispersi?n asociado es 275.82/241= 1.14,
#casi uno, as? que no hay sobredispersi?n.

275.82/241

#Alternativamente la devianza nula tiene como hip?tesis nula asociada que el modelo con solo t?rmino constante y el modelo
#saturado son similares, as? que queremos rechazarla y esto indicar?a que hay que incluir variables para
#explicar a la respuesta. En este caso la devianza nula es 342.38 con 246 gl as? que

1-pchisq(342.38,246)

#as? que el p valor de esta prueba es <0.05 y entonces rechazo la hip?tesis nula.

#Otra prueba de bondad de ajuste es la de Hosmer-Lemeshow, cuya hip?tesis nula es que el modelo ajusta bien a los datos.
#Esta es una versi?n mejorada de una prueba ji cuadrado. Se tiene que establecer un n?mero de grupos g artificiales. Lo correcto
#es usar g>=p+1 donde p es el n?mero de variables explicativas, en este caso p=5, as? que g=6. El estad?stico se compara con un cuantil
#de una distribuci?n Ji cuadrado con g-2 grados de libertad (4 en este caso) 

hoslem.test(model1$y,fitted(model1),6)

#El p valor asociado es 0.7803>0.05 as? que no rechazo la hip?tesis nula y se comprueba que el modelo ajusta a los datos. 
            
#La pseudo R^2 vista en clase (McFadden) puede calcularse como

pseudoR<-(model1$null.deviance-deviance(model1))/model1$null.deviance
pseudoR

#Vale 0.1943

#As? mismo podemos calcular la exponencial de los coeficientes, que es lo que se interpreta

exp(coefficients(model1))

#O bien los l?mites inferiores y superiores de un intervalo de confianza al 95% (as? que el cuantil asociado es 1.96)
#de esos valores exponenciados (summary(model1)$coefficients[,2] corresponde al error est?ndar asociado a los par?metros
#estimados, para obtener los intervalos de confianza hay que aplicar la exponencial a los l?mites inferior y superior
#del intervalo de confianza al 95% para los par?metros estimados). El intervalo para el t?rmino cte no se considera.

limiteinf<-exp(coefficients(model1)-1.96*summary(model1)$coefficients[,2])
limitesup<-exp(coefficients(model1)+1.96*summary(model1)$coefficients[,2])
limiteinf
limitesup

#Los intervalos de confianza de los par?metros (y su exponencial) tambi?n pueden obtenerse (por default al 95% de confianza)
#como

confint(model1)
exp(confint(model1))

#No coinciden exactamente con los de arriba porque la metodolog?a usada es distinta.

#El otro aspecto que hac?a SPSS era una tabla de clasificaci?n de las observaciones. Para ello necesitamos los valores
#estimados bajo el modelo, los cuales corresponden a la probabilidad de ?xito (cuando CVCOD vale 1 que es calidad de vida
#posterior mala)

vajustados<-fitted(model1)
vajustados

#Sin embargo, el tama?o de este vector es inferior al de la base original porque en la base original los individuos
#que no sobrevivieron tienen valor perdido para la variable CV2COD. As? que vamos a repetir el an?lisis quitando los
#casos con valor p?rdido (NA) en la variable CV2COD (usamos cv[!is.na(cv$CV2COD),] que lo que indica es que si no es un valor
#dato perdido, por eso se usa la negaci?n !, entonces se tome ese rengl?n y en caso contrario que no se tome)

detach(cv)

cvbis<- cv[!is.na(cv$CV2COD),]
cvbis

#Se hace lo mismo de antes con esta base (de hecho desde el principio pod?a usarse esta)

cvbis$CV2COD<-factor(cvbis$CV2COD)
cvbis$EDADCOD6<-factor(cvbis$EDADCOD6)
cvbis$CV1CODIF<-factor(cvbis$CV1CODIF)
cvbis$FNEU<-factor(cvbis$FNEU)
cvbis$FRES<-factor(cvbis$FRES)
cvbis$QXURGENT<-factor(cvbis$QXURGENT)

#Fijamos la base de datos

attach(cvbis)
model1<-glm(CV2COD~relevel(EDADCOD6,2)+relevel(CV1CODIF,2)+relevel(FNEU,2)+relevel(FRES,2)+relevel(QXURGENT,2),binomial)
summary(model1)

#Ahora si podemos agregar los valores ajustados a la base

cvbis$vajustados<-fitted(model1)
cvbis

#Establecemos el punto de corte en p gorro 0.5 y entonces le asignamos el grupo 1 (calidad de vida buena) si p gorro<0.5 (donde
#p es la probabilidad de ?xito (en este caso por la manera en que se defini? el modelo el ?xito es que la calidad de vida sea mala)
#y en caso contrario el valor 2 (usamos 1 y 2 para que coincida con la codificaci?n que est? en la variable CV2COD)

cvbis$grupopred[cvbis$vajustados < 0.5] <- 1
cvbis$grupopred[cvbis$vajustados >= 0.5] <- 2

#Ahora falta la tabla de clasificaci?n que es la tabla de contingencia entre los valores observados reales y los valores
#predichos, cvbis$CV2COD  y cvbis$grupopred, respectivamente

tablaclasif<-table(cvbis$CV2COD,cvbis$grupopred)
tablaclasif

#O en procentajes por renglones tenemos

prop.table(tablaclasif,1)

#As? que como en  SPSS el 79.2% de los individuos con buena calidad de vida (CV2COD=1) se asignan a buena calidad de vida
#(grupopred=1) de forma correcta y el 66.39 de los individuos con mala calidad de vida se asignan correctamente

#Repetimos lo  mismo pero eliminando a FNEU que no fue significativa

model2<-glm(CV2COD~relevel(EDADCOD6,2)+relevel(CV1CODIF,2)+relevel(FRES,2)+relevel(QXURGENT,2),binomial)
summary(model2)

#Modelo ajusta bien a los datos de acuerdo a la devianza residual y a prueba de Hoslem-Lemshow
1-pchisq(277.75,242)

hoslem.test(model2$y,fitted(model2),5) #como hay 4 variables explicativas se usan 5 grupos
#18.87% variabilidad explicada
pseudoR<-(model2$null.deviance-deviance(model2))/model2$null.deviance
pseudoR

exp(coefficients(model2))


limiteinf<-exp(coefficients(model2)-1.96*summary(model2)$coefficients[,2])
limitesup<-exp(coefficients(model2)+1.96*summary(model2)$coefficients[,2])
limiteinf
limitesup

#El p valor de la dev residual sigue siendo superior a 0.05 as? que no rechazo que el modelo ajusta a los datos.
#La pruebas de Hosmer-Lemeshow tiene un valor superior a 0.05 (0.6649) as? que tambi?n indica no rechazar el modelo.
#Adem?s el hecho de que la dev residual y sus gl sean similares otra vez indica que no hay sobredispersi?n.
#La pseudo R^2 bajo ligeramente a 0.188. La exponencial de los par?metros es siimilar para cada par?metro estimado
#a los del otro modelo y lo mismo los intervalos de confinza correspondientes, as? que las interpretaciones son similares.

#Calculamos los valores ajustados para la tabla de clasificaci?n como antes generando una nueva columna ajustadosm2

cvbis$vajustadosm2<-fitted(model2)
cvbis

#Establecemos el punto de corte en p gorro 0.5 y obtenemos el valor predecido bajo el modelo (variable grupopredm2)

cvbis$grupopredm2[cvbis$vajustadosm2 < 0.5] <- 1
cvbis$grupopredm2[cvbis$vajustadosm2 >= 0.5] <- 2

#Ahora falta la tabla de clasificaci?n que es la tabla de contingencia entre los valores observados reales y los valores
#predichos, cvbis$CV2COD  y cvbis$grupopredm2, respectivamente

tablaclasifm2<-table(cvbis$CV2COD,cvbis$grupopredm2)
tablaclasifm2

#O en procentajes por renglones tenemos

prop.table(tablaclasifm2,1)

#As? que como en  SPSS el 81.6% de los individuos con buena calidad de vida (CV"COD=1) se asignan a buena calidad de vida
#(grupopredm2=1) de forma correcta y el 63.11% de los individuos on mala calidad de vida se asignan correctamente

#Concluimos obteniendo una gr?fica de los residuales para ver el ajuste del modelo. Para ver normalidad podr?an usarse
#tambi?n pruebas formales.

par(mfrow=c(2,2))
plot(model2)
par(mfrow=c(1,1))

#Los residuos no son completamente normales y en los valores estimados contra residuales lo que hay que ver es que la
#l?nea roja coincida con la punteada si es que el modelo es el correcto.
#As? que podr?amos cambiar la funci?n liga. Por ejemplo la liga de log-log complementario

model3<-glm(CV2COD~relevel(EDADCOD6,2)+relevel(CV1CODIF,2)+relevel(FRES,2)+relevel(QXURGENT,2),binomial(link=cloglog))
summary(model3)

par(mfrow=c(2,2))
plot(model3)
par(mfrow=c(1,1))

#o la liga  probit

model4<-glm(CV2COD~relevel(EDADCOD6,2)+relevel(CV1CODIF,2)+relevel(FRES,2)+relevel(QXURGENT,2),binomial(link=probit))
summary(model4)

par(mfrow=c(2,2))
plot(model4)
par(mfrow=c(1,1))

#Queda casi igual

