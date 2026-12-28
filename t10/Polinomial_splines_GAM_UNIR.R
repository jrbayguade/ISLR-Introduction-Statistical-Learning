#the ISLR library contains the data

library(ISLR)
#Datos incuyen ingresos de acuerdo a otras variables
data("Wage")
Wage
attach(Wage)

######Splines

#We use the splines library

library(splines)

#Regression splines can be fit by constructing an appropriate
#matrix of basis functions

#The bs() function generates the entire bs()
#matrix of basis functions for splines with the specified set of knots. By
#default, cubic splines are produced.

#Tenemos tres nudos en las edades 25, 40 y 60
#This produces a spline with six basis functions. (Recall that a cubic spline with three knots
#has seven degrees of freedom (4 m?s el n?mero de nudos); these degrees of freedom are used up by an
#intercept, plus six basis functions (x, x^2, x^3 y versiones del tipo (x-s)^3, para x>s y 0 o.c. para
#los nudos.)

#Ajuste
fit =lm(wage~bs(age, knots =c(25,40,60)),data= Wage)

#We now create a grid of values for age at which we want predictions, and
#then call the generic predict() function

agelims = range (age)
agelims
#Secuencia de uno en uno del m?nimo al m?ximo de edad
age.grid =seq(from= agelims [1], to= agelims [2])
age.grid

#Predicciones bajo el modelo sobre toda la malla de edades 
pred= predict (fit, newdata = list(age =age.grid),se=T)
pred
#Gr?fica de dispersi?n entre age y wage
plot(age,wage , col ="gray")
#Gr?fica de los valores predichos
lines(age.grid,pred$fit ,lwd =2)
#Intervalos a aproximadamente el 95% de confianza (se us? 2 en lugar de 1.96)
lines (age.grid , pred$fit +2* pred$se ,lty ="dashed")
lines (age.grid ,pred$fit -2* pred$se ,lty ="dashed")

#Checamos la dimensi?n de la base, que es 6 (y 3000 observaciones)
dim(bs(age, knots =c(25 ,40 ,60)))
#We could also use the df option to
#produce a spline with knots at uniform quantiles of the data.
#Elegimos los mismos 6 grados de libertad de antes para que sean tres nudos
dim(bs(age,df =6) )
#Vemos que los nudos son tres y son los cuartiles de la edad
attr(bs(age,df =6),"knots")

#The function bs() also has
#a degree argument, so we can fit splines of any degree, rather than the
#default degree of 3 (which yields a cubic spline).

#####Natural spline

###Es como un spline, pero con restricciones de suavidad en los extremos
#In order to instead fit a natural spline, we use the ns() function
#Here we fit a natural spline with four degrees of freedom. (sigue siendo
#un cubic spline, pero es ahora un natural cubic spline, los grados de 
#libertad son 4 porque tiene restricciones de suavidad en los dos extremos, as? que
#se quitan dos grados de libertad)

#As with the bs() function, we could instead specify the knots directly using
#the knots option.
fit2=lm(wage~ns(age,df =4),data= Wage)
fit2
#Predicciones bajo el natural spline
pred2 = predict (fit2, newdata =list (age =age.grid),se=T)
#agregamos a la gr?fica de antes el natural cubic spline
lines (age.grid , pred2$fit ,col =" red ",lwd =2)

######Smoothing spline

# En realidad es mimizar por MCO con una
#penalizaci?n que tiene que ver con la rugosidad de la funci?n
##Se discute que corresponde a un natural cubic spline
#con nudos en cada una de las observaciones.

#In order to fit a smoothing spline, we use the smooth.spline() function.

#Aunque hay 3000 observaciones
nrow(Wage)
#Los grados de libertad no son 3000, porque est? la restricci?n de penalizaci?n
#asociada a lambda (par?metro de penalizaci?n), as? que se usan grados de libertad efectivos

#Ajuste con 16 g.l. efectivos
fit = smooth.spline (age ,wage ,df =16)
fit

#En realidad lo importante es obtener un valor de lambda adecuado el cual se elige por validaci?n
#cruzada, en particular por LOOCV (leave-one-out cross validation), o sea se va quitando un elemnto
#cada vez se ajusta el modelo  y se prueba en ese elemento.

#Ajuste por LOOCV

fit2= smooth.spline(age,wage,cv= TRUE)
fit2

#grados de libertad efectivos asociados

fit2$df

#Gr?fica integrando los an?lisis

#gr?fica de dispersi?n
plot(age ,wage , xlim=agelims ,cex =.5, col =" darkgrey ")
title ("Smoothing Spline")
#Ajuste con 16 g.l.
lines (fit ,col =" red ", lwd =2)
#Ajuste por LOOCV
lines(fit2 ,col =" blue",lwd =2)
legend("topright", legend =c("16 DF " ,"6.8 DF"),col =c("red","blue"),lty =1, lwd =2, cex =.8)


#####Local regression

#Para regresi?n local (que ya he utilizado) se usa la funci?n loess
#En palabras, esta es una regresi?n por m?nimos cuadrados ponerados MCP (least weighted squares), donde los
#pesos tiene que ver con que a las k observaciones m?s cercanas a un punto x_0
#se les asigna un peso distinto que cero de acuerdo a una funci?n K, mientras que al resto de
#las observaciones se les da un peso de cero. Se ajusta entonces por MCP para obtener
#los par?metros asociados a ese punto x_0, esto se repite en los de m?s puntos
#Hay que elegir la funci?n de pesos K, tambi?n se pueden elegir regresiones lineales, cuadr?ticas
#o c?bicas a la hora de usar MCP y lo m?s importante, el span s=k/n, donde n es el tama?o de la muestra, es la proporci?n
#de puntos cercanas a x_0 que se van a considerar. Entre mas peque?o, m?s flexible (puede sobreajustar) y menos
#rugosa la funci?n. El valor s se puede escoger por cross-validation.

#Regresi?n local lineal con span de 0.2

fit = loess (wage~age , span =.2, data =Wage)
fit
#Regresi?n local lineal con span de 0.5
fit2= loess (wage~age , span =.5, data=Wage )
fit2
#Gr?fica integrando todo

plot(age,wage, xlim=agelims,cex =.5, col =" darkgrey ")
title("Local Regression")
#L?neas con span de 0.2 (las predicciones se hacen dentro de la misma instrucci?n)
lines(age.grid, predict(fit,data.frame (age =age.grid)), col ="red",lwd =2)
#L?neas con span de 0.5 (las predicciones se hacen dentro de la misma instrucci?n)
lines(age.grid, predict(fit2,data.frame (age =age.grid)), col ="blue",lwd =2)
legend ("topright", legend =c("Span =0.2" ,"Span =0.5"), col =c("red","blue") ,lty =1, lwd =2, cex =.8)

#Here we have performed local linear regression using spans of 0.2 and 0.5:
#  that is, each neighborhood consists of 20% or 50% of the observations. The
#larger the span, the smoother the fit. The locfit library can also be used
#for fitting local regression models in R.

####Generalized Additive Models (GAM)

#We now fit a GAM to predict wage using natural spline functions of year
#and age, treating education as a qualitative predictor
#el de edad es c?bico como arriba y el otro debe ser de cuarta potencia


class(education)

gam1=lm(wage~ns(year,4)+ns(age,5)+education,data= Wage)
summary(gam1)

#We now fit the model using smoothing splines rather than natural
#splines. In order to fit more general sorts of GAMs, using smoothing splines
#or other components that cannot be expressed in terms of basis functions
#and then fit using least squares regression, we will need to use the gam
#library in R.

#The s() function, which is part of the gam library, is used to indicate that
#s() we would like to use a smoothing spline. We specify that the function of
#year should have 4 degrees of freedom, and that that the function of age
#will have 5 degrees of freedom.

library (gam)
#LA ANOVA es para cada suavizamiento y para la variable educaci?n que tiene
#5 catgeor?as, son 4 g.l.
gam.m3=gam(wage~s(year,4)+s(age,5)+education,data =Wage)

#La primer parte es una ANOVA de efectos param?tricos, debe ser el efecto de la constante
#en cada spline y el efecto de la variable categ?rica. El segundo es el efecto de 
#las tendencias asociados a los spline, por ejemplo para year no es significativo, mientras 
#que para edad s?
summary(gam.m3)

#The p-values for year and age correspond to a null hypothesis of a linear
#relationship versus the alternative of a non-linear relationship. The large pvalue
#for year reinforces our conclusion from the ANOVA test (abajo) that a linear
#function is adequate for this term. However, there is very clear evidence
#that a non-linear term is required for age.

#Graficamos las predicciones e intervalos, la salida proporciona 
#el suavizamiento de las dos variables cuantitativas y 
#las medias bajo el modelo para cada una de las 5 categor?as de educaci?n

#The left-hand panel indicates that
#holding age and education fixed, wage tends to increase slightly with year;
#this may be due to inflation. The center panel indicates that holding education
#and year fixed, wage tends to be highest for intermediate values of age, and
#lowest for the very young and very old. The right-hand panel indicates
#that holding year and age fixed, wage tends to increase with education: the
#more educated a person is, the higher their salary, on average

par(mfrow =c(1,3))
plot(gam.m3, se=TRUE ,col =" blue ")

#Conveniently, even though
#plot.Gam()
#gam1 is not of class gam but rather of class lm, we can still use plot.gam()
#on it (o sea es el ajuste con natural en lugar de smoothing splines)

plot.Gam(gam1, se=TRUE , col ="red")
par(mfrow =c(1,1))
#In these plots, the function of year looks rather linear. We can perform a
#series of ANOVA tests in order to determine which of these three models is
#best: a GAM that excludes year (M1), a GAM that uses a linear function
#of year (M2), or a GAM that uses a spline function of year (M3) (objeto gam.m3).

#Sin year
gam.m1=gam(wage~s(age ,5)+education,data= Wage)
#Con year lineal
gam.m2=gam(wage~year+s(age ,5)+education, data=Wage)
#Se rechaza que la tendencia lineal no existe (par?metro asociado es cero)
#No se rechaza que el smoothing spline con 5 g.l no es necesario (par?metros asociados
#a este son cero) 
anova(gam.m1 ,gam.m2, gam.m3, test ="F") 

#We find that there is compelling evidence that a GAM with a linear function
#of year is better than a GAM that does not include year at all (pvalue=0.00014).
#However, there is no evidence that a non-linear function
#of year is needed (p-value=0.349). In other words, based on the results of
#this ANOVA, M2 is preferred.

#Here we make predictions (sobre el modelo que ajust? bien)
preds = predict (gam.m2 , newdata =Wage)
preds

#We can also use local regression fits as building blocks in a GAM, using
#the lo() function
#Here we have used local regression for the age term, with a span of 0.7.

gam.lo=gam(wage~s(year ,df =4) +lo(age ,span =0.7) + education , data =Wage)
summary(gam.lo)

#We can also use the lo() function to create interactions before calling the
#gam() function. fits a two-term model, in which the first term is an interaction between
#year and age, fit by a local regression surface.

gam.lo.i=gam(wage~lo(year,age ,span =0.5) + education,  data =Wage)
summary(gam.lo.i)

#We can plot the resulting two-dimensional surface
library(akima)
plot(gam.lo.i)

#In order to fit a logistic regression GAM, we once again use the I() function
#in constructing the binary response variable, and set family=binomial

gam.lr=gam (I(wage >250)~year+s(age ,df =5) + education, family = binomial , data= Wage)
summary(gam.lr)

#Gr?fica de las predicciones

par(mfrow =c(1 ,3) )
plot(gam.lr ,se=T, col ="green")

#It is easy to see that there are no high earners in the <HS category

table (education ,I(wage >250) )
#Hence, we fit a logistic regression GAM using all but this category. This
#provides more sensible results.
gam.lr.s=gam (I(wage >250)~year+s(age ,df =5) + education , family =  binomial , data=Wage, subset =(education !="1. < HS Grad"))
plot(gam.lr.s,se=T,col =" green ")

par(mfrow =c(1 ,1) )
