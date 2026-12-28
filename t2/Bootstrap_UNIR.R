##########Bootstrap

#####Estimating the Accuracy of a Statistic of Interest

#First, we must create a function that computes the statistic of interest.
#Second, we use the the boot() function, which is part of the boot library, to
#perform the bootstrap by repeatedly sampling observations from the data
#set with replacement (el tama?o de las muestras ens el mismo que el del conjunto de datos
#original).

#Portfolio data set in the ISLR package. A simple simulated data set containing 100 returns
#for each of two assets, X and Y. The data is used to estimate the optimal fraction to invest
#in each asset to minimize investment risk of the combined portfolio. 

#We will invest a fraction \alpha of our money in X, and will
#invest the remaining 1 - \alpha  in Y . Since there is variability associated with
#the returns on these two assets, we wish to choose \alpha to minimize the total
#risk, or variance, of our investment. In other words, we want to minimize
#Var(\alpha X +(1-\alpha) Y ). The value that minimizes the risk
#is given by

#\alpha=(var (Y)-cov (X,Y))/(var (X)+var (Y) -2*cov (X,Y))



library(ISLR)

data("Portfolio")
Portfolio

#We must first create
#a function, alpha.fn(), which takes as input the (X, Y ) data as well as
#a vector indicating which observations should be used to estimate \alpha (el valor ?ptimo)

#Estimar?amos en cada muestra por remplazo generada en el procesos bootstrap, las varianzas
# asociadas a X y a Y y las covarianzas correspodnientes. Calculamos el valor de alpha en cada muestra
#y podemos estimar a alpha usando los datos originial y podemos calcular similarmente
#su desviaci?n est?ndar usando la informaci?n de todas las muestras

##La funci?n depende de un conjunto de datos y de un conjunto de observaciones indexadas
##seg?n index y regresa el valor de alpha en esos datos

alpha.fn= function (data, index){
  X= data$X [index ]
  Y= data$Y [index ]
  return (( var (Y)-cov (X,Y))/( var (X)+var (Y) -2* cov (X,Y)))
  }

#For instance, the following command tells R to estimate \alpha using all 100 observations.

alpha.fn(Portfolio,1:100)

#The next command uses the sample() function to randomly select 100 observations
#from the range 1 to 100, with replacement. This is equivalent
#to constructing a new bootstrap data set and recomputing ^?? based on the
#new data set.

set.seed(1)
#usamos una muestra con remplazo, replace=T de los indices 1 a 100 y sobre esa
#se aplica la funci?n generada arriba
alpha.fn(Portfolio, sample(100,100,replace =T))

#We can implement a bootstrap analysis by performing this command many
#times, recording all of the corresponding estimates for ??, and computing
#the resulting standard deviation. However, the boot() function automates
#this approach. Below we produce R = 1,000 bootstrap estimates for ??

library(boot)
#The final output shows that using the original data, \hat{\alpha} = 0.5758, and that
#the bootstrap estimate for SE(\hat{\alpha}) is  0.09366347

boot(Portfolio,alpha.fn,R =1000)

#Gr?fica de la distribuci?n generada

results<-boot(Portfolio,alpha.fn,R =1000)

plot(results)

###Estimating the Accuracy of a Linear Regression Model

#The bootstrap approach can be used to assess the variability of the coefficient
#estimates and predictions from a statistical learning method. Here
#we use the bootstrap approach in order to assess the variability of the
#estimates for \beta_0 and \beta_1, the intercept and slope terms for the linear regression
#model that uses horsepower to predict mpg in the Auto data set.

#We will compare the estimates obtained using the bootstrap to those obtained
#using the formulas for SE(\hat{\beta_0}) and SE(\hat{\beta_1})

#We first create a simple function, boot.fn(), which takes in the Auto data
#set as well as a set of indices for the observations, and returns the intercept
#and slope estimates for the linear regression model.

#mpg= miles per galon, horsepower = Engine horse power

boot.fn= function (data,index)
   return (coef(lm(mpg~horsepower,data =data, subset =index)))

#We then apply this function to the full set of 392 observations in order to compute the estimates
##of \beta_0 and \beta_1 on the entire data set

Auto
boot.fn(Auto,1:392)

#The boot.fn() function can also be used in order to create bootstrap estimates
#for the intercept and slope terms by randomly sampling from among
#the observations with replacement (se usan muestras con remplazo de tama?o el mismo que el conjunto de datos)

#Aqu? se muestran los valores asociados a dos muestras distintas

set.seed (1)
#Muestra 1
boot.fn(Auto, sample(392,392, replace =T))
#Muestra 2
boot.fn(Auto, sample (392,392, replace =T))

#Next, we use the boot() function to compute the standard errors of 1,000
#bootstrap estimates for the intercept and slope terms.

boot(Auto,boot.fn ,1000)

#This indicates that the bootstrap estimate for SE(\hat{\beta_0}) is 0.8413, and that
#the bootstrap estimate for SE(SE(\hat{\beta_1})) is 0.00734.

#Podemos obtener las gr?ficas asociadas a cada coeficiente
#(se ve como en las colas no hay tan buen ajuste a la normal)

results<-boot(Auto,boot.fn,1000)
#T?rmino constante
plot(results, index=1)
#T?rmino lineal
plot(results, index=2)

