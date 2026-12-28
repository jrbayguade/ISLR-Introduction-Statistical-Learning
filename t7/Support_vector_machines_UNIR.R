#####Support vector machines

#We begin by generating the observations, which belong
#to two classes. Here we demonstrate the use of this
#function on a two-dimensional example so that we can plot the resulting
#decision boundary.
set.seed (1)
x= matrix (rnorm (20*2) , ncol =2)
y=c(rep ( -1 ,10) , rep (1 ,10) )
#se suma un valor de 1 al valor de x en las variables de la clase 1
x[y==1 ,]= x[y==1 ,] + 1
##We begin by checking whether the classes are linearly separable.
##en col queda un vector indicando el color de cada observaci?n sseg?n el grupo
plot(x, col =(3-y))

#They are not. Next, we fit the support vector classifier. Note that in order
#for the svm() function to perform classification (as opposed to SVM-based
#regression), we must encode the response as a factor variable.

dat =data.frame (x=x, y=as.factor (y))
dat
#The argument scale=FALSE tells the svm() function not to scale each feature
#to have mean zero or standard deviation one; depending on the application,
#one might prefer to use scale=TRUE.

library ( e1071 )
svmfit =svm (y~., data=dat, kernel ="linear", cost =10, scale = FALSE )
#We can obtain some basic information about the support vector classifier
#fit using the summary() command
svmfit
summary(svmfit)

#The region of feature space that will be assigned to the ???1 class is shown in
#brown, and the region that will be assigned to the +1 class is shown in
#yellow (las observaciones en rojo son de la clase 1 y en negro de la clase 2).
#The decision boundary between the two classes is linear (because we
#used the argument kernel="linear"), though due to the way in which the
#plotting function is implemented in this library the decision boundary looks
#somewhat jagged in the plot. We see that in this case only one observation
#is misclassified (la cruz en rojo que est? del otro lado de la regi?n caf?).
#(Note that here the second feature is plotted on the x-axis
#and the first feature is plotted on the y-axis, in contrast to the behavior of
#the usual plot() function in R.) The support vectors are plotted as crosses
#and the remaining observations are plotted as circles; we see here that there
#are seven support vectors.
plot(svmfit, dat)

#We can determine the support vectores identities as follows

svmfit$index

#smaller value of the cost parameter (mayor margen y se puede dejar a m?s observaciones que se 
#clasifiquen mal o superen el margen)
#Now that a smaller value of the cost parameter is being used, we obtain a
#larger number of support vectors, because the margin is now wider. Unfortunately,
#the svm() function does not explicitly output the coefficients of
#the linear decision boundary obtained when the support vector classifier is
#fit, nor does it output the width of the margin.
svmfit =svm (y~., data=dat, kernel ="linear", cost =0.1, scale = FALSE )
plot(svmfit , dat )
svmfit$index
#tune(), to perform cross-vaidation. By default, tune() performs ten-fold cross-validation on a set
#of models of interest. The following command indicates that we want to compare SVMs with a linear
#kernel, using a range of values of the cost parameter

set.seed (1)
tune.out =tune(svm ,y~., data=dat, kernel ="linear", ranges = list(cost=c(0.001 , 0.01 , 0.1, 1 ,5 ,10 ,100)))

#We can easily access the cross-validation errors for each of these models
#using the summary() command
#We see that cost=0.05 results in the lowest cross-validation error rate (porcentaje de clasificaci?n
#global incorrecta, tanto de categor?a 1 como -1, o precisi?n)

summary(tune.out)

#The tune() function stores the best model obtained, which can be accessed as
#follows:

bestmod = tune.out$best.model
summary (bestmod)

#The predict() function can be used to predict the class label on a set of
#test observations, at any given value of the cost parameter. We begin by
#generating a test data set.

xtest = matrix(rnorm (20*2),ncol =2)
ytest = sample (c(-1,1) , 20, rep =TRUE )
xtest[ytest ==1 ,]= xtest[ ytest ==1 ,] + 1
testdat = data.frame (x=xtest, y=as.factor ( ytest ))

#Now we predict the class labels of these test observations. Here we use the
#best model obtained through cross-validation in order to make predictions.

ypred = predict(bestmod,testdat)
ypred
#Se obtiene la tabla de clasificaci?n o matriz de confusi?n
table (predict =ypred , truth = testdat$y )

#Thus, with this value of cost, 17 of the test observations are correctly
#classified. 

#What if we had instead used cost=0.01?

svmfit =svm (y~., data=dat, kernel ="linear", cost =0.01, scale = FALSE )
ypred = predict (svmfit ,testdat )
table ( predict =ypred, truth = testdat$y )

#In this case additional observations are misclassified

#Now consider a situation in which the two classes are linearly separable.
#Then we can find a separating hyperplane using the svm() function. We
#first further separate the two classes in our simulated data so that they are
#linearly separable:

x[y==1,]= x[y==1,]+0.5
plot(x, col =(y +5) /2, pch =19)

#Now the observations are just barely linearly separable. We fit the support
#vector classifier and plot the resulting hyperplane, using a very large value
#of cost so that no observations are misclassified.

#No training errors were made and only three support vectors were used.
#However, we can see from the figure that the margin is very narrow (because
#the observations that are not support vectors, indicated as circles, are very
#close to the decision boundary). It seems likely that this model will perform
#poorly on test data. 
dat =data.frame (x=x,y=as.factor (y))
svmfit =svm (y~., data=dat, kernel ="linear", cost =1e5)
summary (svmfit)
plot(svmfit, dat)

#We now try a smaller value of cost:

svmfit =svm (y~., data=dat, kernel ="linear", cost =1)
summary (svmfit)
plot(svmfit, dat)

#we misclassify a training observation, but we also obtain
#a much wider margin and make use of seven support vectors. It seems
#likely that this model will perform better on test data than the model

#In order to fit an SVM using a non-linear kernel, we once again use the svm()
#function. However, now we use a different value of the parameter kernel.
#To fit an SVM with a polynomial kernel we use kernel="polynomial", and
#to fit an SVM with a radial kernel we use kernel="radial". In the former
#case we also use the degree argument to specify a degree for the polynomial
#and in the latter case we use gamma to specify a
#value of ?? for the radial basis kernel

#We first generate some data with a non-linear class boundary, as follows:

#genera 400 normales, 200 para una variable y 200 para la otra
set.seed (1)
x= matrix (rnorm (200*2) , ncol =2)
#suma dos a las observaciones 1 a 100 y -2 a las 101 a 150
x [1:100,]=x [1:100 ,]+2
x [101:150 ,]= x [101:150 ,] -2
#Hay dos categor?as 1 y 2 que se guardan en el vector y, y se convierte en factor
y=c(rep(1,150),rep (2 ,50) )
dat =data.frame (x=x,y=as.factor (y))
#Plotting the data makes it clear that the class boundary is indeed nonlinear:
plot(x, col =y)

#The data is randomly split into training and testing groups.

#Muestra de 100 observaciones como muestra de entrenamiento

train = sample (200 ,100)

#We then fit the training data using the svm() function with a radial kernel and ?? = 1:

svmfit =svm (y~.,data=dat [train,], kernel ="radial", gamma =1, cost =1)

#The plot shows that the resulting SVM has a decidedly non-linear boundary. (recordar negros
#de un grupo y rojos del otro y las cruces son los support vectors)
#We can see from the figure that there are a fair number of training errors
#in this SVM fit.

plot(svmfit, dat [train ,])

#The summary() function can be used to obtain some information about
#the SVM fit:

summary(svmfit)

#If we increase the value of cost, we can reduce the number
#of training errors. However, this comes at the price of a more irregular
#decision boundary that seems to be at risk of overfitting the data.

svmfit =svm (y~.,data=dat [train,], kernel ="radial", gamma =1, cost =1e5)
plot(svmfit , dat [train ,])

#We can perform cross-validation using tune() to select the best choice of
#?? and cost for an SVM with a radial kernel (se dan rangos al costo y a gama)
#Therefore, the best choice of parameters involves cost=1 and gamma=0.5. cost=10 y gama=0.05,
#cost 1 y gama 1 y cost 1 y gama 2, cost 1 gama de 4,
#todos dan error de 0.07. En el libro escogen cost de 1 y gama de 2

set.seed (1)
tune.out =tune(svm, y~., data =dat [train,], kernel ="radial",
                 ranges =list(cost=c (0.1 ,1 ,10 ,100 ,1000), gamma =c(0.5 ,1 ,2 ,3 ,4) ))
summary (tune.out)

#Podemos ver que en nuestro caso la gama elegida es de 0.5 y el costo es de 1

tune.out$best.model$gamma
tune.out$best.model$cost

#We can view the test set predictions for this model by applying the predict()
#function to the data. Notice that to do this we subset the dataframe dat
#using -train as an index set.

#O sea se obtiene la tabla entre las y reales en el conjunto de prueba, dado
#por dat [-train ,"y"] y se grafica contra las prediciones dadas por el mejor modelo
#elegido tune.out$best.mode para aquellas observaciones nuevas (las de la muestra de prueba) dadas por newx

table (true=dat [-train ,"y"], pred= predict(tune.out$best.model, newx=dat[- train,]))

tab<-table (true=dat [-train ,"y"], pred= predict(tune.out$best.model, newx=dat[- train,]))

#Sensitividad (true positive rate)

tab<-table (true=dat [-train ,"y"], pred= predict(tune.out$best.model, newx=dat[- train,]))
tab
tab[2,2]/sum(tab[2,]) #0.2608

#Especificidad

tab[1,1]/sum(tab[1,]) #0.7013

#1-Especificidad (false positive rate)

1-(tab[1,1]/sum(tab[1,])) #0.2987

#SVMs and support vector classifiers output class labels for each observation.
#However, it is also possible to obtain fitted values for each observation,
#which are the numerical scores used to obtain the class labels.
#Es la combinaci?n lineal en el caso de un support vector classifier o la ecuaci?n 9.23 para uno no lineal
#In essence, the sign of the fitted value determines
#on which side of the decision boundary the observation lies. Therefore, the
#relationship between the fitted value and the class prediction for a given
#observation is simple: if the fitted value exceeds zero then the observation
#is assigned to one class, and if it is less than zero than it is assigned to the
#other.

#In order to obtain the fitted values for a given SVM model fit, we
#use decision.values=TRUE when fitting svm(). Then the predict() function
#will output the fitted values.

#Se ajusta el modelo sobre la muestra de entrenamiento, generando los valores ajustados. Usar el costo y valor 
#gama ?ptimos, en mis an?lisis no necesariamente coinciden con los del libro, pero es el ?ptimo
#obtenido
svmfit.opt =svm (y~., data=dat [train,], kernel ="radial", gamma =2, cost =1, decision.values =T)
svmfit.opt
fitted = attributes(predict (svmfit.opt,dat [train,], decision.values = TRUE))$decision.values
fitted

###Obtener probabilidades de pertenencia a cada grupo
svmfit.opt =svm (y~., data=dat [train,], kernel ="radial", gamma =2, cost =1, probability =T)
svmfit.opt


p2<-predict(svmfit.opt,dat [train,], probability = TRUE)
p2

#Aqu? la categor?a 1 cambia a cero y la 2 cambia a 1, tanto en la respuesta
#como en los valores predichos (categor?a predicha)
y2 <- as.numeric(dat[train,"y"])-1

#Curva ROC con otra librer?a y las probabilidades

library(pROC)
#Asignamos la probabilidad de la segunda categor?a (valor 1) a un vector
prob_asignada<-attributes(p2)$probabilities[,2]
prob_asignada
#Curva ROC (sensitividad), es la categor?a (con valores 0 y 1) contra la probabilidad de pertenecer a la
#categor?a 1
ROC <- plot.roc(y2, prob_asignada)
ROC #?rea bajo curva (AUC) de 0.9848, entre m?s cercana a uno es mejor 

#If the response is a factor containing more than two levels, then the svm()
#function will perform multi-class classification using the one-versus-one approach.
#We explore that setting here by generating a third class of observations (van del 0 a al 2)

set.seed (1)
x= rbind (x, matrix (rnorm (50*2) , ncol =2))
x
y=c(y, rep (0 ,50) )
x[y==0,2]=x[y==0 ,2]+2
dat=data.frame (x=x, y=as.factor (y))
dat
par(mfrow =c(1 ,1) )
plot(x,col =(y+1) )
#We now fit an SVM to the data 

svmfit =svm (y~., data=dat , kernel="radial", cost =10, gamma =1)
plot(svmfit, dat )

#We now examine the Khan data set, which consists of a number of tissue
#samples corresponding to four distinct types of small round blue cell tumors.
#For each tissue sample, gene expression measurements are available.
#The data set consists of training data, xtrain and ytrain, and testing data,
#xtest and ytest.
#We examine the dimension of the data:

library (ISLR)
names(Khan)
dim(Khan$xtrain)
dim(Khan$xtest)
length(Khan$ytrain)
length(Khan$ytest)

#This data set consists of expression measurements for 2308 genes. The
#training and test sets consist of 63 and 20 observations respectively.

table(Khan$ytrain)
table(Khan$ytest)

#We will use a support vector approach to predict cancer subtype using gene
#expression measurements. In this data set, there are a very large number
#of features relative to the number of observations. This suggests that we
#should use a linear kernel, because the additional flexibility that will result
#from using a polynomial or radial kernel is unnecessary.

dat=data.frame(x= Khan$xtrain , y=as.factor(Khan$ytrain))

out=svm(y~., data=dat, kernel ="linear",cost =10)
summary(out)

#We see that there are no training errors. In fact, this is not surprising,
#because the large number of variables relative to the number of observations
#implies that it is easy to find hyperplanes that fully separate the classes
table(out$fitted,dat$y)

#We are most interested not in the support vector classifier's performance on the
#training observations, but rather its performance on the test observations.

#We see that using cost=10 yields two test set errors on this data.
dat.te=data.frame (x= Khan$xtest, y=as.factor(Khan$ytest))
pred.te= predict(out, newdata =dat.te)
table (pred.te, dat.te$y)