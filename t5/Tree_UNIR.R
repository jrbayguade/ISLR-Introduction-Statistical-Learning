#####En este ejemplo se introducen inputs cualitativos en el árbol. Además se poda
####el árbol y se obtiene el parámetro del costo de complejidad por validación cruzada


library (tree) #Otra opci?n es el paquete rpart, ambos hacen los que se
#llama CART (classification and regression trees) y no CHAID, que es un m?todo de
#construcci?n de ?rboles basado en pruebas estad?sticas (F y Ji cuadrado), en el cual
#la partici?n puede tener m?s de dos elementos por rama

###############Classification trees 


#We first use classification trees to analyze the Carseats data set. In these
#data, Sales is a continuous variable, and so we begin by recoding it as a
#binary variable.

library(ISLR)
attach(Carseats)
High= ifelse (Sales <=8 ,"No","Yes")#Output
class(High) #Tiene que ser un factor en todos los an?lisis, habr?a que cambiarlo
class(ShelveLoc) #
#Finally, we use the data.frame() function to merge High with the rest of
#the Carseats data

Carseats =data.frame(Carseats, High)
Carseats

#We now use the tree() function to fit a classification tree in order to predict
#High using all variables but Sales (Sales se quita porque High se gener? a partir de Sales)

tree.carseats = tree(as.factor(High)~.-Sales, Carseats)

#The summary() function lists the variables that are used as internal nodes
#in the tree, the number of terminal nodes, and the (training) error rate
#(porcentaje de clasificaci?n incorrecta)

summary(tree.carseats)

#We see that the training error rate is 9%. For classification trees, the deviance
#reported in the output of summary() is given by

# sum_m sum_k n_{mk} log \hat{p}_{mk}

#where n_{mk} is the number of observations in the mth terminal node that
#belong to the kth class (la variable respuesta es categ?rica). A small deviance indicates a tree that provides
#a good fit to the (training) data
#The residual mean deviance reported is
#simply the deviance divided by n???|T0|, con T_o el n?mero de nodos terminales,
#which in this case is 400???27 = 373.

#We use the plot() function to display the tree structure,
#and the text() function to display the node labels.
#The argument pretty=0 instructs R to include the category names for any qualitative predictors,
#rather than simply displaying a letter for each category


#The most important indicator of Sales appears to be shelving location,
#since the first branch differentiates Good locations from Bad and Medium
#locations.

#Observar que ShelveLoc es un factor, y que de un lado de la rama se juntaron Bad y Medium, mientras
#que del Otro Good. Las cualitativas sí se parten según una desigualdad.
plot(tree.carseats)
text(tree.carseats , pretty =0)

#If we just type the name of the tree object, R prints output corresponding
#to each branch of the tree. R displays the split criterion (e.g. Price<92.5), the
#number of observations in that branch, the deviance, the overall prediction
#for the branch (Yes or No), and the fraction of observations in that branch
#that take on values of Yes and No. Branches that lead to terminal nodes are
#indicated using asterisks.
#Entiendo que Yes o No antes del par?ntesis es la decisi?n que se tomar?a en el nodo
#de acuerdo a la proporci?n de Yes y No en la rama con un punto de corte de 0.5.
#Adem?s en los parentesis viene primero la proporci?n de No y luego la de Yes. por ejemplo
#ShelveLoc: Good 85 90.330 Yes (0.22353 0.77647), indica que cuando ShleveLoc es Good, rama derecha,
#se tienen 85 observaciones, con devianza de 90.330 y decisi?n en la respuesta de Yes (ventas superiores a 8)
#y proporci?n de No de 0.2353 y de Yes de 0.77647, por eso se toma la decisi?n de Yes, pues es superior
#la proporci?n

tree.carseats

#In order to properly evaluate the performance of a classification tree on
#these data, we must estimate the test error rather than simply computing
#the training error. We split the observations into a training set and a test
#set

#The predict() function can be used for this purpose. In the
#case of a classification tree, the argument type="class" instructs R to return
#the actual class prediction.

nrow(Carseats)#400 observaciones
#La mitad se usa de entrenamiento y la otra mitad de prueba

set.seed (2)
#Conjunto de entrenamiento
train = sample(1: nrow(Carseats), 200)
train
#Conjunto de prueba son las restantes
Carseats.test= Carseats[- train,]
#Variable respuesta en el conjunto de prueba
High.test=High[- train ]
High.test
#Ajuste del ?rbol de clasificaci?n en el conjunto de entrenamiento
#tomamos como subset solo las observaciones en la muestra de prueba
tree.carseats = tree(as.factor(High)~.-Sales ,Carseats,subset = train )
#Predicci?n del modelo obtenido en el conjunto de entrenamiento
#sobre el conjunto de prueba
tree.pred= predict(tree.carseats, Carseats.test, type ="class")
tree.pred
#Tabla de clasificaci?n o matriz de confusi?n
table<-table (tree.pred, High.test)
table
#Proporci?n de observaciones correctamente claasificadas (77%)
(table[1,1]+table[2,2])/sum(table)

#Podar el árbol

#Next, we consider whether pruning the tree might lead to improved results.
#The function cv.tree() performs cross-validation in order to deter-
#mine the optimal level of tree complexity; cost complexity pruning is used
#in order to select a sequence of trees for consideration

#We use FUN=prune.misclass in order to indicate that we want the classification error
#rate to guide the cross-validation and pruning process, rather than the
#default for the cv.tree() function, which is deviance. The cv.tree() function
#reports the number of terminal nodes of each tree considered (size) as
#well as the corresponding error rate and the value of the cost-complexity
#parameter used (k, which corresponds to ?? in (8.4)). Todo esto se
#hace sobre la muestra de entrenamiento

#La semilla es para la validaci?n cruzada
set.seed (3)
cv.carseats =cv.tree(tree.carseats, FUN =prune.misclass )
cv.carseats

#Note that, despite the name, dev corresponds to the cross-validation error
#rate in this instance. The trees with nine and forurteen terminal nodes results in the lowest
#cross-validation error rate, with 66 cross-validation errors.

#We plot the error rate as a function of both size (tamaño del árbol, número de nodos terminales) and
#k (parámetro de complejidad).

#Vemos como el par?metro de complejidad ?ptimo es 2, que es cuando baja la devianza 
par(mfrow =c(1,2))
plot(cv.carseats$size ,cv.carseats$dev ,type ="b")
plot(cv.carseats$k ,cv.carseats$dev ,type ="b")
par(mfrow =c(1,1))
#podemos escoger 8 o 9 con el tama?o ?ptimo del ?rbol, tomamos el m?s peque?o (en el
#libro no hay ese problema pues el m?nimo fue ?nico)
#O sea tomamos la subgr?fica de tama?o 9 (9 nodos terminales)

prune.carseats =prune.misclass(tree.carseats,best =8)
prune.carseats
class(prune.carseats)
#?rbol asociado
plot(prune.carseats)
text(prune.carseats, pretty =0)
#How well does this pruned tree perform on the test data set? Once again,
#we apply the predict() function.
tree.pred= predict (prune.carseats, Carseats.test, type ="class")
tree.pred
#Tabla de clasificaci?n
table2<-table(tree.pred, High.test)
table2
#Proporci?n de observaciones correctamente claasificadas (77.5%)
(table2[1,1]+table2[2,2])/sum(table2)
#not only has the pruning process produced a more interpretable tree, but it has also
#improved the classification accuracy.

#If we increase the value of best, we obtain a larger pruned tree 

prune.carseats =prune.misclass (tree.carseats ,best =17)
plot(prune.carseats )
text(prune.carseats, pretty =0)
tree.pred= predict (prune.carseats, Carseats.test ,type ="class")
table3<-table(tree.pred, High.test )
table3
(table3[1,1]+table3[2,2])/sum(table3)

###############Regression trees 

library (tree) #Otra opci?n es el paquete rpart, ambos hacen los que se
#llama CART (classification and regression trees) y no CHAID, que es un m?todo de
#construcci?n de ?rboles basado en pruebas estad?sticas (F y Ji cuadrado), en el cual
#la partici?n puede tener m?s de dos elementos por rama

#Here we fit a regression tree to the Boston data set (contenido en la librer?a MASS)

library (MASS)

Boston

#La respuesta es medv medv= median value of owner-occupied homes in \$1000s.

#First, we create a
#training set, and fit the tree to the training data (mitad de prueba y mitad de entrenamiento) 

set.seed (1)
train = sample(1:nrow( Boston), nrow(Boston )/2)
#Ajuste en la muestra de entrenamiento, el modelo tiene como variables explicativas todas menos medv
tree.boston =tree(medv~., Boston , subset =train )
tree.boston
#Aqu? a diferencia del ?rbol de clasificaci?n, el ?ltimo n?mero es la media de la respuesta medv
#asociada a los individuos en esa rama

#summary() indicates that only four of the variables
#have been used in constructing the tree.
#In the context of a regression
#tree, the deviance is simply the sum of squared errors for the tree.
summary(tree.boston)
#We now plot the tree (la variable m?s importante es rm, pues es la primera en dividir el ?rbol)
plot(tree.boston)
text(tree.boston, pretty =0)
#The variable lstat measures the percentage of individuals with lower socioeconomic
#status. rm is the average number of rooms per dwelling.

#Cuando hay menos cuartos (rama izquierda), la media en la mediana del valor de la vivienda es m?s baja (valores
#en nodos finales del lado izquierdo menores que los del derecho). As? cuando
#el porcentaje de individuos con bajo
#estado socioecon?mico es inferior a 14.405 y el n?mero de cuertos es inferior a a 6.543 (rama izquierda) 
#se tiene que la media asoicada al valor es 21.387, que es
#superior a los valores asociados a porcentajes mayorees de individuos con bajo nivel socioecon?mico

#Now we use the cv.tree() function to see whether pruning the tree will
#improve performance

#Guide the cross-validation and pruning process with the
#default for the cv.tree() function, which is deviance. The cv.tree() function
#reports the number of terminal nodes of each tree considered (size) as
#well as the corresponding deviance and the value of the cost-complexity
#parameter used (k, which corresponds to ?? in (8.4)). Todo esto se
#hace sobre la muestra de entrenamiento

cv.boston =cv.tree(tree.boston)
cv.boston
#In this case, the most complex tree is selected by cross-validation (al aumentar el tama?o disminuye
#la suma residual, y el tama?o 7 es el del ?rbol completo)
plot(cv.boston$size ,cv.boston$dev, type="b")
#However, if we wish to prune the tree, we could do so as follows, using the
#prune.tree() function:

prune.boston = prune.tree(tree.boston,best =5)
plot(prune.boston )
text( prune.boston, pretty =0)

#In keeping with the cross-validation results, we use the unpruned tree to
#make predictions on the test set.

#Valores estimados (medias) bajo el ?rbol en el conjunto de prueba

yhat= predict(tree.boston, newdata = Boston[-train,])
yhat
#Valor de la respuesta en el conjunto de prueba
boston.test = Boston [-train ,"medv"]
boston.test
#Diagrama de dispersi?n entre valores observados y predichos
plot(yhat, boston.test)
abline (0,1)
#ECM
mean((yhat -boston.test) ^2)
#In other words, the test set MSE associated with the regression tree is
#35.28.

#The square root of the MSE is therefore around 5.94, indicating
#that this model leads to test predictions that are within around $5,940 of
#the true median home value for the suburb.
sqrt(mean((yhat -boston.test) ^2))
