## -----------------------------------------------------------------------------
#| output: false
#| echo: true
lm.fit=lm(Petal.Length~Petal.Width,data=iris)

lm.fit


## -----------------------------------------------------------------------------
names(lm.fit)


## -----------------------------------------------------------------------------
summary(lm.fit)


## -----------------------------------------------------------------------------
plot(Petal.Length~Petal.Width,data=iris)

abline(1.083,2.229,col='darkblue')


## -----------------------------------------------------------------------------
predict.lm(lm.fit,data.frame(Petal.Width=1))


## -----------------------------------------------------------------------------
m=c(2,4,7,8,15,29)

predict.lm(lm.fit,data.frame(Petal.Width=m))


## -----------------------------------------------------------------------------
library(ggplot2)
ggplot(data = iris, aes(x = Sepal.Length, y = Sepal.Width, col = Species)) +
  geom_point()


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
set.seed(12345)
size = floor(0.70 * nrow(iris))
idx = sample(seq_len(nrow(iris)), size = size)
iris_train = iris[idx, ]
iris_test  = iris[-idx, ]


## -----------------------------------------------------------------------------
library(class)
k = sqrt(nrow(iris_train))
iris_prediction = knn(
  train = iris_train[1:4], 
  test = iris_test[1:4], 
  cl = iris_train[,ncol(iris_train)], 
  k = k
)


## -----------------------------------------------------------------------------
#| output: false
#| echo: true
# Cargar librerías
library(e1071)
library(ggplot2)


## -----------------------------------------------------------------------------
# Cargar datos de iris
data(iris)

# Seleccionar las columnas con las características
datos = iris[, 1:4]


## -----------------------------------------------------------------------------
# Realizar agrupamiento difuso
resultados = cmeans(datos, centers=3)

# Obtener los centros de los grupos
centros = resultados$centers

# Asignar nombres a las columnas
colnames(centros) = colnames(datos)

# Asignar cada observación a un grupo
grupos = resultados$cluster

# Añadir la asignación de grupos al conjunto de datos
iris$Grupo = factor(grupos)


## -----------------------------------------------------------------------------
# Graficar los datos y los centros de los grupos
ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width, color = Grupo)) +
  geom_point() +
  geom_point(data = as.data.frame(centros), aes(x = Sepal.Length, y = Sepal.Width), size = 5, shape = 8, color = "black") +
  theme_minimal() +
  labs(title = "Agrupamiento difuso en datos de iris", x = "Longitud del sépalo", y = "Anchura del sépalo") +
  scale_color_manual(values = c("red", "blue", "green")) +
  guides(color = guide_legend(title = "Especies"))



## -----------------------------------------------------------------------------
#| output: false
#| echo: true
library(tidyverse)
library(class)
library(gmodels)
library(caret)
library(e1071)
library(caTools)
library(ggplot2)
library(lattice)
library(nnet)
library(foreach)
library(glmnet)
library(randomForest)
data(iris)
str(iris)


## -----------------------------------------------------------------------------
summary(iris)


## -----------------------------------------------------------------------------
set.seed(12345)
size = floor(0.80 * nrow(iris))
idx = sample(seq_len(nrow(iris)), size = size)
iris_train = iris[idx, ]
iris_test  = iris[-idx, ]


## -----------------------------------------------------------------------------
forestIris = randomForest(Species ~ Petal.Width + Petal.Length, data = iris, prox = TRUE)
forestIris


## -----------------------------------------------------------------------------
getTree(forestIris, k = 3)


## -----------------------------------------------------------------------------
table(predict(forestIris), iris$Species)
prop.table(table(predict(forestIris), iris$Species))


## -----------------------------------------------------------------------------
iris.p <- classCenter(iris[, c(3, 4)], iris$Species, forestIris$prox)
plot(iris[, 3], iris[, 4], pch = 21, xlab = names(iris)[3], ylab = names(iris)[4], 
     bg = c("red", "blue", "green")[as.numeric(factor(iris$Species))], main = "Datos con centros de clase.")
points(iris.p[, 1], iris.p[, 2], pch = 21, cex = 2, bg = c("red", "blue", "green"))


## -----------------------------------------------------------------------------
forestIris1 <- randomForest(Species ~ Petal.Width + Petal.Length, data = iris, 
                            prox = TRUE, ntree = 50)
forestIris2 <- randomForest(Species ~ Petal.Width + Petal.Length, data = iris, 
                            prox = TRUE, ntree = 50)
forestIris3 <- randomForest(Species ~ Petal.Width + Petal.Length, data = iris, 
                            prox = TRUE, ntree = 50)
forestIris1
forestIris2
forestIris3



## -----------------------------------------------------------------------------
model <- combine(forestIris1, forestIris2, forestIris3)
model


## -----------------------------------------------------------------------------
table(predict(model, iris), iris$Species)


## -----------------------------------------------------------------------------
newdata <- data.frame(Sepal.Length <- rnorm(1000, mean(iris$Sepal.Length), sd(iris$Sepal.Length)), 
                      Sepal.Width <- rnorm(1000, mean(iris$Sepal.Width), sd(iris$Sepal.Width)), 
                      Petal.Width <- rnorm(1000, mean(iris$Petal.Width), sd(iris$Petal.Width)), 
                      Petal.Length <- rnorm(1000, mean(iris$Petal.Length), sd(iris$Petal.Length)))

pred <- predict(model, newdata)


## -----------------------------------------------------------------------------
plot(newdata[, 4], newdata[, 3], pch = 21, xlab = "Petal.Length", ylab = "Petal.Width", 
     bg = c("red", "blue", "green")[as.numeric(pred)], main = "Nuevos datos")


## ----warning=FALSE------------------------------------------------------------

#Ejemplo con dataset de diabetes en mujeres de  al menos 21 años
# Cargar librerias
library("SuperLearner")
library(MASS)

# Train y test: definir sets
train <- Pima.tr
test <- Pima.te

# Visualizar train
head(train)
# Se dividen variables x y y

y <- as.numeric(train[,8])-1
ytest <- as.numeric(test[,8])-1

x <- data.frame(train[,1:7])
xtest <- data.frame(test[,1:7])

#Con listwrappers se visualizan el listado de modelos posibles que se incluyen en la librería SuperLearner

listWrappers()

#Se realiza el modelo con un sólo tipo de modelo
set.seed(2024)
    single.model <- SuperLearner(y,
                                 x,
                                 family=binomial(),
                                 SL.library=list("SL.ranger"))
    single.model
    
#Se entrena el modelo ensamblado
set.seed(2024)
model <- SuperLearner(y,
                      x,
                      family=binomial(),
                      SL.library=list("SL.ranger",
                                      "SL.ksvm",
                                      "SL.ipredbagg",
                                      "SL.bayesglm"))

# Modelo final
model    


