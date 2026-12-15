## -----------------------------------------------------------------------------
#| output: true
#| echo: true

if(4 > 3) print("Verdadero") # Imprime "verdadero" si la condicion se cumple

if(4 < 3) print("Verdadero") #  No Imprime "verdadero" debido a que la condicion no se cumple
  


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

if(3 > 2) {
  print("Imprime")
}



## -----------------------------------------------------------------------------
#| output: false
#| echo: true

x <- if(3 > 4){
  print("Verdadero") 
  } else {
  print("False")
  }



## -----------------------------------------------------------------------------
x


## -----------------------------------------------------------------------------
#| output: true
#| echo: true


x1 <- -10:10

x2 <- ifelse(x1 > 0, x1 + 10, x1 - 5)
x2 <- paste(x1, x2)




## -----------------------------------------------------------------------------
x2


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

for (x in 5:7) {
  cat("--Inicia el proceso--\n")
  cat("El actual numero es", x, "\n")
  cat("--Finaliza el proceso--\n\n")
}



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

x <- c(0.4, 1.1, 0.34, 0.55)

for (i in x ) {
  cat("El numero a multiplicar es", i, "\n" )
  print(2*i)
}

for (i in 1:length(x)) {
  cat("El numero a multiplicar es", x[i], "\n" )
  print(2*x[i])
}



## -----------------------------------------------------------------------------
#| output: false
#| echo: true

x1 <- matrix(rpois(12, 8), 4, 3)
x2 <- rep(0, 4)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

for (i in 1:4) {
  cat("Los numeros a sumar son", x1[i,], "\n" )
  x2[i] <- sum(x1[i,])
}

x2


## -----------------------------------------------------------------------------


# Inicializamos una variable
x <- 1

# Definimos la condición
while (x <= 7) {
  # Incrementamos la variable de control
  x <- x + 1
  cat("\n'x' es ahora", x, "\n")
  cat("'mi condicion ahora es", x<=7, "\n")
}



## -----------------------------------------------------------------------------

test <- function(){
  print("Hola mundo")
}

test()


## -----------------------------------------------------------------------------
edad <- function(x){
  texto <- paste("Vengo de Palmira, tengo", x, "años ")
  cat(texto)
}

edad(220)
edad("setenta y tantos")


## -----------------------------------------------------------------------------
suma =
  function(x, y) {
  return(x + y)
}

suma(x=4, y=6)  # Probando la función


## -----------------------------------------------------------------------------
# Función para calcular el área de un rectángulo
area_rectangulo = function(base, altura) {
  # El cuerpo de la función
  area = base * altura
  
  # Devolver el valor del área
  return(area)
}

X= 10
Y= 3453
area_rectangulo(X,Y)



## -----------------------------------------------------------------------------


df <- data.frame(
  a = rnorm(10),
  b = rnorm(10),
  c = rnorm(10),
  d = rnorm(10)
)

df$a <- (df$a - min(df$a, na.rm = TRUE)) / 
  (max(df$a, na.rm = TRUE) - min(df$a, na.rm = TRUE))
df$b <- (df$b - min(df$b, na.rm = TRUE)) / 
  (max(df$b, na.rm = TRUE) - min(df$a, na.rm = TRUE))
df$c <- (df$c - min(df$c, na.rm = TRUE)) / 
  (max(df$c, na.rm = TRUE) - min(df$c, na.rm = TRUE))
df$d <- (df$d - min(df$d, na.rm = TRUE)) / 
  (max(df$d, na.rm = TRUE) - min(df$d, na.rm = TRUE))


## -----------------------------------------------------------------------------
df


## -----------------------------------------------------------------------------
#| output: false
#| echo: false

df <- data.frame(
  a = rnorm(10),
  b = rnorm(10),
  c = rnorm(10),
  d = rnorm(10)
)


## -----------------------------------------------------------------------------

rescale <- function(x) {
rng <- range(x, na.rm = TRUE)
(x - rng[1]) / rng[2] - rng[1]
}

df$a <- rescale(df$a)
df$b <- rescale(df$b)
df$c <- rescale(df$c)
df$d <- rescale(df$d)


## -----------------------------------------------------------------------------
df


## -----------------------------------------------------------------------------
x <- matrix(1:30, 10, 3)


## -----------------------------------------------------------------------------
apply(x, 1, sum)


## -----------------------------------------------------------------------------
apply(x, 1, length)


## -----------------------------------------------------------------------------
apply(x, 2, sum)


## -----------------------------------------------------------------------------
apply(x, 2, length)


## -----------------------------------------------------------------------------
lapply(x, sum)


## -----------------------------------------------------------------------------
x1 <- c(1:9)
x2 <- c(1:12)
x3 <- c(1:15)

lista <- list(x1, x2, x3)


## -----------------------------------------------------------------------------

lapply(lista, sum)



## -----------------------------------------------------------------------------
sapply(lista, sum)


## -----------------------------------------------------------------------------

vapply(lista, sum, numeric(1))



## -----------------------------------------------------------------------------
x5 <- as.data.frame(cbind(c(1,1,1,1,1,2,2,2,2,2), x))


## -----------------------------------------------------------------------------
tapply(x5$V2, x5$V1, mean)


## -----------------------------------------------------------------------------
mapply(rep, 1:9, 9:1)

