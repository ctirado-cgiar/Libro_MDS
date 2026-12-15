## -----------------------------------------------------------------------------
#| output: false
#| echo: false

library(tidyverse)
library(agridat)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

head(iris)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

tail(iris)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

View(iris)



## -----------------------------------------------------------------------------
names(iris)


## -----------------------------------------------------------------------------
colnames(iris)


## -----------------------------------------------------------------------------
head(iris$Species, 30)


## -----------------------------------------------------------------------------

str(iris)


## -----------------------------------------------------------------------------
summary(iris)


## -----------------------------------------------------------------------------
head(filter(iris, Species == "setosa"))


## -----------------------------------------------------------------------------
head(filter(iris, Species == "virginica"))


## -----------------------------------------------------------------------------
filter(iris, Species == "setosa" & Sepal.Width < mean(Sepal.Width))


## -----------------------------------------------------------------------------
filter(iris, Species == c("setosa", "virginica") & Sepal.Width < mean(Sepal.Width))


## -----------------------------------------------------------------------------

iris |>
filter(Species == "setosa" & Sepal.Width < mean(Sepal.Width)) |>
mutate(Sepal_metros_2 = Sepal.Width*Sepal.Length)


## -----------------------------------------------------------------------------
# Extraccion segun su posicion
# Extraemos los datos de las filas 10, 20 y 25
iris |>
  slice(c(10, 20, 25))


## -----------------------------------------------------------------------------

# Extraer observaciones con 25% menor anchura de petalos 
iris |>
  slice_min(Petal.Width, prop = 0.25)


## -----------------------------------------------------------------------------

iris |>
arrange(Sepal.Width) |>
slice_head(n = 10)

iris |>
arrange(across(Sepal.Width, desc)) |>
slice_head(n = 10)


## -----------------------------------------------------------------------------
iris|>
subset(Sepal.Width >= mean(Sepal.Width)) |>
slice_head(n = 10)



## -----------------------------------------------------------------------------
iris |>
  count(Species)


## -----------------------------------------------------------------------------

iris |>
select(Species) |>
slice_head(n = 10)



## -----------------------------------------------------------------------------
iris |>
  select(where(is.numeric)) |>
  slice_head(n = 10)



## -----------------------------------------------------------------------------
iris |>
  rename(Ancho_sepalo = Sepal.Width) |>
  slice_head(n=10)

iris |>
  relocate(Species, .before= Sepal.Length) |>
  slice_head(n=10)

iris |>
      group_by(Species) |>
      mutate(Total_na = is.na(Sepal.Length)) |>
      slice_head(n = 20)
  



## -----------------------------------------------------------------------------
iris |>
  group_by(Species) |>
  tally()



## -----------------------------------------------------------------------------

iris |>
  group_by(Species) |>
  summarise(
    min = min(Sepal.Length),
    max = max(Sepal.Length),
    mean = mean(Sepal.Length)
  )



## -----------------------------------------------------------------------------

A <- data.frame(id=c(1,2,2,3),cod=c(23,65,60,87),name=c("Leia","Luke","Yoda","Hank"))
B <- data.frame(id=c(2,3,4),cod=c(65,87,29),age=c(23,20,25))


## -----------------------------------------------------------------------------
A |> 
  inner_join(B)

A |>
  left_join(B)

A |>
  right_join(B)

A |>
  full_join(B)


