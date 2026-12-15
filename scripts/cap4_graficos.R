## -----------------------------------------------------------------------------
#| output: true
#| echo: true

plot(iris)



## -----------------------------------------------------------------------------
plot(iris[[1]], iris[[2]])


## -----------------------------------------------------------------------------
plot(iris$Sepal.Length, iris$Sepal.Width)


## -----------------------------------------------------------------------------
plot(UKDriverDeaths)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

plot(UKDriverDeaths, type = "p")



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

plot(UKDriverDeaths, type = "o")



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

plot(iris$Species)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

barplot(table(iris$Species))


## -----------------------------------------------------------------------------
plot(iris$Species, iris$Sepal.Length)


## -----------------------------------------------------------------------------
boxplot(Sepal.Length ~ Species, data = iris)


## -----------------------------------------------------------------------------
boxplot(iris$Sepal.Length)


## -----------------------------------------------------------------------------
# Crear un histograma de la variable Sepal.Length del conjunto de datos iris
hist(x = iris$Sepal.Length)



## -----------------------------------------------------------------------------
#| echo: true
#| output: true

plot(x = 1,                 
     xlab = "Titulo eje x", 
     ylab = "Titulo eje y",
     xlim = c(0, 100), 
     ylim = c(0, 100),
     main = "Titulo del grafico",
     type = "n")


## -----------------------------------------------------------------------------
#| echo: true
#| output: true

plot(x = iris$Species, y = iris$Sepal.Length,                
     xlab = "Species", 
     ylab = "Sepal.Length",
     # xlim = c(0, 100), # Como x es un vector tipo factor no se usa 
     ylim = c(3, 9),
     main = "Boxplot Species",
     col = c("red", "green", "blue"))


## -----------------------------------------------------------------------------
#| echo: false
#| output: true

colors <- c("#A4D3EE", "#9ACD32", "#EE5C42")
plot(iris[[3]], iris[[4]],
    ylab = "Petal.Width",
    xlab = "Petal.Length",
    xlim = c(0, 8),
    ylim = c(0, 3),
    main = "Iris Scatterplot",
    pch = 16, 
    col = colors[factor(iris$Species)],
    bty = "L" )
abline(lm(iris[[4]] ~ iris[[3]]), lty = 2) 
legend("bottomright", 
        legend = c("setosa", "versicolor", "virginica"),
        pch = c(16, 16, 16),
        col = colors)


## -----------------------------------------------------------------------------
#| echo: false
#| output: true

boxplot(iris$Sepal.Length ~ iris$Species,
    main = "Iris Boxplot", 
    ylab = "Sepal Length",
    xlab = "Species",
    boxwex = 0.25,
    col = colors, 
    axes = FALSE)
axis(1)
axis(2)
stripchart(iris$Sepal.Length ~ iris$Species,
          method = "jitter", pch = 19, add = TRUE,
          vertical = TRUE, col = adjustcolor(c("#A4D3EE", "#9ACD32", "#EE5C42"),
          alpha.f = 0.5)
)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

plot(iris$Species, iris$Sepal.Length)



## -----------------------------------------------------------------------------
#| output: false
#| echo: false

library(tidyverse)


## -----------------------------------------------------------------------------
#| message: false
#| warning: false

ggplot() +
geom_boxplot(aes(iris$Sepal.Length, iris$Species)) +
coord_flip()


## -----------------------------------------------------------------------------

ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width))



## -----------------------------------------------------------------------------

ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width)) +
geom_point()



## -----------------------------------------------------------------------------
plot(iris$Sepal.Length, iris$Sepal.Width)


## -----------------------------------------------------------------------------

dates <- seq(as.Date("1969-01-01"), 
             by = "month", 
            length.out = length(UKDriverDeaths))
ukdriverdeaths_df <- data.frame(
  date = dates,
  deaths = as.numeric(UKDriverDeaths)
)

ggplot(ukdriverdeaths_df, aes(x = date, y = deaths)) +
  geom_line()


## -----------------------------------------------------------------------------
plot(UKDriverDeaths)


## -----------------------------------------------------------------------------
#| message: false
#| warning: false
#| echo: false


ggplot(iris, aes(x = Petal.Length, y = Petal.Width, col = Species)) + 
  geom_point() +
  geom_smooth(method = "lm", 
              se = FALSE, 
              aes(group = 1), 
              color = "black",
              linetype = "dashed") + 
  labs(title = "Iris Boxplot", x = "Species", y = "Sepal Length") +
  scale_fill_manual(values = c("setosa" = "#A4D3EE", "versicolor" = "#9ACD32", "virginica" = "#EE5C42")) +  
  scale_color_manual(values = c("setosa" = "#A4D3EE", "versicolor" = "#9ACD32", "virginica" = "#EE5C42")) +
  theme_classic() 
  


## -----------------------------------------------------------------------------
#| message: false
#| warning: false
#| echo: false

ggplot(iris, aes(x = Species, y = Sepal.Length)) +
  geom_boxplot(aes(fill = Species), width = 0.25) +  
  geom_jitter(aes(color = Species), width = 0.2, alpha = 0.5) + 
  labs(title = "Iris Boxplot", x = "Species", y = "Sepal Length") + 
  scale_fill_manual(values = c("setosa" = "#A4D3EE", "versicolor" = "#9ACD32", "virginica" = "#EE5C42")) +  
  scale_color_manual(values = c("setosa" = "#A4D3EE", "versicolor" = "#9ACD32", "virginica" = "#EE5C42")) +
  theme_classic() + 
  theme(plot.title = element_text(hjust = 0.5))

