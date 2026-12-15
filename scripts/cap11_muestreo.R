## -----------------------------------------------------------------------------
#| output: true
#| echo: false
library(lhs)
library(ggplot2)
library(gridExtra)

# Define el número de muestras y de variables
n_samples <- 10  # Número total de muestras
n_vars <- 2       # Número de variables

# Genera un diseño de hipercubo latino
lhs_design <- randomLHS(n = n_samples, k = n_vars)

# Genera muestreo aleatorio
random_samples <- matrix(runif(n_samples * n_vars), nrow = n_samples, ncol = n_vars)

# Combina los datos en un dataframe para ggplot2
lhs_df <- data.frame(X1 = lhs_design[,1], X2 = lhs_design[,2])
random_df <- data.frame(X1 = random_samples[,1], X2 = random_samples[,2])

# Genera la grilla
grid_density <- 3.5  # Densidad de la grilla
grid_values <- seq(0, 1, length.out = grid_density)
grid_points <- expand.grid(grid_values, grid_values)
colnames(grid_points) <- c("X1", "X2")
grid_df <- data.frame(grid_points)

# Crea los gráficos con ggplot2

# Gráfico de muestreo hipercubo latino
plot2 <- ggplot(lhs_df, aes(x = X1, y = X2)) +
  geom_point(color = "navy") +
  labs(title = "Muestreo hipercubo latino", x = "", y = "") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))

# Gráfico de muestreo aleatorio
plot3 <- ggplot(random_df, aes(x = X1, y = X2)) +
  geom_point(color = "sienna") +
  labs(title = "Muestreo aleatorio", x = "", y = "") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))

# Gráfico de muestreo en grilla
plot4 <- ggplot(grid_df, aes(x = X1, y = X2)) +
  geom_point(color = "black", fill = "black", shape = 21) +
  labs(title = "Muestreo en grilla", x = "", y = "") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))

# Colocar los gráficos en una cuadrícula de 2 filas y 2 columnas
grid.arrange(plot2, plot3, plot4,  ncol = 2, nrow = 2)



## ----warning=FALSE------------------------------------------------------------
library(sf)
library(raster)
library(clhs)


## -----------------------------------------------------------------------------

lista_raster= list.files(path = "datos/covariables", pattern = ".tif", full.names = TRUE)



## -----------------------------------------------------------------------------

stack = stack(lista_raster)
stack= stack[[c("DEM","Annual_Prec")]]

plot(stack)


## -----------------------------------------------------------------------------
s = rasterToPoints(stack, spatial=TRUE)


## -----------------------------------------------------------------------------
s_clhs = clhs(s, size = 20, progress = FALSE, iter = 5000, simple = FALSE, use.coords = TRUE)


## -----------------------------------------------------------------------------

plot(s_clhs, mode=c("obj", "box"))


## -----------------------------------------------------------------------------
subset_idx <- s_clhs$index_samples


## ----warning= FALSE-----------------------------------------------------------

par(mar = c(1,1,1,1))
plot(stack$DEM, axes=FALSE)
points(s[subset_idx, ], bg = 'red', pch=21)

f = cbind(data.frame(A = s_clhs$sampled_data$DEM, B = s_clhs$sampled_data$Annual_Prec))


# Gráfico de muestreo hipercubo latino
plot2 <- ggplot(f , aes(x = A, y = B)) +
  geom_point(color = "navy") +
  labs(title = "Muestreo hipercubo latino", x = "", y = "") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) 
plot2

