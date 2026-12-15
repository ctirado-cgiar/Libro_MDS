## ----warning=FALSE------------------------------------------------------------
library(sf)
library(ggplot2)
library(raster)
library(readxl)
library(tmap)
library(plotly)


## ----warning=FALSE------------------------------------------------------------

#| output: false
#| echo: false
raster = raster("datos/cap09/coverage_zone.tif")
cuencas= st_read("datos/cap09/Watersheds.gpkg", quiet = TRUE)
puntos= st_read("datos/cap09/spline.gpkg", quiet = TRUE)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true
plot(cuencas)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
plot(st_geometry(cuencas, SHAPE_Area))


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
plot(raster)


## -----------------------------------------------------------------------------
#| output: false
#| echo: true
# Mapa base sencillo vector

ggplot(data = cuencas) +
  geom_sf()


## -----------------------------------------------------------------------------
#| output: false
#| echo: true
ggplot() +
  geom_sf(data = cuencas, fill = "lightblue", color = "black") +
  labs(title = "Visualización del Shapefile con ggplot2") +
  theme_minimal()



## ----warning=FALSE------------------------------------------------------------
#| output: false
#| echo: true


plot_ly(data = cuencas, 
        type = "scatter",
        colors = "Set1") %>%
  layout(title = "Visualización del Shapefile")




## ----warning=FALSE------------------------------------------------------------
#| output: true
#| echo: true
df = read_excel("datos/cap09/datos_suelo_EC.xlsx") #También puedes cargar el shape de horizontes y volverlo un dataframe
df= data.frame(lapply(df, type.convert,as.is = TRUE))


## -----------------------------------------------------------------------------
ggplot(df, aes(x = CORX, y = CORY)) +
  geom_point() +
  ggtitle("Muestreos de suelos - Ecuador")+
  xlab("Longitud") +
  ylab("Latitud")


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

tmap_data = raster
tm_shape(tmap_data) +
  tm_raster() +
  tm_layout(title = "Coberturas")



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

data("cuencas")  
tm_shape(cuencas) + tm_polygons()


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

tm_view("view")

tm_shape(raster) +
  tm_raster( palette = "Blues", title="Coverage") +
  tm_shape(puntos) + 
  tm_dots("X0_30_cm", palette = "Greens") + 
tm_shape(cuencas) + 
  tm_borders(col = "red")

