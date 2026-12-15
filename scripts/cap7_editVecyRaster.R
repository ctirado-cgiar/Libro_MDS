## ----warning=FALSE------------------------------------------------------------
library(sf)
library(raster)


## -----------------------------------------------------------------------------
# Crear un punto en las coordenadas (x, y)
coordenadas =c(3.501251,-76.355102)

punto= st_point(coordenadas)
plot(punto, axes = TRUE)



## -----------------------------------------------------------------------------
# Crea un vector con coordenadas en x
Xs = c(3.501251, 3.498767, 3.505466, 3.499799, 3.504230 )
# Crea un vector con coordenadas en y
Ys = c(-76.355102,  -76.356593, -76.343899, -76.346217, -76.359751 )
# Pega Xs y Ys para crear una tabla de coordenadas
puntos = cbind(Xs,Ys)
# Crea el objeto Multipoint (MP) y visualiza
MP = st_multipoint(puntos)
plot(MP, axes = TRUE)



## -----------------------------------------------------------------------------
# Crea y cerrar las coordenadas en X
x = c(3.501251, 3.498767, 3.499799,3.504230,3.501251)
# Crea y cerrar las coordenadas en Y
y= c(-76.355102,  -76.356593, -76.346217,-76.359751,-76.355102)

# Crear un dataset con las coordenadas
c = cbind(x,y)
print(c)
class(c)
# IMPORTANTE: Se debe cerrar el polígono (último par de coord = primero)

# Crea el objeto Polygon. Un polygon es una forma simple cerrada
polygon <- st_polygon(list(c)) 
plot(polygon, axes= TRUE)



## -----------------------------------------------------------------------------

data = data.frame(Longitud= x, Latitud= y)
shapefile= st_as_sf(data, coords = c('Longitud','Latitud')) %>% st_set_crs(4326)
plot(shapefile, axes= TRUE)


## -----------------------------------------------------------------------------
datos= st_read("datos/cap07/horizontes.gpkg", quiet = TRUE)

vectorial= st_read("datos/cap07/Watersheds.gpkg", quiet = TRUE)
vectorial



## -----------------------------------------------------------------------------
#ejemplo= st_write(datos, "ruta/para/guardar/archivo.shp")


## -----------------------------------------------------------------------------
class(datos$ID_PER)

dato_integer= as.character(datos$ID_PER)
class(dato_integer)



## -----------------------------------------------------------------------------
convert= data.frame(lapply(datos, type.convert,as.is = TRUE))
class(convert$ID_PER)


## -----------------------------------------------------------------------------
crs_vectorial=st_crs(datos)
crs_vectorial


## -----------------------------------------------------------------------------
crs_vectorial=st_crs(vectorial)
crs_vectorial


## -----------------------------------------------------------------------------
crs_polygon=st_transform(vectorial, crs = st_crs(4326))
st_crs(crs_polygon)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
st_geometry(vectorial)


## ----warning= FALSE-----------------------------------------------------------


# Calcular la intersección entre los dos polígonos
interseccion = st_intersection(vectorial, datos)

# Visualizar los resultados
plot(st_geometry(vectorial), col = "gray")
plot(st_geometry(datos),add= TRUE, col = "red", pch= 20)
plot(st_geometry(interseccion), add= TRUE, col = "green", pch= 20) 


## ----warning= FALSE-----------------------------------------------------------
  
  
# Calcular la diferencia entre los polígonos
diferencia = st_difference(vectorial, datos)

# Visualizar los resultados
plot(st_geometry(diferencia), col = "red", main = "Diferencia entre polígonos")
plot(st_geometry(datos), add = TRUE, col = "blue")
plot(st_geometry(vectorial), add = TRUE, col = "green")


## -----------------------------------------------------------------------------
# Fusionar las geometrías
poligono_fusionado = st_union(vectorial)

# Visualizar los resultados
plot(poligono_fusionado, col = "lightblue", main = "Fusión de polígonos")

vectorial= poligono_fusionado


## -----------------------------------------------------------------------------
# Calcular el centroide del polígono
centroide = st_centroid(vectorial)

# Visualizar los resultados
plot(st_geometry(vectorial), col = "lightblue", main = "Centroide del polígono")
plot(centroide, pch = 16, col = "red", add = TRUE)


## -----------------------------------------------------------------------------

# Crear un buffer alrededor del punto
buffer = st_buffer(vectorial, dist = 1000)
vectorial = buffer
plot(vectorial)


## -----------------------------------------------------------------------------
# Calcular el área del polígono
area_poligono = st_area(vectorial)
area_ha= (area_poligono/10000)

# Mostrar el área del polígono
print(area_poligono)
print(paste(area_ha , "hectáreas"))


## -----------------------------------------------------------------------------
# Especifica la ruta al archivo Shapefile
datos_shape = as(st_read("datos/cap07/Watersheds.gpkg", quiet = TRUE), "Spatial")

# Crear un raster vacío
raster_resultante = raster()

# Definir la extensión del raster resultante basada en los límites del Shapefile
extent_raster = extent(datos_shape)

# Definir la resolución del raster resultante
resolucion = 30  # ajusta la resolución según sea necesario

# Establecer la extensión y la resolución del raster resultante
extent(raster_resultante) = extent_raster
res(raster_resultante) = resolucion

# Rasterizar el Shapefile
rasterizado = rasterize(datos_shape, raster_resultante)

plot(rasterizado)

