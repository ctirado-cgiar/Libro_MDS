## -----------------------------------------------------------------------------
#| output: false
#| echo: false

library(raster)
library(sf)
# Especifica la ruta al archivo Shapefile
datos_shape = as(st_read("datos/cap08/Watersheds.gpkg", quiet = TRUE), "Spatial")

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



## -----------------------------------------------------------------------------
library(raster)


## -----------------------------------------------------------------------------
# Crear la matriz
m = matrix(c(3,4,55,7,34,5,5,73,24,3,6,2,5,7,3,2,35,5,43,5 ),ncol=4,nrow=5,byrow=TRUE)
plot(m)


## -----------------------------------------------------------------------------
r <- raster(m)
extent(r) <- extent(c(0,6,0,4))
class(r)
print(r)


## -----------------------------------------------------------------------------
plot(r)


## -----------------------------------------------------------------------------
# Guardar el raster reclasificado
#writeRaster(raster_reclasificado, "ruta/donde/guardar/raster_reclasificado.tif", format = "GTiff")


## -----------------------------------------------------------------------------
#| output: false
#| echo: true
raster = raster("datos/cap08/Coverage.tif")


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
plot(raster)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

raster_zona= raster("datos/cap08/coverage_zone.tif")
crs (raster_zona)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true
raster_proj = projectRaster(raster_zona, crs = "+proj=utm +zone=17 +south +datum=WGS84 +units=m +no_defs ")
raster_zona = raster_proj
crs(raster_zona)


## -----------------------------------------------------------------------------


#| output: true
#| echo: true
res(raster_zona)

# Cambiar la resolución del raster
raster_nueva_resolucion = aggregate(raster_zona, fact = 10)
res(raster_nueva_resolucion)

# Cambiar la resolución del raster
raster_nuevo = disaggregate(raster_zona, fact = 10)
res(raster_nuevo)


## -----------------------------------------------------------------------------

DEM= raster("datos/cap08/DEM_Cont.tif")
# Fusionar los raster
raster_fusionado = merge(rasterizado, DEM) #Recuerda que rasterizado es el shape que se convirtió en ráster

# Mostrar el resultado
plot(raster_fusionado)



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

# Definir las reglas de reclasificación
reglas = c(-Inf, 15, 1,
            15, 30, 2,
            30, Inf, 3)

# Reclasificar el raster
raster_reclasificado = reclassify(rasterizado, reglas)
plot(raster_reclasificado)
                               



## -----------------------------------------------------------------------------
#| output: true
#| echo: true

cropped_raster = crop(raster_zona,rasterizado)
plot(cropped_raster)


## -----------------------------------------------------------------------------
# Cargar el raster de elevación (puedes usar cualquier raster)
poligono_interes = read_sf("datos/cap08/Watersheds.gpkg")


# Aplicar la función mask para extraer los valores de elevación dentro del polígono de interés
raster_recortado = mask(raster_zona, poligono_interes)

# Verificar el raster resultante
plot(raster_recortado)

# Guardar el raster recortado en un archivo
writeRaster(raster_recortado, filename = "salidas/recorte.tif", format = "GTiff", overwrite = TRUE)



## -----------------------------------------------------------------------------
# Calcular el número de celdas en el raster
numero_de_celdas = ncell(raster_zona)

# Imprimir el número de celdas
print(numero_de_celdas)


## -----------------------------------------------------------------------------
# Obtener la extensión del raster
extension = extent(raster_zona)

# Mostrar la extensión
print(extension)


## -----------------------------------------------------------------------------
valores = values(raster_zona)

# Mostrar los valores
head(valores)


## -----------------------------------------------------------------------------
copia_este_link_en_el_navegador= "https://github.com/ctirado-cgiar/Libro_MDS/tree/main/datos/cap08/ejercicio"

