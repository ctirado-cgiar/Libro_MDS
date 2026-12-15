## ----warning=FALSE------------------------------------------------------------
library(sf)
library(raster)
library(stars)
library(tmap)
library(rsi)
library(terra)
library(raster)
library(sf)
library(elevatr)
library(dplyr)
library(remotes)


## ----attr.warning=FALSE-------------------------------------------------------
raster_DEM = raster("datos/cap10/DEM_Cont.tif")
buffer = st_read("datos/cap10/buffer_300m_rasterizado.gpkg", quiet = TRUE)


## ----attr.warning=FALSE-------------------------------------------------------
plot(raster_DEM)  #DEM un poco más grande, se rasteriza del dem para saber que es lo máximo que rasteriza
plot(buffer, add= TRUE, col= NA, border= "red")


## ----attr.warning=FALSE-------------------------------------------------------
raster_DEM_crop= crop(raster_DEM, buffer)

tmap_mode("view")
## tmap mode set to plotting
tm_shape(raster_DEM_crop) +
    tm_raster(("DEM_Cont"), palette = terrain.colors(10)) +
tm_shape(buffer) +
    tm_borders("red", lwd = .5) +
tm_legend(show = FALSE)

raster_referencia= mask(raster_DEM_crop, buffer)
tmap_mode("view")
## tmap mode set to plotting
tm_shape(raster_referencia) +
    tm_raster(("DEM_Cont"), palette = terrain.colors(10)) +
tm_shape(buffer) +
    tm_borders("red", lwd = .5) +
tm_legend(show = FALSE)



writeRaster(raster_referencia, "salidas/DEM.tif", overwrite = TRUE)


## ----attr.warning=FALSE-------------------------------------------------------
resample= reclassify(raster_referencia, c(-Inf,Inf, 1))


buffer_rast= stars::st_as_stars(resample) 

buffer_final= st_as_sf(buffer_rast, merge = TRUE)
plot(buffer_final)  #con este se recorta los demás  

buffer_final



## -----------------------------------------------------------------------------
# Cargar el raster original y el raster de referencia
raster_original <- raster("datos/cap10/originales/Coverage_Cat.tif")

raster_referencia %>% plot()
raster_original  %>% plot()

crs(raster_original)


## -----------------------------------------------------------------------------
# Cambiar el CRS del raster original al CRS del raster de referencia
raster_proyectado= projectRaster(raster_original, crs = projection(raster_referencia),res = res(raster_referencia), method = "ngb" )

raster_proyectado
plot(raster_proyectado)


## -----------------------------------------------------------------------------
raster_final= raster_proyectado %>% crop(raster_referencia) %>% mask(buffer_final)
extent(raster_final) <- extent(raster_referencia)


tmap_mode("view")
## tmap mode set to plotting
tm_shape(raster_final) +
    tm_raster(("Coverage_Cat"), palette = terrain.colors(10)) +
tm_shape(buffer) +
    tm_borders("red", lwd = .5) +
tm_legend(show = FALSE)



## -----------------------------------------------------------------------------
# Guardar el raster transformado en un nuevo archivo
writeRaster(raster_final, filename = "salidas/Coverage.tif",format = "GTiff", overwrite = TRUE)



## ----attr.warning=FALSE-------------------------------------------------------
datos_shape = st_read("datos/cap10/originales/Geology_Cat.gpkg", quiet = TRUE)
st_crs(datos_shape) = 32717


## ----attr.warning=FALSE-------------------------------------------------------
# Crear un raster vacío
raster_resultante = raster()

# Definir la extensión del raster  
extent_raster = extent(raster_referencia)

# Definir la resolución del raster
resolucion = res(raster_referencia)# ajusta la resolución según sea necesario

# Establecer la extensión y la resolución del raster resultante
extent(raster_resultante) = extent_raster
res(raster_resultante) = resolucion


## ----attr.warning=FALSE-------------------------------------------------------
f = datos_shape[,5] 
f$LITOLOGI_1 = datos_shape[,5]$LITOLOGI_1 %>% factor() %>% as.numeric()


## ----attr.warning=FALSE-------------------------------------------------------
# Rasterizar el Shapefile
rasterizado = rasterize(st_zm(f),raster_referencia, field = "LITOLOGI_1")
plot(rasterizado)


## ----attr.warning=FALSE-------------------------------------------------------
raster_mask= crop(rasterizado, buffer_final) %>% mask(buffer_final)
plot(raster_mask)
plot(buffer_final, add= TRUE, col= NA, border= "red")


## ----attr.warning=FALSE-------------------------------------------------------
writeRaster(raster_mask, filename = "salidas/Litology.tif",format = "GTiff", overwrite = TRUE)


## -----------------------------------------------------------------------------
DEM = raster("datos/cap10/originales/DEM_Cont.tif")


## -----------------------------------------------------------------------------
# Calcular la pendiente del DEM
slope = terrain(DEM, opt = "slope")

# Mostrar el resultado
plot(slope)


## -----------------------------------------------------------------------------
slope_final= crop(slope, buffer_final) %>% mask(buffer_final)
plot(slope_final)



## -----------------------------------------------------------------------------
writeRaster(slope_final, filename = "salidas/Slope.tif",format = "GTiff", overwrite = TRUE)


## ----attr.warning=FALSE-------------------------------------------------------


# 1. Leer AOI
AOI <- st_read("datos/cap10/Watersheds.gpkg", quiet = TRUE)

# 2. Confirmar que realmente es sf
print(class(AOI))

# 3. Seleccionar la cuenca deseada (fila 2) 
AOI <- AOI[2, ]        # Seleccion directa
AOI <- st_make_valid(AOI)   # Por si hay geometrías corruptas

# --- 4. Plot de la cuenca seleccionada ---
plot(AOI["AREA_KM2"])



## ----attr.warning=FALSE-------------------------------------------------------
puntos <- st_read("datos/cap10/horizontes.gpkg", quiet = TRUE)

# Asegurar CRS
if (is.na(st_crs(puntos))) {
  stop("El shapefile puntos no tiene CRS asignado.")
}

# Transformar si es necesario
if (st_crs(puntos) != st_crs(AOI)) {
  puntos <- st_transform(puntos, st_crs(AOI))
}

# Reparar geometría
puntos <- st_make_valid(puntos)

plot(puntos)

# --- 4. Recortar y cortar ---
# st_crop falla cuando AOI tiene bounding box NA → make_valid lo corrige
puntos_crop <- suppressWarnings(st_crop(puntos, AOI))

# Intersección final
puntos_AOI <- st_intersection(puntos_crop, AOI)

plot(puntos_AOI, col = "red", pch = 16)





## -----------------------------------------------------------------------------

dem <- get_elev_raster(AOI, prj = projection(AOI), z = 12, clip = "locations")
plot(dem)
hist(values(dem), main = "Distribución de elevaciones")
# Guardar el DEM
writeRaster(dem, "salidas/dem_ecuador.tif", overwrite=TRUE)
dem = rast("salidas/dem_ecuador.tif")


## -----------------------------------------------------------------------------
S1 <- get_sentinel1_imagery(
  AOI[1],                      # Polígono del área de estudio
  start_date = "2022-08-01",   # Fecha inicial
  end_date = "2022-08-30",     # Fecha final
  collection = "sentinel-1-grd", # Colección de datos SAR (GRD)
  output_filename = "datos/cap10/S1_ecuador.tif",
  overwrite = TRUE# Nombre del archivo de salida
)

# Cargar la imagen descargada como raster
S1 <- rast("datos/cap10/S1_ecuador.tif")
plot(S1)  # Visualizar la imagen Sentinel-1


## -----------------------------------------------------------------------------
available_indices <- filter_bands(
  bands = names(terra::rast(S1))
)


## -----------------------------------------------------------------------------
indices_S1 <- calculate_indices(
  rj <- stack(S1),            # Convierte el raster a stack (necesario para la función)
  available_indices,          # Índices compatibles con las bandas disponibles
  output_filename = "salidas/indices_S1.tif",  # Guardar el resultado como archivo
  overwrite = TRUE
)

# Cargar nuevamente los índices calculados
indices_S1 <- rast("salidas/indices_S1.tif")
plot(indices_S1)  # Visualizar los índices espectrales generados




## -----------------------------------------------------------------------------
L <- get_landsat_imagery(
  AOI[1],                      # Polígono del área de estudio
  start_date = "2022-07-01",   # Fecha inicial
  end_date = "2022-10-30",     # Fecha final
  composite_function = "median",   # Crear un compuesto temporal usando la mediana
  output_filename = "datos/cap10/landsat_ecuador.tif" # Nombre del archivo de salida
  
)

# Cargar el archivo Landsat descargado
L <- rast("datos/cap10/landsat_ecuador.tif")
plot(L)  # Visualizar el raster multibanda


## -----------------------------------------------------------------------------
plotRGB(
  L,
  r = 4, g = 3, b = 2,         # Bandas Rojo, Verde y Azul
  stretch = "hist"             # Ajuste de histograma para mejorar contraste
)


## -----------------------------------------------------------------------------
available_indices <- filter_bands(
  bands = names(stack(L))
)


## -----------------------------------------------------------------------------
indices_L <- calculate_indices(
  rj <- stack(L),              # Convertir a raster stack para la función
  available_indices,           # Índices posibles según las bandas presentes
  output_filename = "salidas/indices_L.tif",  # Guardar el resultado
  overwrite = TRUE
)

# Cargar los índices calculados
indices_L <- rast("salidas/indices_L.tif")
plot(indices_L)  # Visualizar los índices espectrales generados


## -----------------------------------------------------------------------------
#lista_raster= list.files(path = "datos/covariables", pattern = ".tif", full.names = TRUE)
#stack= stack(lista_raster)
#plot(stack)

