## ----warning=FALSE------------------------------------------------------------
#| output: false
#| echo: true

#Para el spline de profundidad se usa la librería mpspline2 (disponible en CRAN). Si no la tiene, instálela con:
#install.packages("mpspline2")


library(readxl)
library(sf)
library(dplyr)
library(ggplot2) 
library(readxl)
library(Hmisc)
library(tmap)
library(mpspline2)
library(readxl)
library(raster)
library(pastecs)




## -----------------------------------------------------------------------------
puntos_AOI= st_read("datos/cap12/puntos_final.gpkg", quiet = TRUE)
dataframe = as.data.frame(puntos_AOI)

dataset = read_excel("datos/cap12/datos_suelo_EC.xlsx")


## ----warning=FALSE------------------------------------------------------------
df= data.frame(dataset) %>% type.convert(na.strings = "NA", as.is = TRUE) 

#Se guarda el dataframe en formato RDS
saveRDS(df, "datos/cap12/datos_suelo_EC.rds")

df$PDIS %>% pastecs::stat.desc()



## -----------------------------------------------------------------------------

df= df[c('ID', 'CORX', 'CORY', 'ARENA', 'LIMO', 'ARCILLA', 'MO', 'CO', 'LIMSUP', 'LIMINF', 'PHAQ')] 

df= na.omit(df)



## -----------------------------------------------------------------------------
head(df)


## -----------------------------------------------------------------------------
skim_df = skimr::skim(df)
skim_df


## -----------------------------------------------------------------------------
# Conversión de unidades
df$DA = df$ARCILLA / 10
head(df)


## -----------------------------------------------------------------------------

# Crear nueva columna con el resultado de la multiplicación
Carbono = df$MO / df$CO

df$Carbono = Carbono

# Ver el dataframe resultante
head(df)

# Se guarda el dataframe limpio para poder continuar desde la exploración sin repetir la limpieza
saveRDS(df, "datos/cap12/datos_suelo_limpios.rds")


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
str(df)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
summary(df)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true
a= sd(df$MO)
a



## -----------------------------------------------------------------------------
stat.desc(df)


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

hist(df$MO )


## -----------------------------------------------------------------------------
#| output: true
#| echo: true

# Trazar un boxplot de los datos
boxplot(df$MO, main = "Boxplot", ylab = "Valores")



## -----------------------------------------------------------------------------
#library(SmartEDA)
#ExpReport(df,op_file='EDA_Ecuador.html')


## -----------------------------------------------------------------------------
#Se filtran los valores que están en profundidades menores a 30 para excluir los datos del proceso
df_lower_30 = df %>% group_by(ID) %>% summarise(LIMINF = max(LIMINF)) %>% filter(LIMINF < 29)
df = df[!(df$ID %in% df_lower_30$ID), ]

#Se definen las variables donde se encuentran los datos de interés y se define la profundidad estándar y la propiedad a obtener
lon = df$CORX
lat = df$CORY
id = df$ID
top = df$LIMSUP
bottom = df$LIMINF
stand_depth = c(0,30)
Propiedad = df$MO

#Se crea un dataset con el perfil: identificador, profundidad superior, profundidad inferior y propiedad
prof1 <- data.frame(id, top, bottom, Propiedad)

#Con esta función se realiza el spline de la propiedad definida previamente
Propiedad_spline <- mpspline(prof1, var_name = "Propiedad", lam = 0.1, d = stand_depth)

#Se guardan los datos obtenidos: identificador del perfil y valor estimado de 0 a 30 cm
datos <- data.frame(
  id = names(Propiedad_spline),
  X0.30.cm = vapply(Propiedad_spline, function(x) if (length(x$est_dcm)) unname(x$est_dcm[1]) else NA_real_, numeric(1))
)
head(datos)


## -----------------------------------------------------------------------------
#Se crea un dataframe con los datos obtenidos en el spline
datos= data.frame(lapply(datos, type.convert,as.is = TRUE))
#Se separan las coordenadas de cada punto, diferenciada por el ID
coord= df[,1:3] %>% unique(by = "ID")

# Se crea un nuevo vector de nombres 
nuevos_nombres = c("id", "lon", "lat")

# Luego se asignan los nuevos nombres al dataframe
names(coord) = nuevos_nombres

#Se unen los datos de MO para cada punto y se le agrega su coordenada mediante el ID
data_final=right_join(datos,coord, by= "id")


# Se crea un objeto shapefile a partir del dataframe
datos_spline_sf <- st_as_sf(data_final, coords = c("lon", "lat"), crs = 32717) #Se especifíca el sistema de referencia de coordenadas (CRS) según los datos

#Se cargan los datos del ráster y el buffer de las covariables
Buffer = st_read("datos/cap12/buffer_300m_rasterizado.gpkg", quiet = TRUE)


DEM = raster("datos/covariables/DEM.tif")

#Se grafican los valores del spline dentro del DEM 
tm_view("view")
tm_shape(DEM) +
  tm_raster() +
  tm_shape(datos_spline_sf) + 
  tm_dots("X0.30.cm", palette = "-RdYlBu") + 
tm_shape(Buffer) + 
  tm_borders(col = "red")

# Se guarda el objeto como un archivo shapefile
st_write(datos_spline_sf, "salidas/spline.gpkg", delete_layer = TRUE)


