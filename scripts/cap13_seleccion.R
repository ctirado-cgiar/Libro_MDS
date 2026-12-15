## -----------------------------------------------------------------------------
library(sf)
library(raster)
library(tmap)
library(knitr)
library(car)
library(VSURF)
library(corrplot)


## -----------------------------------------------------------------------------
#| output: false
#| echo: false
#| warning: false
puntos=st_read("datos/cap13/spline.gpkg", quiet = TRUE)


## -----------------------------------------------------------------------------
lista_raster= list.files(path = "datos/covariables", pattern = ".tif", full.names = TRUE)
raster_stack= stack(lista_raster)
plot(raster_stack)


## -----------------------------------------------------------------------------
#Se visualizan los datos del spline sobre una de los elementos del stack 
tm_view("view")
tm_shape(raster_stack[["Slope"]]) +
  tm_raster(palette = "Greens") +
tm_shape(puntos) +
  tm_dots("X0_30_cm", size= 0.2)
  
#Se extraen los valores de todas las covariables para cada punto calculado en el spline
final= raster::extract(raster_stack, puntos)
final %>% head()


## -----------------------------------------------------------------------------
#Se crea un set de datos con los valores extraídos (covariables) y la materia orgánica que se obtuvo en el spline (variable respuesta)
data_sf = cbind(puntos,final)
plot(data_sf)


## -----------------------------------------------------------------------------
#Se convierten los datos a dataframe
df_sh= data.frame(data_sf)
# Calcular la correlación de Pearson
cor_pearson = cor(df_sh[, 2:26], method = "pearson")
cor_pearson %>%  kable(position= "center", full_width= TRUE) #Estas modificaciones son para mejorar la visualización de los datos


## -----------------------------------------------------------------------------
#Se obtiene el coeficiente de correlación de Spearman
cor_spearman = cor(df_sh[, 2:26], method = "spearman")
cor_spearman %>% kable(position= "center", full_width= TRUE) #Estas modificaciones son para mejorar la visualización de los datos


## ----warning= FALSE-----------------------------------------------------------
corrplot(cor_pearson[1:10,1:10], method="square", type="upper", addCoef.col="black", number.cex = 0.8)


## -----------------------------------------------------------------------------
# Calcular el VIF para todas las variables predictoras
vif_result = vif(lm(data = df_sh, X0_30_cm ~ Age + Annual_Prec + Landforms + BSI + Coverage + DEM + EVPTP_Zone + Litology +   Mean_Temp_cold_q + Mean_Temp + Mean_Temp_dry_q + Mean_Temp_wam_q + Mean_Temp_wet_q + MSI + NDVI + Prec_cold_q + Prec_dry_q +  Prec_warm_q + Prec_wet + Radiation + SAGA_Wetness_Index + Slope + Soils + TPI_Cont))
vif_result %>% sort(decreasing = TRUE) %>% kable()




## -----------------------------------------------------------------------------
vif_result = vif(lm(data = df_sh, X0_30_cm ~ Age + Annual_Prec + Landforms + BSI + Coverage + DEM + EVPTP_Zone + Litology -   Mean_Temp_cold_q - Mean_Temp + Mean_Temp_dry_q + Mean_Temp_wam_q - Mean_Temp_wet_q + MSI + NDVI + Prec_cold_q + Prec_dry_q +  Prec_warm_q + Prec_wet + Radiation + SAGA_Wetness_Index + Slope + Soils + TPI_Cont))
vif_result %>% sort(decreasing = TRUE) %>% kable()


vif_result = vif(lm(data = df_sh, X0_30_cm ~ Age - Annual_Prec + Landforms + BSI + Coverage + DEM + EVPTP_Zone + Litology -   Mean_Temp_cold_q - Mean_Temp - Mean_Temp_dry_q - Mean_Temp_wam_q - Mean_Temp_wet_q + MSI + NDVI + Prec_cold_q + Prec_dry_q +  Prec_warm_q - Prec_wet + Radiation + SAGA_Wetness_Index + Slope + Soils + TPI_Cont))
vif_result %>% sort(decreasing = TRUE) %>% kable()


vif_result = vif(lm(data = df_sh, X0_30_cm ~ Age + Annual_Prec + Landforms - BSI + Coverage + DEM + EVPTP_Zone + Litology - Mean_Temp_cold_q - Mean_Temp - Mean_Temp_dry_q - Mean_Temp_wam_q - Mean_Temp_wet_q + MSI + NDVI - Prec_cold_q - Prec_dry_q -  Prec_warm_q - Prec_wet + Radiation + SAGA_Wetness_Index + Slope + Soils + TPI_Cont))
vif_result %>% sort(decreasing = TRUE) %>% kable()





## -----------------------------------------------------------------------------
data_VIF= data.frame(df_sh["X0_30_cm"],df_sh[names(vif_result)])


## -----------------------------------------------------------------------------


y = df_sh$X0_30_cm
x = df_sh[3:26]
  
# Ejecutar VSurF con el método "forward"
set.seed(2024)
vsurf_resultado <-  VSURF::VSURF(y = y, x = x, method = "forward")
# Imprimir el resumen de VSurF
summary(vsurf_resultado)
# Visualizar la importancia de las variables
plot(vsurf_resultado)

vsurf_resultado$varselect.thres
a=df_sh[vsurf_resultado$varselect.thres]
a %>% kable()

vsurf_resultado$varselect.interp
b=df_sh[vsurf_resultado$varselect.interp]
b %>% kable()


vsurf_resultado$varselect.pred
c=df_sh[vsurf_resultado$varselect.pred]
c %>% kable()

#Se guarda el dataset que el método VSURF recomendado
data_VSURF=  data.frame(df_sh["X0_30_cm"], b)
data_VSURF %>% kable()


