# Carga de bibliotecas
library(dplyr)
library(sf)

# Carga del dataset
df <- read.csv("samur_2025_enriquecido.csv", check.names = FALSE)

# Creación de un dataframe para realizar análisis a nivel de distrito,
# seleccionando las variables de cada distrito y dejando una única fila por distrito
df_distritos <- df %>%
  select(Distrito,
         poblacion_2025:hogares_mayores_solos_2024,
         num_activaciones:tasa_activaciones_10000) %>%
  distinct()

# Comprobación del número de distritos
nrow(df_distritos)


# H1. Correlación entre vulnerabilidad, envejecimiento y tasa de activaciones

df_distritos %>%
  select(tasa_activaciones_10000,
         vulnerabilidad_territorial_2024,
         `envejecimiento_%_2024`) %>%
  cor(method = "spearman")

# Se observan correlaciones débiles entre la tasa de activaciones
# y las variables de vulnerabilidad territorial y envejecimiento.


# H3. Cálculo del tiempo mediano de intervención por distrito
tiempos_distritos <- df %>%
  group_by(Distrito) %>%
  summarise(tiempo_mediano = median(tiempo_hasta_intervencion_min))

# Exportación del dataset para Flourish
write.csv(tiempos_distritos,
          "tiempos_distritos.csv",
          row.names = FALSE)

# Asignación de colores según el tiempo mediano de respuesta

colores <- cut(tiempos_distritos$tiempo_mediano,
               breaks = c(-Inf, 7, 8, 9, Inf),
               labels = c("#FDD9A2", "#F8B970",
                          "#E98B46", "#AD3B18"),
               right = FALSE)

# Código de colores por distrito para Flourish

# H3. Correlaciones de Pearson entre el tiempo mediano de respuesta
# y las características de los distritos

matriz_cor <- tiempos_distritos %>%
  select(where(is.numeric)) %>%
  cor(method = "pearson")

# Selección de las correlaciones con el tiempo mediano
correlaciones <- data.frame(
  variable = rownames(matriz_cor),
  correlacion = matriz_cor[, "tiempo_mediano"]
) %>%
  filter(variable != "tiempo_mediano") %>%
  arrange(desc(abs(correlacion)))

# Visualización de los resultados
print(correlaciones, row.names = FALSE)

# Exportación de las correlaciones para Flourish
write.csv(correlaciones,
          "correlaciones.csv",
          row.names = FALSE)



# Carga del archivo KML y adaptación de las coordenadas
distritos_geo <- st_read("distritos.kml")
distritos_geo <- st_transform(distritos_geo, 4326)
distritos_geo <- st_zm(distritos_geo)

# Extracción del nombre de cada distrito
distritos_geo$Distrito <- sub(
  "(?s).*?<td>DISTRI_MAY</td>.*?<td>([^<]+)</td>.*",
  "\\1",
  distritos_geo$Description,
  perl = TRUE
)
distritos_geo$Description <- NULL

# Conversión de los contornos en polígonos
distritos_geo <- st_cast(distritos_geo, "POLYGON")

# Exportación para Flourish
st_write(distritos_geo,
         "distritos.geojson",
         delete_layer = TRUE)
