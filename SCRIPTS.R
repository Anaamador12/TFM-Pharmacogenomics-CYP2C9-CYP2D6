
#Se importa el archivo.
setwd("C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R")
install.packages("readxl")   # solo la primera vez
library(readxl)

#CYP2C9 MAF >1%  ##################################################################################################3
# Cargar paquetes
library(dplyr)
library(readxl)
# Importar Excel
datos <- read_excel("CYP2C9_COMUNES.xlsx")

# Ver nombres y estructura
names(datos)
str(datos)

# Convertir columnas numéricas que R ha leído como texto
datos <- datos %>%
  mutate(
    `Frecuencia global (gnomAD)` = as.numeric(`Frecuencia global (gnomAD)`),
    `AF máxima` = as.numeric(`AF máxima`),
    `AF mínima` = as.numeric(`AF mínima`)
  )

# Comprobar que ahora son numéricas
str(datos)

# Estadística descriptiva de la frecuencia global
resumen_global <- datos %>%
  summarise(
    n = n(),
    media = mean(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    mediana = median(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    minimo = min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    maximo = max(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    rango = max(`Frecuencia global (gnomAD)`, na.rm = TRUE) -
      min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    varianza = var(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    desviacion_estandar = sd(`Frecuencia global (gnomAD)`, na.rm = TRUE)
  )

resumen_global


#CYP2D6 MAF >1% ########################################################################################################
# Cargar paquetes
library(dplyr)
library(readxl)
# Importar Excel
datos <- read_excel("CYP2D6_COMUNES.xlsx")

# Ver nombres y estructura
names(datos)
str(datos)

# Convertir columnas numéricas que R ha leído como texto
datos <- datos %>%
  mutate(
    `Frecuencia global (gnomAD)` = as.numeric(`Frecuencia global (gnomAD)`),
    `AF máxima` = as.numeric(`AF máxima`),
    `AF mínima` = as.numeric(`AF mínima`)
  )

# Comprobar que ahora son numéricas
str(datos)

# Estadística descriptiva de la frecuencia global
resumen_global <- datos %>%
  summarise(
    n = n(),
    media = mean(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    mediana = median(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    minimo = min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    maximo = max(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    rango = max(`Frecuencia global (gnomAD)`, na.rm = TRUE) -
      min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    varianza = var(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    desviacion_estandar = sd(`Frecuencia global (gnomAD)`, na.rm = TRUE)
  )

resumen_global

#CYP2D6 MAF <1% ###########################################################################################################################3
# Cargar paquetes
library(dplyr)
library(readxl)
# Importar Excel
datos <- read_excel("CYP2D6_RARAS.xlsx")

# Ver nombres y estructura
names(datos)
str(datos)

# Convertir columnas numéricas que R ha leído como texto
datos <- datos %>%
  mutate(
    `Frecuencia global (gnomAD)` = as.numeric(`Frecuencia global (gnomAD)`),
    `AF máxima` = as.numeric(`AF máxima`),
    `AF mínima` = as.numeric(`AF mínima`)
  )

# Comprobar que ahora son numéricas
str(datos)

# Estadística descriptiva de la frecuencia global
resumen_global <- datos %>%
  summarise(
    n = n(),
    media = mean(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    mediana = median(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    minimo = min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    maximo = max(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    rango = max(`Frecuencia global (gnomAD)`, na.rm = TRUE) -
      min(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    varianza = var(`Frecuencia global (gnomAD)`, na.rm = TRUE),
    desviacion_estandar = sd(`Frecuencia global (gnomAD)`, na.rm = TRUE)
  )

resumen_global

#6.2 
# Cargar paquetes
library(readxl)
library(dplyr)
library(purrr)

# Carpeta donde están los Excel
ruta <- "C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R/CYP2C9_limpio"

# Listar todos los archivos Excel
archivos <- list.files(
  path = ruta,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

# Función para analizar cada variante
analizar_variante <- function(archivo){
  
  # Leer Excel
  datos <- read_excel(archivo)
  
  # Eliminar fila Total
  datos <- datos %>%
    filter(`Genetic Ancestry Group` != "Total")
  
  # Convertir AF a numérica
  datos <- datos %>%
    mutate(`Allele Frequency` = as.numeric(`Allele Frequency`))
  
  # Obtener nombre de la variante desde el archivo
  variante <- tools::file_path_sans_ext(basename(archivo))
  
  # Calcular estadísticos
  datos %>%
    summarise(
      Variante = variante,
      Frecuencia_global = mean(`Allele Frequency`, na.rm = TRUE),
      AF_maxima = max(`Allele Frequency`, na.rm = TRUE),
      AF_minima = min(`Allele Frequency`, na.rm = TRUE),
      Rango_AF = AF_maxima - AF_minima,
      Mediana_AF = median(`Allele Frequency`, na.rm = TRUE),
      Desviacion_estandar_AF = sd(`Allele Frequency`, na.rm = TRUE)
    )
}

# Aplicar a todos los archivos
resumen_CYP2C9 <- map_dfr(archivos, analizar_variante)

# Mostrar tabla completa
print(resumen_CYP2C9, width = Inf)

#CYP2D6
# Cargar paquetes
library(readxl)
library(dplyr)
library(purrr)

# Carpeta donde están los Excel de CYP2D6
ruta <- "C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R/CYP2D6_limpio"

# Listar todos los archivos Excel
archivos <- list.files(
  path = ruta,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

# Función para analizar cada variante
analizar_variante <- function(archivo){
  
  # Leer Excel
  datos <- read_excel(archivo)
  
  # Eliminar fila Total
  datos <- datos %>%
    filter(`Genetic Ancestry Group` != "Total")
  
  # Convertir AF a numérica
  datos <- datos %>%
    mutate(`Allele Frequency` = as.numeric(`Allele Frequency`))
  
  # Obtener nombre de la variante desde el archivo
  variante <- tools::file_path_sans_ext(basename(archivo))
  
  # Calcular estadísticos
  datos %>%
    summarise(
      Variante = variante,
      Frecuencia_global = mean(`Allele Frequency`, na.rm = TRUE),
      AF_maxima = max(`Allele Frequency`, na.rm = TRUE),
      AF_minima = min(`Allele Frequency`, na.rm = TRUE),
      Rango_AF = AF_maxima - AF_minima,
      Mediana_AF = median(`Allele Frequency`, na.rm = TRUE),
      Desviacion_estandar_AF = sd(`Allele Frequency`, na.rm = TRUE)
    )
}

# Aplicar a todos los archivos
resumen_CYP2D6 <- map_dfr(archivos, analizar_variante)

# Mostrar tabla completa
print(resumen_CYP2D6, n = Inf, width = Inf)

#7.4 
# 7.4.1 Heatmap CYP2C9
# =====================================================
# HEATMAP CYP2C9
# =====================================================
library(readxl)
library(dplyr)
library(ggplot2)

# Directorio de trabajo
setwd("C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R")

# Leer Excel
datos_heatmap_CYP2C9 <- read_excel(
  "CYP2C9_heatmap_datos (1).xlsx",
  sheet = "Datos_CYP2C9"
)

# Eliminar filas que no representan poblaciones
datos_heatmap_CYP2C9 <- datos_heatmap_CYP2C9 %>%
  filter(
    !`Genetic Ancestry Group` %in%
      c("XX", "XY", "Total")
  )

# Convertir frecuencia a porcentaje
datos_heatmap_CYP2C9 <- datos_heatmap_CYP2C9 %>%
  mutate(
    `Allele Frequency` = as.numeric(`Allele Frequency`),
    Frecuencia_porcentaje = `Allele Frequency` * 100
  )

# Orden de las variantes
datos_heatmap_CYP2C9$Variante <- factor(
  datos_heatmap_CYP2C9$Variante,
  levels = c(
    "rs1799853",
    "rs1057910",
    "rs7900194",
    "rs28371685"
  )
)

# Crear heatmap
heatmap_CYP2C9 <- ggplot(
  datos_heatmap_CYP2C9,
  aes(
    x = `Genetic Ancestry Group`,
    y = Variante,
    fill = Frecuencia_porcentaje
  )
) +
  
  geom_tile(
    colour = "white",
    linewidth = 0.5
  ) +
  
  geom_text(
    aes(label = round(Frecuencia_porcentaje, 2)),
    size = 3
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#1A9850",   # verde
      "#FEE08B",   # amarillo
      "#D73027"    # rojo
    ),
    name = "Frecuencia (%)"
  ) +
  
  labs(
    title = "Distribución poblacional de variantes en CYP2C9",
    x = "Grupo poblacional",
    y = "Variante"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      hjust = 0.5
    ),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 10
    ),
    
    axis.text.y = element_text(
      face = "bold",
      size = 11
    ),
    
    axis.title = element_text(
      face = "bold",
      size = 12
    ),
    
    legend.title = element_text(
      face = "bold"
    )
  )

# Mostrar gráfico
heatmap_CYP2C9

# =====================================================
# HEATMAP CYP2D6
# =====================================================

library(readxl)
library(dplyr)
library(purrr)
library(ggplot2)

# Carpeta con los Excel individuales
ruta <- "C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R/CYP2D6_excels_individuales"

# Listar Excel
archivos <- list.files(
  path = ruta,
  pattern = "\\.xlsx$",
  full.names = TRUE
)

# Función para leer cada variante
leer_variante <- function(archivo){
  
  datos <- read_excel(archivo, skip = 2)
  
  variante <- tools::file_path_sans_ext(
    basename(archivo)
  )
  
  datos %>%
    filter(
      !`Genetic Ancestry Group` %in%
        c("XX", "XY", "Total")
    ) %>%
    mutate(
      Variante = variante,
      `Allele Frequency` = as.numeric(`Allele Frequency`),
      Frecuencia_porcentaje = `Allele Frequency` * 100
    )
}

# Unir todos los Excel
datos_heatmap_CYP2D6 <- map_dfr(
  archivos,
  leer_variante
)

# Orden de variantes
datos_heatmap_CYP2D6$Variante <- factor(
  datos_heatmap_CYP2D6$Variante,
  levels = c(
    "rs769258",
    "rs28371703",
    "rs28371704",
    "rs28371706",
    "rs5030656",
    "rs28371722",
    "rs28371729",
    "rs35742686",
    "rs375413467"
  )
)

# Crear heatmap
heatmap_CYP2D6 <- ggplot(
  datos_heatmap_CYP2D6,
  aes(
    x = `Genetic Ancestry Group`,
    y = Variante,
    fill = Frecuencia_porcentaje
  )
) +
  geom_tile(
    colour = "white",
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = round(Frecuencia_porcentaje, 2)),
    size = 2.7
  ) +
  scale_fill_gradientn(
    colours = c(
      "#1A9850",
      "#FEE08B",
      "#D73027"
    ),
    name = "Frecuencia (%)"
  ) +
  labs(
    title = "Distribución poblacional de variantes en CYP2D6",
    x = "Grupo poblacional",
    y = "Variante"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      hjust = 0.5
    ),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 9
    ),
    axis.text.y = element_text(
      face = "bold",
      size = 10
    ),
    axis.title = element_text(
      face = "bold"
    ),
    legend.title = element_text(
      face = "bold"
    )
  )

# Mostrar gráfico
heatmap_CYP2D6

# =====================================================
# 7.4.2 SCATTER PLOT AlphaMissense vs CADD
# CYP2C9
# =====================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(ggrepel)

setwd("C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R")

datos_742 <- read_excel("CYP2C9_predictores_corregido.xlsx")

datos_742 <- datos_742 %>%
  mutate(
    cadd = as.numeric(cadd),
    revel = as.numeric(revel),
    polyphen = as.numeric(polyphen),
    sift = as.numeric(sift),
    alpha_missense = as.numeric(alpha_missense)
  )

datos_742 <- datos_742 %>%
  filter(
    !is.na(cadd),
    !is.na(alpha_missense)
  )

datos_742 <- datos_742 %>%
  mutate(
    impacto = case_when(
      alpha_missense >= 0.564 & cadd >= 20 ~ "Alto impacto global y estructural",
      alpha_missense >= 0.564 & cadd < 20 ~ "Alto impacto estructural",
      alpha_missense < 0.564 & cadd >= 20 ~ "Alto impacto global",
      TRUE ~ "Bajo/moderado impacto"
    ),
    etiqueta = paste(rs_id, cambio, sep = "\n")
  )

scatter_742 <- ggplot(
  datos_742,
  aes(
    x = cadd,
    y = alpha_missense,
    color = impacto,
    label = etiqueta
  )
) +
  geom_point(size = 4, alpha = 0.85) +
  geom_text_repel(
    size = 3.8,
    fontface = "bold",
    box.padding = 0.5,
    point.padding = 0.4,
    max.overlaps = 30
  ) +
  geom_hline(yintercept = 0.564, linetype = "dashed") +
  geom_vline(xintercept = 20, linetype = "dashed") +
  labs(
    title = "Predicción funcional de variantes en CYP2C9",
    subtitle = "Comparación entre CADD y AlphaMissense",
    x = "CADD score",
    y = "AlphaMissense score",
    color = "Clasificación"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.title = element_text(face = "bold")
  )

scatter_742

# =====================================================
# 7.4.2 SCATTER PLOT AlphaMissense vs CADD
# CYP2D6
# =====================================================
library(readxl)
library(dplyr)
library(ggplot2)
library(ggrepel)

setwd("C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R")

datos_CYP2D6 <- read_excel("CYP2D6.xlsx")

# Convertir columnas numéricas
datos_CYP2D6 <- datos_CYP2D6 %>%
  mutate(
    CADD = as.numeric(CADD),
    REVEL = as.numeric(REVEL),
    PolyPhen = as.numeric(PolyPhen),
    SIFT = as.numeric(SIFT),
    AlphaMissense = as.numeric(AlphaMissense)
  )

# Eliminar filas con datos faltantes
datos_CYP2D6 <- datos_CYP2D6 %>%
  filter(
    !is.na(CADD),
    !is.na(AlphaMissense)
  )

# Clasificación
datos_CYP2D6 <- datos_CYP2D6 %>%
  mutate(
    impacto = case_when(
      AlphaMissense >= 0.564 & CADD >= 20 ~ "Alto impacto global y estructural",
      AlphaMissense >= 0.564 & CADD < 20 ~ "Alto impacto estructural",
      AlphaMissense < 0.564 & CADD >= 20 ~ "Alto impacto global",
      TRUE ~ "Bajo/moderado impacto"
    ),
    etiqueta = paste(rsID, Cambio, sep = "\n")
  )

# Scatter plot
scatter_CYP2D6 <- ggplot(
  datos_CYP2D6,
  aes(
    x = CADD,
    y = AlphaMissense,
    color = impacto,
    label = etiqueta
  )
) +
  geom_point(size = 4, alpha = 0.85) +
  geom_text_repel(
    size = 3.8,
    fontface = "bold",
    box.padding = 0.5,
    point.padding = 0.4,
    max.overlaps = 30
  ) +
  geom_hline(yintercept = 0.564, linetype = "dashed") +
  geom_vline(xintercept = 20, linetype = "dashed") +
  labs(
    title = "Predicción funcional de variantes en CYP2D6",
    subtitle = "Comparación entre CADD y AlphaMissense",
    x = "CADD score",
    y = "AlphaMissense score",
    color = "Clasificación"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.title = element_text(face = "bold")
  )

scatter_CYP2D6

##Gráfico de barras para la comparación de predictores proteicos SIFT, PolyPhen-2 y AlphaMissense

# =====================================================
# GRÁFICOS DE BARRAS
# Comparación de predictores proteicos:
# SIFT, PolyPhen-2 y AlphaMissense
# CYP2C9 y CYP2D6
# =====================================================

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

setwd("C:/Users/anaam/OneDrive/Escritorio/UNIR/SEGUNDO AÑO/TFM/Scripts R")

# =====================================================
# 1. CYP2C9
# =====================================================

datos_CYP2C9 <- read_excel("CYP2C9_predictores_corregido.xlsx")

datos_CYP2C9_long <- datos_CYP2C9 %>%
  mutate(
    sift = as.numeric(sift),
    polyphen = as.numeric(polyphen),
    alpha_missense = as.numeric(alpha_missense),
    Variante = paste(rs_id, cambio, sep = "\n")
  ) %>%
  select(Variante, sift, polyphen, alpha_missense) %>%
  pivot_longer(
    cols = c(sift, polyphen, alpha_missense),
    names_to = "Predictor",
    values_to = "Valor"
  ) %>%
  filter(!is.na(Valor)) %>%
  mutate(
    Predictor = recode(
      Predictor,
      "sift" = "SIFT",
      "polyphen" = "PolyPhen-2",
      "alpha_missense" = "AlphaMissense"
    )
  )

grafico_barras_CYP2C9 <- ggplot(
  datos_CYP2C9_long,
  aes(
    x = Variante,
    y = Valor,
    fill = Predictor
  )
) +
  geom_bar(
    stat = "identity",
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  labs(
    title = "Comparación de predictores proteicos en CYP2C9",
    subtitle = "SIFT, PolyPhen-2 y AlphaMissense",
    x = "Variante",
    y = "Puntuación",
    fill = "Predictor"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(size = 10, face = "bold"),
    legend.title = element_text(face = "bold")
  )

grafico_barras_CYP2C9


# =====================================================
# 2. CYP2D6
# =====================================================

datos_CYP2D6 <- read_excel("CYP2D6.xlsx")

datos_CYP2D6_long <- datos_CYP2D6 %>%
  mutate(
    SIFT = as.numeric(SIFT),
    PolyPhen = as.numeric(PolyPhen),
    AlphaMissense = as.numeric(AlphaMissense),
    Variante = paste(rsID, Cambio, sep = "\n")
  ) %>%
  select(Variante, SIFT, PolyPhen, AlphaMissense) %>%
  pivot_longer(
    cols = c(SIFT, PolyPhen, AlphaMissense),
    names_to = "Predictor",
    values_to = "Valor"
  ) %>%
  filter(!is.na(Valor)) %>%
  mutate(
    Predictor = recode(
      Predictor,
      "SIFT" = "SIFT",
      "PolyPhen" = "PolyPhen-2",
      "AlphaMissense" = "AlphaMissense"
    )
  )

grafico_barras_CYP2D6 <- ggplot(
  datos_CYP2D6_long,
  aes(
    x = Variante,
    y = Valor,
    fill = Predictor
  )
) +
  geom_bar(
    stat = "identity",
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  labs(
    title = "Comparación de predictores proteicos en CYP2D6",
    subtitle = "SIFT, PolyPhen-2 y AlphaMissense",
    x = "Variante",
    y = "Puntuación",
    fill = "Predictor"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(size = 10, face = "bold"),
    legend.title = element_text(face = "bold")
  )

grafico_barras_CYP2D6

# =====================================================
# 7.4.4 GRÁFICO DE CLASIFICACIÓN POR RELEVANCIA FARMACOGENÓMICA
# CYP2C9 y CYP2D6
# =====================================================
# =====================================================
# 7.4.4 CLASIFICACIÓN POR RELEVANCIA FARMACOGENÓMICA
# =====================================================

library(dplyr)
library(ggplot2)

# Tabla con la clasificación de las variantes
datos_pg <- data.frame(
  Variante = c(
    "rs1057910",
    "rs1799853",
    "rs7900194",
    "rs28371685",
    "rs769258",
    "rs28371703",
    "rs28371704",
    "rs28371706",
    "rs5030656",
    "rs28371722",
    "rs28371729",
    "rs35742686",
    "rs375413467"
  ),
  
  Gen = c(
    "CYP2C9",
    "CYP2C9",
    "CYP2C9",
    "CYP2C9",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6",
    "CYP2D6"
  ),
  
  Relevancia = c(
    "Alta",
    "Alta",
    "Moderada",
    "Moderada",
    "Limitada",
    "Moderada",
    "Moderada",
    "Limitada",
    "Moderada",
    "Limitada",
    "Limitada",
    "Alta",
    "Limitada"
  )
)

# Orden de las categorías
datos_pg$Relevancia <- factor(
  datos_pg$Relevancia,
  levels = c("Alta", "Moderada", "Limitada")
)

# Gráfico
grafico_pg <- ggplot(
  datos_pg,
  aes(
    x = Relevancia,
    fill = Gen
  )
) +
  geom_bar(
    position = "dodge",
    width = 0.7
  ) +
  labs(
    title = "Clasificación de variantes por relevancia farmacogenómica",
    x = "Relevancia farmacogenómica",
    y = "Número de variantes",
    fill = "Gen"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 14
    ),
    axis.text.x = element_text(
      face = "bold"
    ),
    legend.title = element_text(
      face = "bold"
    )
  )

grafico_pg

