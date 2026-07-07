# ==============================================================================
# LICENCIATURA EN ESTADÍSTICA - TRABAJO FINAL DE GRADO
# ANEXO 1: ANÁLISIS EXPLORATORIO DE DATOS (EDA)
# Proyecto: Monitoreo de Precios - La Virginia
# Autor: Bontje, Facundo
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. CONFIGURACIÓN DEL ENTORNO Y CARGA DE LIBRERÍAS
# ------------------------------------------------------------------------------
library(dplyr)      # Manipulación de datos (Gramática Tidyverse)
library(tidyr)      # Estructuración de datos (Pivot)
library(readxl)     # Importación de archivos de Excel
library(ggplot2)    # Visualización de datos y gráficos exploratorios

# ------------------------------------------------------------------------------
# 1. IMPORTACIÓN Y PREPARACIÓN DE LAS BASES DE DATOS
# ------------------------------------------------------------------------------
base_final <- read_excel("C:/Users/fbontje/Desktop/Python/Diseño Relevamientos/base_final3.xlsx")
base_ventas_raw <- read_excel("C:/Users/fbontje/Desktop/Python/Diseño Relevamientos/venta_total.xlsx")

# Parámetros globales de control
productos_especificos <- c("101", "102", "103", "104", "105")
factor_escala <- 1 # Factor de ofuscación por confidencialidad (1 = Escala Real)

# Filtrado estricto en base_ventas: solo comercios con kilos positivos en TODO el portafolio
base_ventas <- base_ventas_raw %>%
  filter(if_all(all_of(productos_especificos), ~ !is.na(.) & . > 0))

cat("--- CONTROL DE REGISTROS BASE VENTAS ---\n")
cat("Registros originales en base_ventas:", nrow(base_ventas_raw), "\n")
cat("Registros filtrados (Kilos > 0 en todo el portafolio):", nrow(base_ventas), "\n\n")

# Cálculo del estimador de interés en base_final (Precio Promedio Máximo)
base_procesada <- base_final %>%
  rowwise() %>%
  mutate(Precio_Promedio_Cliente = max(c_across(`14.04.2025`:`23.06.2025`), na.rm = TRUE)) %>%
  ungroup()

# ==============================================================================
# 2. EDA DESDE LA PERSPECTIVA DE MARCO DE VENTAS (`base_ventas`)
# ==============================================================================

# A. Histogramas individuales por Producto (Datos provenientes de base_ventas)
ventas_long <- base_ventas %>%
  select(Cliente, all_of(productos_especificos)) %>%
  pivot_longer(cols = all_of(productos_especificos), 
               names_to = "Producto", 
               values_to = "Kilos_Producto") %>%
  mutate(Kilos_Indice = Kilos_Producto / factor_escala)

for (prod in productos_especificos) {
  datos_filtrados_hist <- ventas_long %>% filter(Producto == prod)
  if(nrow(datos_filtrados_hist) == 0) next
  
  umbral_95 <- quantile(datos_filtrados_hist$Kilos_Indice, 0.95, na.rm = TRUE)
  cortes <- pretty(c(0, umbral_95), n = 8) 
  tope_dinamico <- max(cortes)
  ancho_bin <- cortes[2] - cortes[1]
  
  datos_grafico <- datos_filtrados_hist %>% mutate(Kilos_Plot = pmin(Kilos_Indice, tope_dinamico))
  etiquetas <- as.character(cortes); etiquetas[length(etiquetas)] <- paste0(">", tope_dinamico)
  
  grafico_hist_prod <- ggplot(data = datos_grafico, aes(x = Kilos_Plot)) +
    geom_histogram(binwidth = ancho_bin, fill = "#1f4e78", color = "white", alpha = 0.8, boundary = 0) +
    scale_x_continuous(breaks = cortes, labels = etiquetas) +
    labs(
      title = paste0("Distribución de Frecuencias (Ventas) - Producto: ", prod),
      subtitle = paste0("Histograma con intervalo dinámico (Índice > ", tope_dinamico, ")"),
      x = "Volumen de Venta (Kilos)", y = "Frecuencia Absoluta de Comercios",
      caption = "Fuente: Base Ventas Total."
    ) +
    theme_bw() + 
    theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
          subtitle = element_text(size = 10, hjust = 0.5, color = "grey30"),
          axis.title = element_text(face = "bold", size = 10), panel.grid.minor = element_blank())
  
  print(grafico_hist_prod)
}

# B. Histograma General Consolidado (Volumen Total últimos 12 meses por Cliente)
base_clientes_unicos_ventas <- base_ventas %>%
  distinct(Cliente, .keep_all = TRUE) %>%
  filter(!is.na(`Kilos ult12m`)) %>%
  mutate(Kilos_Cliente_Indice = `Kilos ult12m` / factor_escala)

grafico_histograma_general <- ggplot(data = base_clientes_unicos_ventas, aes(x = Kilos_Cliente_Indice)) +
  geom_histogram(bins = 40, fill = "#2c7fb8", color = "white", alpha = 0.85) +
  labs(
    title = "Distribución General: Volumen Total Últimos 12 Meses por Cliente",
    subtitle = "Análisis consolidado desde marco de ventas (Base deduplicada)",
    x = "Índice de Volumen Consolidado (Anual)", y = "Frecuencia Absoluta (Cantidad de Clientes)",
    caption = paste("Fuente: Elaboración propia en base a", nrow(base_clientes_unicos_ventas), "clientes únicos.")
  ) +
  theme_bw() + 
  theme(plot.title = element_text(face = "bold", size = 13, hjust = 0.5),
        subtitle = element_text(size = 11, hjust = 0.5, color = "grey30"), axis.title = element_text(face = "bold", size = 10))

print(grafico_histograma_general)

# ==============================================================================
# 3. EDA DESDE LA PERSPECTIVA DE PRECIOS E HISTÓRICOS (`base_final / base_procesada`)
# ==============================================================================

productos_unicos <- unique(na.omit(base_procesada$Producto))

for (prod in productos_unicos) {
  datos_filtrados <- base_procesada %>% 
    filter(Producto == prod) %>%
    mutate(Kilos_Indice = `Kilos Producto` / factor_escala)
  
  # Gráfico de Dispersión por Producto
  grafico_dispersion <- ggplot(data = datos_filtrados, aes(x = Precio_Promedio_Cliente, y = Kilos_Indice)) +
    geom_point(color = "#1f4e78", size = 2.0, alpha = 0.5) +
    coord_cartesian(ylim = c(0, (1000 / factor_escala))) +
    labs(
      title = paste0("Análisis de Dispersión - Producto: ", prod),
      x = "Precio Máx. por Cliente ($)", y = "Volumen de Venta (Kilos)",
      caption = "Nota: Eje Y limitado visualmente para analizar densidad central."
    ) +
    theme_bw() + 
    theme(plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
          axis.title = element_text(face = "bold", size = 10), plot.caption = element_text(size = 8, color = "grey40"))
  
  print(grafico_dispersion)
}

# Gráfico de Dispersión General Cruzado (Macro cartera)
base_dispersion_general <- base_procesada %>%
  distinct(`Id Cliente`, .keep_all = TRUE) %>%
  inner_join(base_clientes_unicos_ventas %>% select(Cliente, Kilos_Cliente_Indice), by = c("Id Cliente" = "Cliente"))

grafico_dispersion_general <- ggplot(data = base_dispersion_general, aes(x = Precio_Promedio_Cliente, y = Kilos_Cliente_Indice)) +
  geom_point(color = "#2c7fb8", size = 2.0, alpha = 0.5) +
  coord_cartesian(ylim = c(0, (5000 / factor_escala))) + 
  labs(
    title = "Análisis de Dispersión General: Volumen Anual vs. Precio Promedio",
    subtitle = "Visión macro del comportamiento (Precio de base_final, Kilos de base_ventas)",
    x = "Precio Promedio Máximo por Cliente ($)", y = "Índice de Volumen Consolidado",         
    caption = "Fuente: Cruce de bases mediante identificador único de Cliente."
  ) +
  theme_bw() + 
  theme(plot.title = element_text(face = "bold", size = 13, hjust = 0.5),
        subtitle = element_text(size = 11, hjust = 0.5, color = "grey30"), axis.title = element_text(face = "bold", size = 10))

print(grafico_dispersion_general)