# ==============================================================================
# LICENCIATURA EN ESTADÍSTICA - TRABAJO FINAL DE GRADO
# ANEXO 2: DISEÑO Y SELECCIÓN MUESTRAL (BETHEL Y PRN)
# Proyecto: Monitoreo de Precios - La Virginia
# Autor: Bontje, Facundo
# Metodología: Asignación de Bethel y Muestreo PRN-Pareto
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. CONFIGURACIÓN DEL ENTORNO Y CARGA DE LIBRERÍAS
# ------------------------------------------------------------------------------
library(dplyr)      # Manipulación de datos (Gramática Tidyverse)
library(tidyr)      # Estructuración de datos (Pivot)
library(readxl)     # Importación de archivos de Excel
library(R2BEAT)     # Asignación óptima multivariada (Algoritmo de Bethel)
library(prnsamplr)  # Coordinación y selección de muestras mediante PRN

# ------------------------------------------------------------------------------
# 1. CARGA DEL MARCO Y CÁLCULO DE ESTIMADORES DE INTERÉS
# ------------------------------------------------------------------------------
base_final <- read_excel("C:/Users/fbontje/Desktop/Python/Diseño Relevamientos/base_final3.xlsx")

base_procesada <- base_final %>%
  rowwise() %>%
  mutate(Precio_Promedio_Cliente = max(c_across(`14.04.2025`:`23.06.2025`), na.rm = TRUE)) %>%
  ungroup()

# ==============================================================================
# 2. PREPARACIÓN DE PARÁMETROS POBLACIONALES Y ASIGNACIÓN (R2BEAT)
# ==============================================================================

# 1. Agregación de parámetros estadísticos por estrato (Media y Desviación por Producto)
resumen_estratos <- base_procesada %>%
  filter(!is.na(Precio_Promedio_Cliente)) %>% 
  group_by(Sucursal, `Tipo Negocio`, Producto) %>%
  summarise(M = mean(Precio_Promedio_Cliente, na.rm = TRUE),
            S = sd(Precio_Promedio_Cliente, na.rm = TRUE),
            .groups = "drop")

# 2. Definición del Marco Poblacional (N real por Dominio)
poblacion_totales <- data.frame(
  Sucursal = c("200", "200", "300", "300", "400", "400", "500", "500", "700", "700", 
               "800", "800", "900", "900", "1000", "1000", "1100", "1100", "1200", "1200", 
               "1300", "1300", "1500", "1500", "1600", "1600", "1700", "1700", "1800", "1800", 
               "2000", "2000"),
  Tipo_Negocio = c("AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", 
                   "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", 
                   "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", 
                   "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", 
                   "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", "AUTOSERVICIO", "MINORISTA", 
                   "AUTOSERVICIO", "MINORISTA"),
  N_real = c(1131, 2118, 601, 1472, 435, 830, 270, 906, 590, 2030, 
             242, 744, 583, 1583, 277, 821, 132, 871, 489, 996, 
             144, 1232, 396, 995, 118, 1126, 6328, 2534, 576, 1151, 
             309, 972)
)

# 3. Estructuración del dataframe de estratos para R2BEAT (Fórmula de Bethel)
strata_df_clean <- resumen_estratos %>%
  pivot_wider(names_from = Producto, values_from = c(M, S), names_glue = "{.value}{Producto}") %>%
  mutate(STRATUM = row_number(), 
         STRATUM_LABEL = paste(Sucursal, `Tipo Negocio`, sep = "_"),
         DOM1 = as.character(Sucursal), DOM2 = `Tipo Negocio`, DOM3 = 1, COST = 1) %>%
  left_join(poblacion_totales, by = c("DOM1" = "Sucursal", "DOM2" = "Tipo_Negocio")) %>%
  mutate(N = N_real, CENS = 0) %>%
  rename(M1=M101, S1=S101, M2=M102, S2=S102, M3=M103, S3=S103, M4=M104, S4=S104, M5=M105, S5=S105) %>%
  select(STRATUM, STRATUM_LABEL, N, M1, M2, M3, M4, M5, S1, S2, S3, S4, S5, COST, CENS, DOM1, DOM2, DOM3) %>%
  mutate(across(starts_with("S"), ~ifelse(is.na(.) | is.infinite(.), mean(.[is.finite(.)], na.rm=TRUE), .))) %>%
  mutate(across(c(DOM1, DOM2, DOM3), as.factor)) %>%
  as.data.frame()

# 4. Evaluación de Escenarios de Precisión (Curva de Sensibilidad)
tasa_res <- 0.70
n_total_objetivo <- 534

escenarios_cv <- data.frame(
  Propuesta = 1:10,
  CV_Nacional = c(0.050, 0.045, 0.040, 0.035, 0.030, 0.025, 0.020, 0.015, 0.010, 0.008),
  CV_Formato  = c(0.060, 0.055, 0.050, 0.045, 0.040, 0.035, 0.030, 0.025, 0.020, 0.015),
  CV_Sucursal = c(0.080, 0.070, 0.065, 0.055, 0.050, 0.045, 0.040, 0.035, 0.030, 0.025)
)

resultados_simulacion <- list()
for (i in 1:nrow(escenarios_cv)) {
  cv_temp <- as.data.frame(list(DOM = c("DOM1", "DOM2", "DOM3"),
                                CV1 = rep(escenarios_cv$CV_Sucursal[i], 3), 
                                CV2 = rep(escenarios_cv$CV_Formato[i], 3), 
                                CV3 = rep(escenarios_cv$CV_Nacional[i], 3)))
  
  alloc_temp <- tryCatch({ beat.1st(stratif = strata_df_clean, errors = cv_temp) }, error = function(e) NULL)
  if(!is.null(alloc_temp)) {
    resultados_simulacion[[i]] <- list(Propuesta = i, Total_Inf = sum(alloc_temp$n / tasa_res), Alloc = alloc_temp$n)
  }
}

# 5. Selección de Propuesta Óptima y Ajuste Final por Restos Mayores
totales <- sapply(resultados_simulacion, function(x) x$Total_Inf)
mejor_idx <- which.min(abs(totales - n_total_objetivo))
propuesta_ganadora <- resultados_simulacion[[mejor_idx]]

asignacion_final <- strata_df_clean %>%
  select(STRATUM_LABEL, N) %>%
  mutate(n_bethel = propuesta_ganadora$Alloc) %>%
  mutate(peso = n_bethel / sum(n_bethel),
         n_teorico = n_total_objetivo * peso,
         n_inicial = pmin(pmax(2, floor(n_teorico)), N)) 

diferencia <- n_total_objetivo - sum(asignacion_final$n_inicial)
if (diferencia != 0) {
  asignacion_final <- asignacion_final %>%
    mutate(restos = n_teorico - n_inicial) %>%
    arrange(desc(restos)) %>%
    mutate(n_final_stratum = if_else(row_number() <= diferencia, n_inicial + 1, n_inicial)) %>%
    arrange(STRATUM_LABEL)
}

# ==============================================================================
# 3. COORDINACIÓN DE MUESTRAS Y SELECCIÓN FINAL (PRN - PARETO PPT)
# ==============================================================================
set.seed(123)

# 1. Transformación de PRN para rotación (Ohlsson, 1995)
universo_transformado <- base_procesada %>%
  mutate(STRATUM_LABEL = paste(Sucursal, `Tipo Negocio`, sep = "_")) %>%
  left_join(asignacion_final %>% select(STRATUM_LABEL, n_final_stratum), by = "STRATUM_LABEL") %>%
  filter(!is.na(n_final_stratum)) %>%
  mutate(prn_valor = runif(n())) %>%
  transformprn(prn = "prn_valor", direction = "U", start = 0.1)

# 2. Selección Probabilística Proporcional al Tamaño (PPT) mediante Pareto
muestra_completa <- pps(
  frame = universo_transformado,
  stratid = ~STRATUM_LABEL,
  nsamp = ~n_final_stratum,
  prn = ~prn_valor,
  size = ~`Kilos Producto`
)

# 3. Redistribución de Emergencia (Backfill / Rescate)
muestra_pps <- muestra_completa %>% filter(sampled == TRUE) %>% select(-sampled)
faltantes_total <- n_total_objetivo - nrow(muestra_pps)

if (faltantes_total > 0) {
  sobrantes_universo <- universo_transformado %>% filter(!(Cliente %in% muestra_pps$Cliente))
  
  rescate <- sobrantes_universo %>%
    arrange(prn_valor) %>%
    slice(1:faltantes_total)
  
  cols_comunes <- intersect(names(muestra_pps), names(rescate))
  muestra_final <- rbind(muestra_pps[, cols_comunes], rescate[, cols_comunes])
} else {
  muestra_final <- muestra_pps
}

# Validación e impresión del resultado final
cat("--- VALIDACIÓN DEL PROCESO MUESTRAL ---\n")
cat("Muestra final consolidada con éxito:", nrow(muestra_final), "locales.\n")