# ==============================================================================
# EVALUACION FINAL MODULO IV - RSTUDIO
# Tema: Brecha de ingresos laborales segun nivel educativo y segmento (ENAHO 2025)
# ==============================================================================

# 1. Instalar (si hace falta) y cargar librerias
paquetes <- c("tidyverse", "scales")
instalados <- paquetes %in% rownames(installed.packages())
if (any(!instalados)) {
  install.packages(paquetes[!instalados])
}

library(tidyverse)
library(scales)

# 2. Definir rutas de trabajo y cargar archivo ENAHO Modulo 5
ruta_carpeta <- "C:/ARCHIVOS R/Trabajo final R"
ruta_datos   <- file.path(ruta_carpeta, "Datos")
ruta_graf    <- file.path(ruta_carpeta, "Gráficos")
ruta_doc     <- file.path(ruta_carpeta, "Documentación")

setwd(ruta_carpeta)
archivo_csv <- file.path(ruta_datos, "Enaho01a-2025-500.csv")

stopifnot(file.exists(archivo_csv))

# Detectar separador automaticamente (ENAHO CSV suele usar ";" o ",")
primera_linea <- readLines(archivo_csv, n = 1, warn = FALSE)
sep_detectado <- if (str_count(primera_linea, ";") > str_count(primera_linea, ",")) ";" else ","

df_raw <- read_delim(
  archivo_csv,
  delim = sep_detectado,
  locale = locale(encoding = "Latin1"),
  show_col_types = FALSE
)

# Normalizar nombres de columnas a minusculas para evitar errores de mayusculas
names(df_raw) <- tolower(names(df_raw))
cat("Filas cargadas:", nrow(df_raw), "| Columnas:", ncol(df_raw), "\n")

# 3. Seleccion y limpieza de variables clave del Modulo 5 (con respaldo si cambian)
# Sexo: p207 (1 = Hombre, 2 = Mujer)
# Edad: p208a
# Nivel educativo: p301a (codigos ENAHO: 1-2 sin/inicial, 3-4 primaria, 5-6 secundaria, 7-8 superior no univ, 9-11 superior univ/postgrado)
# Ingreso ocupacion principal mensual/neto: buscar columnas tipicas de ingreso en mod 5
cols_ingreso <- c("i524a1", "d529t", "i530a", "d536", "ingtotob", "ingtrabw")
col_ing <- cols_ingreso[cols_ingreso %in% names(df_raw)][1]

cols_area <- c("estrato", "area", "dominio")
col_area <- cols_area[cols_area %in% names(df_raw)][1]

if (is.na(col_ing)) {
  stop("No se encontro columna de ingreso conocida. Revisa names(df_raw) con grep('524|529|ing', names(df_raw), value=TRUE)")
}
cat("Columna de ingreso seleccionada:", col_ing, "\n")

df_clean <- df_raw %>%
  mutate(
    edad = suppressWarnings(as.numeric(p208a)),
    sexo_cod = suppressWarnings(as.numeric(p207)),
    educ_cod = suppressWarnings(as.numeric(p301a)),
    ingreso = suppressWarnings(as.numeric(.data[[col_ing]])),
    area_raw = if (!is.na(col_area)) as.character(.data[[col_area]]) else "No especificado"
  ) %>%
  # Filtrar poblacion en edad de trabajar (14 a 70 años) con ingreso positivo y razonable
  filter(
    !is.na(edad), edad >= 14, edad <= 70,
    !is.na(ingreso), ingreso > 0, ingreso < 100000
  ) %>%
  mutate(
    sexo = case_when(
      sexo_cod == 1 ~ "Hombre",
      sexo_cod == 2 ~ "Mujer",
      TRUE ~ NA_character_
    ),
    nivel_educativo = case_when(
      educ_cod %in% c(1, 2) ~ "Sin nivel / Inicial",
      educ_cod %in% c(3, 4) ~ "Primaria",
      educ_cod %in% c(5, 6) ~ "Secundaria",
      educ_cod %in% c(7, 8) ~ "Superior no univ.",
      educ_cod %in% c(9, 10, 11) ~ "Superior univ. / Post.",
      TRUE ~ NA_character_
    ),
    # Si usa estrato ENAHO: 1 a 5 suele ser Urbano, 6 a 8 Rural
    zona = case_when(
      col_area == "estrato" & suppressWarnings(as.numeric(area_raw)) %in% 1:5 ~ "Urbano (Estrato 1-5)",
      col_area == "estrato" & suppressWarnings(as.numeric(area_raw)) %in% 6:8 ~ "Rural (Estrato 6-8)",
      TRUE ~ paste0("Categoria ", area_raw)
    )
  ) %>%
  filter(!is.na(sexo), !is.na(nivel_educativo)) %>%
  mutate(
    nivel_educativo = factor(
      nivel_educativo,
      levels = c(
        "Sin nivel / Inicial",
        "Primaria",
        "Secundaria",
        "Superior no univ.",
        "Superior univ. / Post."
      )
    )
  )
cat("Observaciones validas tras limpieza:", nrow(df_clean), "\n")

# 4. GRAFICO 1 (Univariado): Distribucion de trabajadores por nivel educativo
resumen_g1 <- df_clean %>%
  count(nivel_educativo) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

g1 <- ggplot(resumen_g1, aes(x = nivel_educativo, y = n, fill = nivel_educativo)) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = paste0(comma(n), " (", pct, "%)")),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "1. Distribucion de ocupados segun nivel educativo",
    subtitle = "ENAHO 2025 - Modulo 5 (Poblacion de 14 a 70 años con ingreso positivo)",
    x = "Nivel educativo alcanzado",
    y = "Numero de casos en la muestra",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5)"
  ) +
  theme_minimal(base_size = 11)

print(g1)
ggsave(file.path(ruta_graf, "grafico_1_nivel_educativo.png"), g1, width = 8.5, height = 5, dpi = 300)

# 5. GRAFICO 2 (Univariado): Distribucion del ingreso laboral (escala logaritmica)
med_ing <- median(df_clean$ingreso, na.rm = TRUE)
mean_ing <- mean(df_clean$ingreso, na.rm = TRUE)

g2 <- ggplot(df_clean, aes(x = ingreso)) +
  geom_histogram(bins = 40, fill = "#2C7FB8", color = "white", alpha = 0.9) +
  geom_vline(xintercept = med_ing, linetype = "solid", color = "#D95F02", linewidth = 0.9) +
  geom_vline(xintercept = mean_ing, linetype = "dashed", color = "#1B9E77", linewidth = 0.9) +
  annotate(
    "text",
    x = med_ing,
    y = Inf,
    label = paste0("Mediana: S/ ", comma(round(med_ing, 0))),
    vjust = 1.6,
    hjust = 1.08,
    color = "#D95F02",
    size = 3.3,
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = mean_ing,
    y = Inf,
    label = paste0("Media: S/ ", comma(round(mean_ing, 0))),
    vjust = 3.1,
    hjust = -0.08,
    color = "#1B9E77",
    size = 3.3,
    fontface = "bold"
  ) +
  scale_x_log10(
    breaks = c(100, 1000, 10000, 100000),
    labels = dollar_format(prefix = "S/ ")
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "2. Distribucion del ingreso laboral (escala logaritmica)",
    subtitle = "Linea continua: mediana | Linea punteada: media (asimetria positiva)",
    x = "Ingreso laboral (S/, escala log10)",
    y = "Frecuencia",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5)"
  ) +
  theme_minimal(base_size = 11)

print(g2)
ggsave(file.path(ruta_graf, "grafico_2_distribucion_ingreso.png"), g2, width = 8.5, height = 5, dpi = 300)

# 6. GRAFICO 3 (Bivariado): Ingreso segun nivel educativo (Boxplot sin outliers extremos visuales)
medianas_g3 <- df_clean %>%
  group_by(nivel_educativo) %>%
  summarise(mediana = median(ingreso, na.rm = TRUE), .groups = "drop")

g3 <- ggplot(df_clean, aes(x = nivel_educativo, y = ingreso, fill = nivel_educativo)) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE, alpha = 0.85) +
  geom_text(
    data = medianas_g3,
    aes(x = nivel_educativo, y = mediana, label = paste0("S/ ", comma(round(mediana, 0)))),
    vjust = -0.6,
    size = 3.3,
    fontface = "bold",
    color = "black"
  ) +
  coord_cartesian(ylim = c(0, quantile(df_clean$ingreso, 0.90, na.rm = TRUE))) +
  scale_y_continuous(
    breaks = seq(0, 50000, by = 5000),
    labels = dollar_format(prefix = "S/ ")
  ) +
  labs(
    title = "3. Ingreso laboral por nivel educativo",
    subtitle = "Mediana etiquetada e IQR (recortado al percentil 90 para mayor legibilidad)",
    x = "Nivel educativo",
    y = "Ingreso (S/)",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5)"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

print(g3)
ggsave(file.path(ruta_graf, "grafico_3_ingreso_educacion.png"), g3, width = 8.5, height = 5, dpi = 300)

# 7. GRAFICO 4 (Bivariado / Segmentacion): Ingreso mediano por nivel educativo y sexo
resumen_segmento <- df_clean %>%
  group_by(nivel_educativo, sexo) %>%
  summarise(
    n = n(),
    ingreso_medio = mean(ingreso, na.rm = TRUE),
    ingreso_mediano = median(ingreso, na.rm = TRUE),
    .groups = "drop"
  )

print(resumen_segmento)

g4 <- ggplot(resumen_segmento, aes(x = nivel_educativo, y = ingreso_mediano, fill = sexo)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.68) +
  geom_text(
    aes(label = paste0("S/ ", comma(round(ingreso_mediano, 0)))),
    position = position_dodge(width = 0.78),
    vjust = -0.45,
    size = 2.8,
    fontface = "bold"
  ) +
  scale_y_continuous(
    labels = dollar_format(prefix = "S/ "),
    expand = expansion(mult = c(0, 0.14))
  ) +
  labs(
    title = "4. Ingreso mediano por nivel educativo y sexo",
    subtitle = "Permite identificar segmentos con menor ingreso y brechas internas",
    x = "Nivel educativo",
    y = "Ingreso mediano (S/)",
    fill = "Sexo",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5)"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

print(g4)
ggsave(file.path(ruta_graf, "grafico_4_segmento_educacion_sexo.png"), g4, width = 9, height = 5.2, dpi = 300)

# ==============================================================================
# 8. RESUMEN COMPLEMENTARIO PARA PRIORIZACION Y ANALISIS FINAL
# ==============================================================================

# Comparacion general por nivel educativo (mediana, media y tamano de muestra)
tabla_educacion <- df_clean %>%
  group_by(nivel_educativo) %>%
  summarise(
    n = n(),
    participacion_pct = round(n() / nrow(df_clean) * 100, 1),
    ingreso_mediano = round(median(ingreso, na.rm = TRUE), 1),
    ingreso_promedio = round(mean(ingreso, na.rm = TRUE), 1),
    .groups = "drop"
  )

print(tabla_educacion)

# Identificar el cruce (nivel educativo x sexo) con menor ingreso mediano
segmento_prioritario <- resumen_segmento %>%
  arrange(ingreso_mediano) %>%
  slice(1:3)

print(segmento_prioritario)