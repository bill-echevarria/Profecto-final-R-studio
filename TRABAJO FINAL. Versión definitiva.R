# ==============================================================================
# EVALUACION FINAL MODULO IV - RSTUDIO
# Tema: Brecha de ingresos laborales segun nivel educativo y segmento (ENAHO 2025)
# ==============================================================================

# 1. Instalar (si hace falta) y cargar librerias
paquetes <- c("tidyverse", "scales", "sf", "geodata")
instalados <- paquetes %in% rownames(installed.packages())
if (any(!instalados)) {
  install.packages(paquetes[!instalados])
}

library(tidyverse)
library(scales)
library(sf)
library(geodata)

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

# 3. Seleccion y limpieza de variables clave del Modulo 5
cols_ingreso <- c("i524a1", "d529t", "i530a", "d536", "ingtotob", "ingtrabw")
col_ing <- cols_ingreso[cols_ingreso %in% names(df_raw)][1]

cols_area <- c("estrato", "area", "dominio")
col_area <- cols_area[cols_area %in% names(df_raw)][1]

if (is.na(col_ing)) {
  stop("No se encontro columna de ingreso conocida.")
}
cat("Columna de ingreso seleccionada:", col_ing, "\n")

df_clean <- df_raw %>%
  mutate(
    edad = suppressWarnings(as.numeric(p208a)),
    sexo_cod = suppressWarnings(as.numeric(p207)),
    educ_cod = suppressWarnings(as.numeric(p301a)),
    ingreso = suppressWarnings(as.numeric(.data[[col_ing]])),
    # En ENAHO i524a1 es ingreso anualizado; dividimos entre 12 para ingreso mensual
    ingreso_mensual = ingreso / 12,
    area_raw = if (!is.na(col_area)) as.character(.data[[col_area]]) else "No especificado",
    ubigeo_chr = str_pad(as.character(ubigeo), width = 6, side = "left", pad = "0"),
    cod_dpto = substr(ubigeo_chr, 1, 2)
  ) %>%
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
    departamento = case_when(
      cod_dpto == "01" ~ "Amazonas",
      cod_dpto == "02" ~ "Áncash",
      cod_dpto == "03" ~ "Apurímac",
      cod_dpto == "04" ~ "Arequipa",
      cod_dpto == "05" ~ "Ayacucho",
      cod_dpto == "06" ~ "Cajamarca",
      cod_dpto == "07" ~ "Callao",
      cod_dpto == "08" ~ "Cusco",
      cod_dpto == "09" ~ "Huancavelica",
      cod_dpto == "10" ~ "Huánuco",
      cod_dpto == "11" ~ "Ica",
      cod_dpto == "12" ~ "Junín",
      cod_dpto == "13" ~ "La Libertad",
      cod_dpto == "14" ~ "Lambayeque",
      cod_dpto == "15" ~ "Lima",
      cod_dpto == "16" ~ "Loreto",
      cod_dpto == "17" ~ "Madre de Dios",
      cod_dpto == "18" ~ "Moquegua",
      cod_dpto == "19" ~ "Pasco",
      cod_dpto == "20" ~ "Piura",
      cod_dpto == "21" ~ "Puno",
      cod_dpto == "22" ~ "San Martín",
      cod_dpto == "23" ~ "Tacna",
      cod_dpto == "24" ~ "Tumbes",
      cod_dpto == "25" ~ "Ucayali",
      TRUE ~ NA_character_
    ),
    zona = case_when(
      col_area == "estrato" & suppressWarnings(as.numeric(area_raw)) %in% 1:5 ~ "Urbano (Estrato 1-5)",
      col_area == "estrato" & suppressWarnings(as.numeric(area_raw)) %in% 6:8 ~ "Rural (Estrato 6-8)",
      TRUE ~ paste0("Categoria ", area_raw)
    )
  ) %>%
  filter(!is.na(sexo), !is.na(nivel_educativo), !is.na(departamento)) %>%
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
ggsave(file.path(ruta_graf, "grafico_1_nivel_educativo.png"), g1, width = 8.5, height = 5, dpi = 300, bg = "white")

# 5. GRAFICO 2 (Univariado): Distribucion del ingreso laboral (escala logaritmica)
med_ing <- median(df_clean$ingreso, na.rm = TRUE)
mean_ing <- mean(df_clean$ingreso, na.rm = TRUE)

g2 <- ggplot(df_clean, aes(x = ingreso)) +
  geom_histogram(bins = 16, fill = "#2C7FB8", color = "white", alpha = 0.9) +
  stat_bin(
    bins = 16,
    geom = "text",
    aes(label = ifelse(after_stat(count) > 0, comma(after_stat(count)), "")),
    vjust = -0.4,
    size = 2.9,
    fontface = "bold",
    color = "#1B3B5A"
  ) +
  geom_vline(xintercept = med_ing, linetype = "solid", color = "#D95F02", linewidth = 0.9) +
  geom_vline(xintercept = mean_ing, linetype = "dashed", color = "#1B9E77", linewidth = 0.9) +
  annotate(
    "label",
    x = med_ing,
    y = Inf,
    label = paste0("Mediana: S/ ", comma(round(med_ing, 0))),
    vjust = 1.3,
    hjust = 1.1,
    fill = "white",
    color = "#D95F02",
    size = 3.1,
    fontface = "bold",
    label.padding = unit(0.15, "lines")
  ) +
  annotate(
    "label",
    x = mean_ing,
    y = Inf,
    label = paste0("Media: S/ ", comma(round(mean_ing, 0))),
    vjust = 2.7,
    hjust = -0.08,
    fill = "white",
    color = "#1B9E77",
    size = 3.1,
    fontface = "bold",
    label.padding = unit(0.15, "lines")
  ) +
  scale_x_log10(
    breaks = c(500, 1000, 2500, 5000, 10000, 20000, 50000, 100000),
    labels = dollar_format(prefix = "S/ ")
  ) +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    title = "2. Distribucion del ingreso laboral (escala logaritmica)",
    subtitle = "Frecuencia exacta por tramo | Linea continua: mediana | Linea punteada: media",
    x = "Ingreso laboral (S/, escala log10)",
    y = "Frecuencia (numero de ocupados)",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5)"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

print(g2)
ggsave(file.path(ruta_graf, "grafico_2_distribucion_ingreso.png"), g2, width = 9, height = 5.2, dpi = 300, bg = "white")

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
ggsave(file.path(ruta_graf, "grafico_3_ingreso_educacion.png"), g3, width = 8.5, height = 5, dpi = 300, bg = "white")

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
ggsave(file.path(ruta_graf, "grafico_4_segmento_educacion_sexo.png"), g4, width = 9, height = 5.2, dpi = 300, bg = "white")

# ==============================================================================
# 8. GRAFICO 5 (Mapa de calor del Peru): Ingreso mensual mediano por departamento
# ==============================================================================
resumen_dpto <- df_clean %>%
  group_by(departamento) %>%
  summarise(
    n = n(),
    ingreso_mensual_mediano = median(ingreso_mensual, na.rm = TRUE),
    ingreso_mensual_medio = mean(ingreso_mensual, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    dpto_key = iconv(tolower(trimws(departamento)), from = "UTF-8", to = "ASCII//TRANSLIT"),
    etiqueta_dpto = paste0(departamento, "\nS/ ", comma(round(ingreso_mensual_mediano, 0)))
  )

print(resumen_dpto %>% arrange(desc(ingreso_mensual_mediano)), n = 25)

peru_sf <- geodata::gadm(country = "PER", level = 1, path = ruta_datos) %>%
  st_as_sf() %>%
  mutate(
    dpto_key = iconv(tolower(trimws(NAME_1)), from = "UTF-8", to = "ASCII//TRANSLIT"),
    dpto_key = case_when(
      str_detect(dpto_key, "callao") ~ "callao",
      str_detect(dpto_key, "lima") ~ "lima",
      TRUE ~ dpto_key
    )
  )

mapa_peru_datos <- peru_sf %>%
  left_join(resumen_dpto, by = "dpto_key")

pts_dpto <- suppressWarnings(st_point_on_surface(mapa_peru_datos)) %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2],
    lon = case_when(
      dpto_key == "callao" ~ lon - 1.1,
      dpto_key == "lima" ~ lon - 0.5,
      dpto_key == "tumbes" ~ lon - 0.4,
      dpto_key == "lambayeque" ~ lon - 0.4,
      dpto_key == "ica" ~ lon - 0.35,
      TRUE ~ lon
    ),
    lat = case_when(
      dpto_key == "callao" ~ lat - 0.15,
      dpto_key == "lima" ~ lat - 0.25,
      dpto_key == "tumbes" ~ lat + 0.25,
      dpto_key == "moquegua" ~ lat - 0.15,
      dpto_key == "tacna" ~ lat - 0.15,
      TRUE ~ lat
    )
  ) %>%
  st_drop_geometry()

g5 <- ggplot(mapa_peru_datos) +
  geom_sf(aes(fill = ingreso_mensual_mediano), color = "white", linewidth = 0.4) +
  geom_text(
    data = pts_dpto,
    aes(x = lon, y = lat, label = etiqueta_dpto),
    size = 2.1,
    lineheight = 0.88,
    color = "grey10",
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_fill_viridis_c(
    option = "YlOrRd",
    direction = 1,
    na.value = "grey85",
    labels = dollar_format(prefix = "S/ "),
    name = "Ingreso mensual\nmediano (S/)"
  ) +
  labs(
    title = "5. Mapa de calor: Ingreso laboral mensual mediano por departamento",
    subtitle = "Mediana mensual por region (S/) - ENAHO 2025 (Modulo 5, 14 a 70 años)",
    caption = "Fuente: INEI - ENAHO 2025 (Modulo 5) | Limites: GADM"
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.title = element_text(face = "bold", color = "grey10", hjust = 0.5),
    plot.subtitle = element_text(color = "grey20", hjust = 0.5, margin = margin(b = 10)),
    plot.caption = element_text(color = "grey30", hjust = 0.5, margin = margin(t = 8)),
    legend.position = "right",
    legend.text = element_text(color = "grey15"),
    legend.title = element_text(color = "grey15", face = "bold")
  )

print(g5)
ggsave(file.path(ruta_graf, "grafico_5_mapa_ingreso_departamento.png"), g5, width = 8.5, height = 9.5, dpi = 300, bg = "white")

# ==============================================================================
# 9. RESUMEN COMPLEMENTARIO PARA PRIORIZACION Y ANALISIS FINAL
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