# =============================================================================
# TFG: ANÁLISIS DE SENTIMIENTO EN EL S&P 500
# Grado en Inteligencia y Analítica de Negocios — Universitat de València
# =============================================================================
# MÓDULO 06: ALINEACIÓN TEMPORAL Y CONSTRUCCIÓN DEL DATASET MAESTRO
# =============================================================================
# Objetivo:
#   Unir los precios históricos con los scores de sentimiento, aplicar el
#   desfase temporal (lag t-1) y construir el dataset analítico final con
#   todas las variables necesarias para el Módulo 07 (análisis estadístico).
#
# Decisión metodológica clave — lag t-1:
#   El sentimiento del día t-1 predice el retorno del día t.
#   Justificación: los mercados reaccionan a la información con un retardo
#   de al menos un día hábil (hipótesis de eficiencia débil). Usar sentimiento
#   del mismo día t crearía endogeneidad (el retorno de hoy ya influye en lo
#   que se dice hoy). El lag t-1 garantiza que la variable predictora es
#   estrictamente anterior al outcome.
#
#   El lag se calcula dentro de cada ticker como el valor del día bursátil
#   ANTERIOR con dato disponible (no calendario, sino serie de precios).
#   Esto es correcto porque los diccionarios de sentimiento también se
#   extraen de días con actividad bursátil observable.
#
# Variables construidas:
#   Lags de sentimiento:  sent_*_lag1, sent_*_lag2, sent_*_lag3
#   Medias móviles:       sent_*_ma3,  sent_*_ma5
#   Indicadores auxiliares: dias_sin_sent, sent_interpolado (flag)
#
# Input:
#   data/processed/precios_historicos.csv
#   data/processed/sentimiento_total.csv
#
# Output:
#   data/processed/dataset_maestro.csv
#
# Período: 2025-01-01 a 2026-05-28  |  Empresas: AAPL MSFT NVDA AMZN META GOOGL
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENTORNO Y PAQUETES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
set.seed(42)

paquetes_necesarios <- c(
  "tidyverse", "readr", "lubridate", "glue", "zoo"
)

paquetes_faltantes <- paquetes_necesarios[
  !sapply(paquetes_necesarios, requireNamespace, quietly = TRUE)
]
if (length(paquetes_faltantes) > 0) {
  message("Instalando: ", paste(paquetes_faltantes, collapse = ", "))
  install.packages(paquetes_faltantes, repos = "https://cloud.r-project.org")
}
invisible(lapply(paquetes_necesarios, library, character.only = TRUE))

cat("Paquetes cargados\n")

fmt <- function(x) format(as.integer(x), big.mark = ",", scientific = FALSE)

# -----------------------------------------------------------------------------
# 1. RUTAS
# -----------------------------------------------------------------------------

DIR_PROYECTO  <- "."
DIR_PROCESSED <- file.path(DIR_PROYECTO, "data", "processed")

RUTA_PRECIOS   <- file.path(DIR_PROCESSED, "precios_historicos.csv")
RUTA_SENT_TOT  <- file.path(DIR_PROCESSED, "sentimiento_total.csv")
RUTA_CONFIG    <- file.path(DIR_PROYECTO,  "data", "config_global.RData")
RUTA_MAESTRO   <- file.path(DIR_PROCESSED, "dataset_maestro.csv")

for (ruta in c(RUTA_PRECIOS, RUTA_SENT_TOT)) {
  if (!file.exists(ruta)) {
    stop("Archivo no encontrado: ", ruta,
         "\nEjecuta primero los modulos 02 y 05.")
  }
}

if (file.exists(RUTA_CONFIG)) {
  load(RUTA_CONFIG)
  cat("Configuracion global cargada\n")
} else {
  TICKERS      <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")
  FECHA_INICIO <- as.Date("2025-01-01")
  FECHA_FIN    <- as.Date("2026-05-28")
}

# -----------------------------------------------------------------------------
# 2. CARGA DE DATOS
# -----------------------------------------------------------------------------

cat("\nCargando precios historicos...\n")

precios <- read_csv(
  RUTA_PRECIOS,
  col_types = cols(
    date           = col_date(),
    open           = col_double(),
    high           = col_double(),
    low            = col_double(),
    close          = col_double(),
    volume         = col_double(),
    adj_close      = col_double(),
    log_return     = col_double(),
    simple_return  = col_double(),
    abs_return     = col_double(),
    sq_return      = col_double(),
    direccion      = col_double(),
    log_return_lag1= col_double(),
    log_return_lag2= col_double(),
    log_return_lag3= col_double(),
    dia_semana     = col_character(),
    es_lunes       = col_double(),
    trimestre      = col_double(),
    mes            = col_double(),
    semana_anio    = col_double(),
    ticker         = col_character()
  ),
  show_col_types = FALSE
) %>%
  arrange(ticker, date)

cat(glue("  Precios: {fmt(nrow(precios))} filas | ",
         "{n_distinct(precios$ticker)} tickers | ",
         "{n_distinct(precios$date)} dias\n"))

cat("\nCargando sentimiento total...\n")

sent_total <- read_csv(
  RUTA_SENT_TOT,
  show_col_types = FALSE
) %>%
  mutate(date = as.Date(date)) %>%
  arrange(ticker, date)

cat(glue("  Sentimiento: {fmt(nrow(sent_total))} filas | ",
         "{ncol(sent_total)} columnas\n"))

# Columnas de sentimiento disponibles (todo excepto ticker, date y flags)
cols_excluir <- c("ticker", "date", "tiene_reddit", "tiene_noticias", "tiene_ambas")
cols_sent    <- setdiff(names(sent_total), cols_excluir)
cat(glue("  Columnas de sentimiento: {length(cols_sent)}\n"))

# -----------------------------------------------------------------------------
# 3. JOIN PRECIOS + SENTIMIENTO
# -----------------------------------------------------------------------------
# Left join: base = precios (349 dias x 6 tickers = 2094 filas)
# Se conservan TODOS los dias bursátiles aunque no haya sentimiento ese dia.
# Los días sin sentimiento quedan como NA → se rellenan con lag en sección 4.

cat("\nUniendo precios y sentimiento...\n")

maestro_raw <- precios %>%
  left_join(sent_total, by = c("ticker", "date"))

cat(glue("  Filas tras join: {fmt(nrow(maestro_raw))}\n"))

# Diagnóstico: cobertura de sentimiento sobre días bursátiles
cobertura_join <- maestro_raw %>%
  group_by(ticker) %>%
  summarise(
    dias_bursatiles  = n(),
    dias_con_reddit  = sum(!is.na(reddit_sent_compuesto)),
    dias_con_noticia = sum(!is.na(noticias_sent_compuesto)),
    dias_con_total   = sum(!is.na(sent_compuesto_total)),
    pct_total        = round(sum(!is.na(sent_compuesto_total)) / n() * 100, 1),
    .groups = "drop"
  )

cat("\nCobertura de sentimiento sobre dias bursatiles:\n")
print(cobertura_join)

# -----------------------------------------------------------------------------
# 4. CONSTRUCCIÓN DE LAGS Y MEDIAS MÓVILES DE SENTIMIENTO
# -----------------------------------------------------------------------------
# Lags calculados sobre la serie de dias BURSATILES (no calendario).
# lag(x, 1) dentro de cada ticker da el valor del dia bursátil anterior.
# Si ese dia no tenía sentimiento (NA), el lag es NA también.
#
# Variables construidas para cada una de las 3 fuentes principales:
#   sent_reddit_lagN, sent_noticias_lagN, sent_total_lagN  (N = 1, 2, 3)
#   sent_reddit_maN,  sent_noticias_maN,  sent_total_maN   (N = 3, 5)
#
# Zoo::rollmeanr: media móvil alineada a la derecha (usa N días anteriores),
#   fill = NA para los primeros días sin suficiente historia.

calcular_lags_y_ma <- function(df, col_nombre) {
  
  col_sym <- sym(col_nombre)
  
  df %>%
    mutate(
      # Lags 1, 2, 3
      "{col_nombre}_lag1" := lag(!!col_sym, 1),
      "{col_nombre}_lag2" := lag(!!col_sym, 2),
      "{col_nombre}_lag3" := lag(!!col_sym, 3),
      # Medias móviles (sobre la serie original, no los lags)
      # MA3: media de los 3 dias anteriores (t-1, t-2, t-3)
      # Se aplica lag(1) a la MA para evitar que el dia t entre en su propia MA
      "{col_nombre}_ma3" := lag(
        rollapply(!!col_sym, width = 3, FUN = mean,
                  na.rm = TRUE, fill = NA, align = "right"),
        1
      ),
      "{col_nombre}_ma5" := lag(
        rollapply(!!col_sym, width = 5, FUN = mean,
                  na.rm = TRUE, fill = NA, align = "right"),
        1
      )
    )
}

# Columnas sobre las que construir lags y MAs
cols_lags_ma <- c(
  "reddit_sent_compuesto",
  "noticias_sent_compuesto",
  "sent_compuesto_total",
  # Scores individuales por diccionario — Reddit
  "reddit_afinn_medio",
  "reddit_bing_ratio",
  "reddit_nrc_ratio",
  "reddit_lm_ratio",
  # Scores individuales por diccionario — Noticias
  "noticias_afinn_medio",
  "noticias_bing_ratio",
  "noticias_nrc_ratio",
  "noticias_lm_ratio"
)

# Filtrar solo las columnas que realmente existen en el dataset
cols_lags_ma <- intersect(cols_lags_ma, names(maestro_raw))

cat(glue("\nCalculando lags y MAs para {length(cols_lags_ma)} columnas de sentimiento...\n"))

maestro <- maestro_raw %>%
  group_by(ticker) %>%
  arrange(date, .by_group = TRUE) %>%
  # Aplicar lags y MAs a cada columna de sentimiento
  {
    df_tmp <- .
    for (col in cols_lags_ma) {
      df_tmp <- calcular_lags_y_ma(df_tmp, col)
    }
    df_tmp
  } %>%
  ungroup()

cat(glue("  Columnas en dataset maestro: {ncol(maestro)}\n"))

# Verificar que los lags más importantes se crearon correctamente
lags_clave <- c(
  "reddit_sent_compuesto_lag1",
  "noticias_sent_compuesto_lag1",
  "sent_compuesto_total_lag1",
  "sent_compuesto_total_lag2",
  "sent_compuesto_total_lag3",
  "sent_compuesto_total_ma3",
  "sent_compuesto_total_ma5"
)

lags_faltantes <- setdiff(lags_clave, names(maestro))
if (length(lags_faltantes) > 0) {
  warning("Columnas de lag no creadas: ", paste(lags_faltantes, collapse = ", "))
} else {
  cat("Todas las columnas de lag clave creadas correctamente\n")
}

# -----------------------------------------------------------------------------
# 5. VARIABLES AUXILIARES DE COBERTURA TEMPORAL
# -----------------------------------------------------------------------------
# Dias consecutivos sin sentimiento: útil para filtrar regresiones
# y documentar la calidad del dato en el TFG.

maestro <- maestro %>%
  group_by(ticker) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    # Indicador: ese dia tiene sentimiento compuesto total
    tiene_sent_total = !is.na(sent_compuesto_total),
    # Contador de dias consecutivos sin sentimiento hasta este dia
    dias_sin_sent = {
      x <- !tiene_sent_total
      ave(x, cumsum(!x), FUN = cumsum)
    }
  ) %>%
  ungroup()

# -----------------------------------------------------------------------------
# 6. VERIFICACIONES DE CALIDAD (QA)
# -----------------------------------------------------------------------------

cat("\n=== VERIFICACIONES DE CALIDAD ===\n")

# QA 1: Número de filas esperado
n_esperado <- length(TICKERS) * n_distinct(precios$date)
n_real     <- nrow(maestro)
cat(glue("QA1 — Filas: {fmt(n_real)} (esperado: ~{fmt(n_esperado)})\n"))
if (abs(n_real - n_esperado) > 10) {
  warning("Discrepancia en numero de filas: ", n_real, " vs ", n_esperado)
}

# QA 2: NAs en columnas de retorno (no debe haber)
na_retorno <- maestro %>%
  summarise(
    na_log_return    = sum(is.na(log_return)),
    na_log_ret_lag1  = sum(is.na(log_return_lag1)),
    na_close         = sum(is.na(close))
  )
cat("QA2 — NAs en retornos:\n")
print(na_retorno)

# QA 3: Rango temporal
cat(glue("QA3 — Rango: {min(maestro$date)} a {max(maestro$date)}\n"))

# QA 4: Los lags lag1 tienen NA solo en la primera fila de cada ticker (OK)
na_lag1_por_ticker <- maestro %>%
  group_by(ticker) %>%
  summarise(
    n_na_sent_lag1   = sum(is.na(sent_compuesto_total_lag1)),
    n_na_reddit_lag1 = sum(is.na(reddit_sent_compuesto_lag1)),
    n_total          = n(),
    .groups = "drop"
  )
cat("QA4 — NAs en sent_lag1 por ticker (incluye dias sin cobertura + 1 primer dia):\n")
print(na_lag1_por_ticker)

# QA 5: No hay duplicados ticker-fecha
n_duplicados <- maestro %>%
  count(ticker, date) %>%
  filter(n > 1) %>%
  nrow()
cat(glue("QA5 — Duplicados ticker-fecha: {n_duplicados} (esperado: 0)\n"))

# -----------------------------------------------------------------------------
# 7. ESTADÍSTICOS DESCRIPTIVOS DEL DATASET MAESTRO
# -----------------------------------------------------------------------------

cat("\n=== ESTADISTICOS DEL DATASET MAESTRO ===\n")

# Distribución del sentimiento lag1 (variable predictora principal)
cat("Distribucion de sent_compuesto_total_lag1 por ticker:\n")
maestro %>%
  filter(!is.na(sent_compuesto_total_lag1)) %>%
  group_by(ticker) %>%
  summarise(
    n_obs    = n(),
    media    = round(mean(sent_compuesto_total_lag1), 4),
    mediana  = round(median(sent_compuesto_total_lag1), 4),
    desv_tip = round(sd(sent_compuesto_total_lag1), 4),
    .groups  = "drop"
  ) %>%
  print()

# Cobertura de la variable predictora principal
cat("\nDias bursatiles con sent_compuesto_total_lag1 disponible por ticker:\n")
maestro %>%
  group_by(ticker) %>%
  summarise(
    total_dias    = n(),
    dias_con_lag1 = sum(!is.na(sent_compuesto_total_lag1)),
    pct_cobertura = round(sum(!is.na(sent_compuesto_total_lag1)) / n() * 100, 1),
    .groups = "drop"
  ) %>%
  print()

# Correlación preliminar: sent_lag1 ~ log_return (vista previa del Modulo 07)
cat("\nCorrelacion Pearson previa (sent_total_lag1 ~ log_return) por ticker:\n")
maestro %>%
  group_by(ticker) %>%
  summarise(
    n_obs = sum(!is.na(sent_compuesto_total_lag1) & !is.na(log_return)),
    cor_pearson = round(
      tryCatch(
        cor(sent_compuesto_total_lag1, log_return,
            use = "complete.obs", method = "pearson"),
        error = function(e) NA_real_
      ), 4
    ),
    cor_spearman = round(
      tryCatch(
        cor(sent_compuesto_total_lag1, log_return,
            use = "complete.obs", method = "spearman"),
        error = function(e) NA_real_
      ), 4
    ),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. GUARDADO DEL DATASET MAESTRO
# -----------------------------------------------------------------------------

cat("\n=== GUARDANDO DATASET MAESTRO ===\n")

write_csv(maestro, RUTA_MAESTRO)

cat(glue("Guardado: {RUTA_MAESTRO}\n"))
cat(glue("  Filas:    {fmt(nrow(maestro))}\n"))
cat(glue("  Columnas: {ncol(maestro)}\n"))

# Listar columnas clave para el Modulo 07
cat("\nColumnas disponibles en dataset_maestro.csv:\n")
cols_maestro <- names(maestro)
# Agrupar por categoria para lectura mas clara
cat("  >> Identificacion:  ")
cat(paste(grep("^(ticker|date)$", cols_maestro, value = TRUE), collapse = ", "), "\n")
cat("  >> Precios/retornos:")
cat(paste(grep("(return|close|open|high|low|volume|direccion)", cols_maestro, value = TRUE), collapse = ", "), "\n")
cat("  >> Sent. compuesto: ")
cat(paste(grep("sent_compuesto", cols_maestro, value = TRUE), collapse = ", "), "\n")
cat("  >> Sent. reddit:    ")
cat(paste(grep("^reddit_", cols_maestro, value = TRUE)[1:6], collapse = ", "), "\n")
cat("  >> Sent. noticias:  ")
cat(paste(grep("^noticias_", cols_maestro, value = TRUE)[1:6], collapse = ", "), "\n")
cat("  >> Temporales:      ")
cat(paste(grep("(dia_semana|es_lunes|trimestre|mes|semana)", cols_maestro, value = TRUE), collapse = ", "), "\n")

# -----------------------------------------------------------------------------
# 9. RESUMEN EJECUTIVO
# -----------------------------------------------------------------------------

cat("\n")
cat(strrep("=", 70), "\n")
cat("RESUMEN MODULO 06 - ALINEACION TEMPORAL Y DATASET MAESTRO\n")
cat(strrep("=", 70), "\n")

cat(glue("Periodo analizado:   {FECHA_INICIO} a {FECHA_FIN}\n"))
cat(glue("Empresas:            {paste(TICKERS, collapse = ', ')}\n\n"))

cat(glue("Dias bursatiles:     {fmt(n_distinct(maestro$date))}\n"))
cat(glue("Tickers:             {n_distinct(maestro$ticker)}\n"))
cat(glue("Filas totales:       {fmt(nrow(maestro))}\n"))
cat(glue("Columnas totales:    {ncol(maestro)}\n\n"))

# Cobertura media de la variable predictora principal
cob_media <- maestro %>%
  group_by(ticker) %>%
  summarise(pct = sum(!is.na(sent_compuesto_total_lag1)) / n() * 100,
            .groups = "drop") %>%
  pull(pct) %>%
  mean() %>%
  round(1)

cat(glue("Cobertura media sent_lag1: {cob_media}% de dias bursatiles\n\n"))

cat("COLUMNAS CLAVE PARA MODULO 07:\n")
cols_mod07 <- c(
  "ticker", "date", "log_return", "direccion",
  "log_return_lag1", "log_return_lag2", "log_return_lag3",
  "abs_return", "sq_return",
  "sent_compuesto_total_lag1", "sent_compuesto_total_lag2",
  "sent_compuesto_total_lag3", "sent_compuesto_total_ma3",
  "sent_compuesto_total_ma5",
  "reddit_sent_compuesto_lag1", "noticias_sent_compuesto_lag1",
  "reddit_afinn_medio_lag1", "reddit_bing_ratio_lag1",
  "reddit_nrc_ratio_lag1",   "reddit_lm_ratio_lag1",
  "noticias_afinn_medio_lag1","noticias_bing_ratio_lag1",
  "noticias_nrc_ratio_lag1",  "noticias_lm_ratio_lag1"
)
for (col in cols_mod07) {
  disponible <- ifelse(col %in% names(maestro), "[OK]   ", "[FALTA]")
  cat(glue("  {disponible} {col}\n"))
}

cat(glue("\nArchivo generado: {RUTA_MAESTRO}\n"))
cat(strrep("=", 70), "\n")
cat("Modulo 06 completado. Siguiente paso: 07_statistical_analysis.R\n")

# -----------------------------------------------------------------------------
# FIN DEL MÓDULO 06
# -----------------------------------------------------------------------------