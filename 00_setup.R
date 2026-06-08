# Establece el directorio del proyecto como working directory
# setwd("/ruta/a/tu/proyecto")   # <-- descomenta y ajusta

# Verifica que estás donde quieres estar
getwd()


# ============================================================
# MÓDULO 00: Setup global del proyecto
# TFG: Análisis comparativo de sentimiento en el S&P 500
# Universitat de València — Grado BIA 2025-26
# Autor: Gerard Ferrando Ballester
# ============================================================

# --- Verificación de versión de R ---
# Necesitas R >= 4.1.0. Compruébalo aquí:
cat("Versión de R:", R.version.string, "\n")
# Si tienes una versión antigua, descarga la última en https://cran.r-project.org/

# --- 1. Instalación de paquetes (solo la primera vez) ---
paquetes_necesarios <- c(
  # Datos financieros
  "quantmod",        # Precios históricos desde Yahoo Finance
  "zoo",             # Series temporales con rolling windows
  "tseries",         # Tests ADF, KPSS de estacionariedad
  
  # NLP y texto
  "tidytext",        # Tokenización y análisis de sentimiento (tidy)
  "textdata",        # Diccionarios AFINN, NRC, Bing, Loughran-McDonald
  "SnowballC",       # Stemming (opcional, no lo usamos pero útil tener)
  
  # Extracción de datos
  "RedditExtractoR", # API pública de Reddit
  "rvest",           # Web scraping
  "httr",            # Peticiones HTTP avanzadas
  "jsonlite",        # Parseo de JSON (útil para APIs)
  
  # Manipulación de datos
  "dplyr",           # Verbos de transformación de datos
  "tidyr",           # Pivot, gather, spread
  "purrr",           # Programación funcional (map, reduce)
  "stringr",         # Manipulación de cadenas de texto
  "lubridate",       # Manejo de fechas
  "readr",           # Lectura/escritura CSV rápida
  "tibble",          # Tibbles (dataframes mejorados)
  
  # Análisis estadístico
  "lmtest",          # Test de Granger y tests de hipótesis
  "sandwich",        # Errores estándar robustos (HC) para regresiones
  "car",             # Variance Inflation Factor y otros diagnósticos
  "rugarch",         # Modelos GARCH (para el análisis avanzado)
  
  # Visualización
  "ggplot2",         # Gráficos
  "scales",          # Formato de ejes en ggplot2
  "corrplot",        # Matrices de correlación visuales
  "gridExtra",       # Combinar múltiples gráficos ggplot2
  "RColorBrewer"     # Paletas de colores para gráficos
)

# Instala solo los que falten (no reinstala los que ya tienes)
paquetes_faltantes <- paquetes_necesarios[
  !paquetes_necesarios %in% installed.packages()[, "Package"]
]

if (length(paquetes_faltantes) > 0) {
  cat("Instalando", length(paquetes_faltantes), "paquetes:\n")
  cat(paste("-", paquetes_faltantes, collapse = "\n"), "\n\n")
  install.packages(paquetes_faltantes, 
                   dependencies = TRUE,
                   repos = "https://cloud.r-project.org/")
} else {
  cat("Todos los paquetes ya están instalados.\n")
}

# --- 2. Carga de paquetes ---
# suppressPackageStartupMessages silencia los mensajes de carga
# (no afecta al funcionamiento)
suppressPackageStartupMessages(
  invisible(lapply(paquetes_necesarios, library, character.only = TRUE))
)

cat("Paquetes cargados correctamente.\n\n")

# --- 3. Descarga de diccionarios de sentimiento ---
# IMPORTANTE: La primera vez que ejecutes esto, R te pedirá
# confirmación para descargar los diccionarios.
# Escribe 1 (o "Yes") cuando te lo pregunte en la consola.
cat("Descargando diccionarios de sentimiento (solo la primera vez)...\n")

# AFINN: puntuaciones de -5 a +5
afinn_test <- tryCatch(
  get_sentiments("afinn"),
  error = function(e) {
    cat("Error AFINN:", e$message, "\n")
    NULL
  }
)
if (!is.null(afinn_test)) cat("  ✓ AFINN:", nrow(afinn_test), "palabras\n")

# Bing: positivo / negativo binario
bing_test <- tryCatch(
  get_sentiments("bing"),
  error = function(e) {
    cat("Error Bing:", e$message, "\n")
    NULL
  }
)
if (!is.null(bing_test)) cat("  ✓ Bing:", nrow(bing_test), "palabras\n")

# NRC: 8 emociones de Plutchik + positivo/negativo
nrc_test <- tryCatch(
  get_sentiments("nrc"),
  error = function(e) {
    cat("Error NRC:", e$message, "\n")
    NULL
  }
)
if (!is.null(nrc_test)) cat("  ✓ NRC:", nrow(nrc_test), "palabras\n")

# Loughran-McDonald: diccionario específico para texto financiero
# (la gran mejora respecto al plan original)
loughran_test <- tryCatch(
  get_sentiments("loughran"),
  error = function(e) {
    cat("Error Loughran:", e$message, "\n")
    NULL
  }
)
if (!is.null(loughran_test)) cat("Loughran-McDonald:", 
                                 nrow(loughran_test), "palabras\n")

# --- 4. Parámetros globales del proyecto ---
# Todo lo que configure aquí se usará en todos los módulos.
# Solo tienes que cambiarlo en un sitio si quieres modificarlo.

TICKERS <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")

EMPRESA_NOMBRES <- c(
  AAPL  = "Apple",
  MSFT  = "Microsoft",
  NVDA  = "Nvidia",
  AMZN  = "Amazon",
  META  = "Meta",
  GOOGL = "Alphabet"
)

# Términos de búsqueda para Reddit, uno por empresa
REDDIT_QUERIES <- list(
  AAPL  = c("Apple stock", "AAPL", "Apple earnings"),
  MSFT  = c("Microsoft stock", "MSFT", "Azure earnings"),
  NVDA  = c("Nvidia stock", "NVDA", "Nvidia GPU AI"),
  AMZN  = c("Amazon stock", "AMZN", "AWS earnings"),
  META  = c("Meta stock", "META", "Facebook earnings"),
  GOOGL = c("Google stock", "GOOGL", "Alphabet earnings")
)

# Período de análisis: todo el año 2025 y hasta hoy
FECHA_INICIO <- as.Date("2025-01-01")
FECHA_FIN    <- Sys.Date()   # hoy, 2026-05-28

# Subreddits a rastrear
SUBREDDITS <- c("stocks", "investing", "wallstreetbets", "StockMarket")

# --- 5. Creación de directorios ---
dirs_necesarios <- c("data/raw", "data/processed", "figuras", "resultados")

for (d in dirs_necesarios) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

cat("\n✓ Directorios creados:\n")
cat(paste("  -", dirs_necesarios, collapse = "\n"), "\n")

# --- 6. Guardar configuración global en un .RData ---
# Así puedes cargar estos parámetros fácilmente desde otros módulos
save(TICKERS, EMPRESA_NOMBRES, REDDIT_QUERIES,
     FECHA_INICIO, FECHA_FIN, SUBREDDITS,
     file = "data/config_global.RData")

cat("\nConfiguración guardada en data/config_global.RData\n")
cat("MÓDULO 00 COMPLETADO.\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Período de análisis:", as.character(FECHA_INICIO),
    "→", as.character(FECHA_FIN), "\n")
cat("Empresas:", paste(TICKERS, collapse = ", "), "\n")

