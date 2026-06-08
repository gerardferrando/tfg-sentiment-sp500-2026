# ============================================================
# MÓDULO 01: Descarga y procesamiento de precios históricos
# Fuente: Yahoo Finance vía quantmod
# Output: data/processed/precios_historicos.csv
#         data/processed/estadisticas_precios.csv
# ============================================================

# Cargamos la configuración global del módulo 00
load("data/config_global.RData")

# Cargamos los paquetes necesarios para este módulo
library(quantmod)
library(dplyr)
library(readr)
library(purrr)
library(lubridate)

# ============================================================
# FUNCIÓN: descargar_precios()
# Descarga OHLCV de un ticker y calcula retornos
# ============================================================
descargar_precios <- function(ticker, fecha_inicio, fecha_fin) {
  
  cat("Descargando:", ticker, "...")
  
  tryCatch({
    # getSymbols descarga y asigna en el entorno global automáticamente
    # quiet = TRUE suprime los mensajes de descarga
    getSymbols(
      ticker,
      src         = "yahoo",
      from        = fecha_inicio,
      to          = fecha_fin,
      auto.assign = TRUE,
      warnings    = FALSE
    )
    
    # Recuperamos el objeto xts que quantmod acaba de crear
    datos_xts <- get(ticker)
    
    # Convertimos de xts a dataframe tidy
    datos_df <- datos_xts |>
      as.data.frame() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(
        date   = as.Date(date),
        ticker = ticker
      )
    
    # Renombramos las columnas al formato estándar
    # quantmod genera nombres como "AAPL.Open", "AAPL.Close", etc.
    colnames(datos_df) <- c(
      "date", "open", "high", "low",
      "close", "volume", "adj_close", "ticker"
    )
    
    # --- Cálculo de métricas financieras ---
    datos_df <- datos_df |>
      arrange(date) |>
      mutate(
        # Log-retorno: ln(P_t / P_{t-1})
        # Usamos adj_close (precio ajustado por dividendos y splits)
        log_return = log(adj_close / lag(adj_close)),
        
        # Retorno simple (para referencia)
        simple_return = (adj_close - lag(adj_close)) / lag(adj_close),
        
        # Retorno absoluto: proxy de volatilidad realizada
        abs_return = abs(log_return),
        
        # Retorno al cuadrado: otro proxy de volatilidad (usado en GARCH)
        sq_return = log_return^2,
        
        # Dirección del mercado:
        #  1 = subida  (retorno > +0.1%)
        # -1 = bajada  (retorno < -0.1%)
        #  0 = plano
        direccion = case_when(
          log_return >  0.001 ~  1L,
          log_return < -0.001 ~ -1L,
          TRUE                ~  0L
        ),
        
        # Retornos rezagados (para los modelos de regresión)
        log_return_lag1 = lag(log_return, 1),
        log_return_lag2 = lag(log_return, 2),
        log_return_lag3 = lag(log_return, 3),
        
        # Variable de día de la semana (el lunes puede tener efecto)
        dia_semana = weekdays(date),
        es_lunes   = (dia_semana == "Monday"),
        
        # Trimestre fiscal (para controlar efectos de earnings)
        trimestre = quarter(date),
        mes       = month(date),
        
        # Semana del año (para efectos estacionales)
        semana_anio = week(date)
      )
    
    # Quitamos la primera fila (no tiene log_return porque no hay día anterior)
    datos_df <- datos_df |> filter(!is.na(log_return))
    
    cat(" ✓", nrow(datos_df), "días\n")
    return(datos_df)
    
  }, error = function(e) {
    cat(" ✗ ERROR:", e$message, "\n")
    # Devolvemos NULL para que purrr::map lo gestione limpiamente
    return(NULL)
  })
}

# ============================================================
# DESCARGA DE TODOS LOS TICKERS
# ============================================================
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Descargando precios de Yahoo Finance...\n")
cat("Período:", as.character(FECHA_INICIO), "→",
    as.character(FECHA_FIN), "\n\n")

# Descargamos todos con un pequeño delay entre tickers
# para no saturar la API de Yahoo
precios_lista <- list()
for (ticker in TICKERS) {
  precios_lista[[ticker]] <- descargar_precios(ticker, FECHA_INICIO, FECHA_FIN)
  Sys.sleep(0.5)  # Medio segundo entre descargas
}

# Verificamos que todos descargaron correctamente
tickers_fallidos <- names(precios_lista)[sapply(precios_lista, is.null)]

if (length(tickers_fallidos) > 0) {
  cat("\n Fallaron estos tickers:", paste(tickers_fallidos, collapse = ", "), "\n")
  cat("  Reintentando en 10 segundos...\n")
  Sys.sleep(10)
  
  for (t in tickers_fallidos) {
    precios_lista[[t]] <- descargar_precios(t, FECHA_INICIO, FECHA_FIN)
  }
}

# Combinamos todos en un único dataframe largo (formato tidy)
precios_todos <- bind_rows(precios_lista)

cat("\nTotal de filas descargadas:", nrow(precios_todos), "\n")
cat("Empresas con datos:", 
    length(unique(precios_todos$ticker)), "/", length(TICKERS), "\n")

# ============================================================
# ESTADÍSTICOS DESCRIPTIVOS
# ============================================================
estadisticas_precios <- precios_todos |>
  group_by(ticker) |>
  summarise(
    n_dias           = n(),
    retorno_medio    = round(mean(log_return, na.rm = TRUE), 5),
    volatilidad_sd   = round(sd(log_return, na.rm = TRUE), 5),
    retorno_max      = round(max(log_return, na.rm = TRUE), 4),
    retorno_min      = round(min(log_return, na.rm = TRUE), 4),
    skewness         = round(
      mean((log_return - mean(log_return, na.rm=TRUE))^3, na.rm=TRUE) /
        sd(log_return, na.rm=TRUE)^3, 3),
    kurtosis         = round(
      mean((log_return - mean(log_return, na.rm=TRUE))^4, na.rm=TRUE) /
        sd(log_return, na.rm=TRUE)^4, 3),
    pct_dias_positivos = round(
      mean(log_return > 0, na.rm = TRUE) * 100, 1),
    precio_inicial   = round(first(adj_close), 2),
    precio_final     = round(last(adj_close), 2),
    rentabilidad_anual = round(
      (last(adj_close) / first(adj_close) - 1) * 100, 1),
    .groups = "drop"
  ) |>
  mutate(empresa = EMPRESA_NOMBRES[ticker]) |>
  select(empresa, ticker, everything())

cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ESTADÍSTICOS DESCRIPTIVOS DE PRECIOS (2025)\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
print(estadisticas_precios, n = Inf)

# ============================================================
# GUARDADO DE RESULTADOS
# ============================================================
write_csv(precios_todos,        "data/processed/precios_historicos.csv")
write_csv(estadisticas_precios, "data/processed/estadisticas_precios.csv")

cat("\n Guardado: data/processed/precios_historicos.csv\n")
cat("Guardado: data/processed/estadisticas_precios.csv\n")

# ============================================================
# GRÁFICO DE DIAGNÓSTICO: precios normalizados (base 100)
# ============================================================
cat("\nGenerando gráfico de diagnóstico...\n")

precios_norm <- precios_todos |>
  group_by(ticker) |>
  mutate(precio_norm = (adj_close / first(adj_close)) * 100) |>
  ungroup()

grafico_precios <- ggplot(precios_norm,
                          aes(x = date, y = precio_norm,
                              color = ticker)) +
  geom_line(linewidth = 0.7, alpha = 0.85) +
  geom_hline(yintercept = 100, linetype = "dashed",
             color = "grey50", linewidth = 0.5) +
  scale_color_brewer(palette = "Set1", name = "Empresa") +
  scale_y_continuous(labels = scales::label_number(suffix = "")) +
  labs(
    title    = "Figura A2. Evolución del precio ajustado normalizado (Base = 100)",
    subtitle = "S&P 500 — Top 6 por capitalización | Enero–Diciembre 2025",
    x        = NULL,
    y        = "Precio normalizado (base 100 = 1 ene 2025)",
    caption  = "Fuente: Yahoo Finance vía quantmod. Elaboración propia."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title   = element_text(face = "bold"),
    legend.position = "right"
  )

# Guardamos la figura en alta resolución
ggsave("figuras/fig_a2_precios_normalizados.png",
       grafico_precios,
       width = 12, height = 6, dpi = 300)

cat("Figura guardada: figuras/fig_a2_precios_normalizados.png\n")

# Mostramos también en pantalla
print(grafico_precios)

cat("\n MÓDULO 01 COMPLETADO.\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Siguiente paso: ejecutar 02_reddit_extraction.R\n")


df_check <- read_csv("data/processed/precios_historicos.csv")
nrow(df_check)       
n_distinct(df_check$ticker)  
