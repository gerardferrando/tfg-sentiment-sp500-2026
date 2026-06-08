# ============================================================
# MÓDULO 03: Scraping de noticias — versión FINAL
# Archivo: 03_news_scraping.R
# Fuentes: Marketaux (histórico anual) + Yahoo RSS (reciente)
# ============================================================

load("data/config_global.RData")

library(httr); library(xml2); library(dplyr)
library(readr); library(stringr); library(purrr)
library(tibble); library(lubridate); library(jsonlite)

# Introduce aquí tu API key de Marketaux (https://www.marketaux.com)
# MARKETAUX_KEY <- "TU_API_KEY_AQUI"
MARKETAUX_KEY <- Sys.getenv("MARKETAUX_API_KEY")  # define con variable de entorno

UA <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36"

# ── Limpieza de texto ────────────────────────────────────────
limpiar_noticia <- function(x) {
  x |>
    str_replace_all("<[^>]+>",       " ") |>
    str_replace_all("&amp;",         "&") |>
    str_replace_all("&lt;",          "<") |>
    str_replace_all("&gt;",          ">") |>
    str_replace_all("https?://\\S+", "") |>
    str_squish()
}

# ── Parseo de fechas RSS ─────────────────────────────────────
parsear_fecha_rss <- function(f) {
  tryCatch({
    f <- sub("^[A-Za-z]+,\\s+", "", trimws(f))
    f <- sub("\\s+[+-][0-9]{4}$", "", f)
    as.Date(dmy_hms(f, tz = "UTC"))
  }, error = function(e) as.Date(NA))
}

# ============================================================
# FUENTE 1: Marketaux — histórico mayo 2025 – mayo 2026
# Free plan: 3 artículos/petición → paginamos 4 páginas
# 4 páginas × 3 períodos × 6 tickers = 72 llamadas (< 100/día)
# ============================================================
scraping_marketaux <- function(ticker) {
  
  tramos <- list(
    c(as.character(FECHA_INICIO), "2025-08-31"),
    c("2025-09-01",               "2025-12-31"),
    c("2026-01-01",               as.character(FECHA_FIN))
  )
  
  N_PAGINAS <- 4   # páginas por tramo (ajustar si se acercan a 100 llamadas/día)
  resultados <- list()
  
  for (tramo in tramos) {
    desde <- tramo[1]
    hasta <- tramo[2]
    
    for (pagina in 1:N_PAGINAS) {
      
      url <- paste0(
        "https://api.marketaux.com/v1/news/all",
        "?symbols=",          ticker,
        "&published_after=",  desde,
        "&published_before=", hasta,
        "&language=en",
        "&limit=3",
        "&page=",             pagina,
        "&api_token=",        MARKETAUX_KEY
      )
      
      Sys.sleep(1.5)
      
      tryCatch({
        resp <- GET(url, timeout(30))
        
        if (status_code(resp) != 200) next
        
        raw   <- content(resp, as = "text", encoding = "UTF-8")
        datos <- fromJSON(raw, flatten = TRUE)
        
        if (is.null(datos$data) || nrow(datos$data) == 0) break
        
        df <- datos$data
        
        # Columnas que puede devolver Marketaux
        get_col <- function(col) {
          if (col %in% names(df)) df[[col]]
          else rep(NA_character_, nrow(df))
        }
        
        batch <- tibble(
          ticker      = ticker,
          titulo      = get_col("title"),
          cuerpo      = get_col("description"),
          date        = as.Date(substr(get_col("published_at"), 1, 10)),
          url_noticia = get_col("url"),
          sitio       = get_col("source"),
          fuente      = "marketaux"
        ) |>
          mutate(
            texto = limpiar_noticia(paste(
              ifelse(is.na(titulo), "", titulo),
              ifelse(is.na(cuerpo) | cuerpo == "", "", cuerpo),
              sep = ". "
            ))
          ) |>
          filter(!is.na(date), date >= FECHA_INICIO,
                 date <= FECHA_FIN, nchar(texto) > 20) |>
          select(ticker, date, titulo, texto, url_noticia, sitio, fuente)
        
        if (nrow(batch) > 0)
          resultados[[length(resultados) + 1]] <- batch
        
        # Si esta página vino vacía, no hace falta pedir más
        if (nrow(datos$data) < 3) break
        
      }, error = function(e) {
        cat(sprintf("    ✗ Error (tramo %s pág %d): %s\n",
                    desde, pagina, e$message))
      })
    }
  }
  
  if (length(resultados) == 0) return(NULL)
  bind_rows(resultados)
}

# ============================================================
# FUENTE 2: Yahoo Finance RSS — últimas 20 noticias por ticker
# ============================================================
scraping_yahoo_rss <- function(ticker) {
  
  url <- sprintf(
    "https://feeds.finance.yahoo.com/rss/2.0/headline?s=%s&region=US&lang=en-US",
    ticker
  )
  
  tryCatch({
    Sys.sleep(1.5)
    
    raw_xml <- content(GET(url, user_agent("Mozilla/5.0"), timeout(15)),
                       as = "text", encoding = "UTF-8")
    pagina  <- read_xml(raw_xml)
    items   <- xml_find_all(pagina, ".//item")
    if (length(items) == 0) return(NULL)
    
    xt <- function(node, path) {
      n <- xml_find_first(node, path)
      if (is.na(n)) return(NA_character_)
      xml_text(n)
    }
    
    tibble(
      ticker      = ticker,
      titulo      = map_chr(items, ~xt(.x, "title")),
      descripcion = map_chr(items, ~xt(.x, "description")),
      fecha_raw   = map_chr(items, ~xt(.x, "pubDate")),
      url_noticia = map_chr(items, ~xt(.x, "link")),
      sitio       = "yahoo",
      fuente      = "yahoo_rss"
    ) |>
      mutate(
        date  = map(fecha_raw, parsear_fecha_rss) |>
          unlist() |> as.Date(origin = "1970-01-01"),
        texto = limpiar_noticia(paste(
          ifelse(is.na(titulo), "", titulo),
          ifelse(is.na(descripcion), "", descripcion),
          sep = ". "
        ))
      ) |>
      filter(!is.na(date), date >= FECHA_INICIO,
             date <= FECHA_FIN, nchar(texto) > 20) |>
      select(ticker, date, titulo, texto, url_noticia, sitio, fuente)
    
  }, error = function(e) {
    cat(sprintf("    ✗ RSS: %s\n", e$message))
    NULL
  })
}

# ============================================================
# VERIFICACIÓN
# ============================================================
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("MÓDULO 03: Scraping de noticias\n")
cat(sprintf("Período: %s → %s\n",
            as.character(FECHA_INICIO), as.character(FECHA_FIN)))
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n")

cat("Verificando Marketaux con AAPL (tramo reciente)...\n")
test_mx <- scraping_marketaux("AAPL")

if (!is.null(test_mx) && nrow(test_mx) > 0) {
  cat(sprintf("Marketaux OK — %d artículos | %s → %s\n\n",
              nrow(test_mx),
              as.character(min(test_mx$date)),
              as.character(max(test_mx$date))))
} else {
  stop("Marketaux falla. Comprueba MARKETAUX_KEY.")
}

# ============================================================
# BUCLE PRINCIPAL
# ============================================================
noticias_lista <- list()

for (ticker in TICKERS) {
  
  empresa <- EMPRESA_NOMBRES[ticker]
  cat(sprintf("[%s — %s]\n", ticker, empresa))
  
  # Fuente 1: Marketaux
  cat("  Marketaux   ... ")
  mx <- scraping_marketaux(ticker)
  if (!is.null(mx) && nrow(mx) > 0) {
    noticias_lista[[length(noticias_lista) + 1]] <- mx
    cat(sprintf("✓ %d artículos (%s → %s)\n",
                nrow(mx),
                as.character(min(mx$date)),
                as.character(max(mx$date))))
  } else {
    cat("0\n")
  }
  
  # Fuente 2: Yahoo RSS
  cat("  Yahoo RSS   ... ")
  rss <- scraping_yahoo_rss(ticker)
  if (!is.null(rss) && nrow(rss) > 0) {
    noticias_lista[[length(noticias_lista) + 1]] <- rss
    cat(sprintf("%d artículos\n", nrow(rss)))
  } else {
    cat("0\n")
  }
  
  cat("\n")
  Sys.sleep(3)
}

# ============================================================
# CONSOLIDACIÓN
# ============================================================
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

if (length(noticias_lista) == 0) stop("Sin datos.")

noticias_raw <- bind_rows(noticias_lista)

noticias_limpias <- noticias_raw |>
  distinct(ticker, titulo, .keep_all = TRUE) |>
  mutate(texto = limpiar_noticia(texto)) |>
  filter(!is.na(date), nchar(texto) > 20) |>
  arrange(ticker, date)

resumen_noticias <- noticias_limpias |>
  group_by(ticker, fuente) |>
  summarise(n = n(), dias = n_distinct(date), .groups = "drop")

precios_ref <- read_csv("data/processed/precios_historicos.csv",
                        show_col_types = FALSE)

cobertura_noticias <- noticias_limpias |>
  group_by(ticker) |>
  summarise(dias_noticias = n_distinct(date), .groups = "drop") |>
  left_join(
    precios_ref |> group_by(ticker) |> summarise(dias_bolsa = n()),
    by = "ticker"
  ) |>
  mutate(pct = round(dias_noticias / dias_bolsa * 100, 1))

cat(sprintf("Brutos:    %d\n", nrow(noticias_raw)))
cat(sprintf("Limpios:   %d\n", nrow(noticias_limpias)))
cat(sprintf("Fechas:    %s → %s\n",
            as.character(min(noticias_limpias$date, na.rm = TRUE)),
            as.character(max(noticias_limpias$date, na.rm = TRUE))))
cat("\n--- Por empresa y fuente ---\n")
print(resumen_noticias, n = Inf)
cat("\n--- Cobertura ---\n")
print(cobertura_noticias)

write_csv(noticias_limpias,   "data/raw/noticias_completas.csv")
write_csv(resumen_noticias,   "data/raw/noticias_resumen.csv")
write_csv(cobertura_noticias, "data/processed/cobertura_noticias.csv")

cat("\nGuardado: data/raw/noticias_completas.csv\n")
cat(sprintf("  Total: %d noticias | %d empresas\n",
            nrow(noticias_limpias), n_distinct(noticias_limpias$ticker)))
cat("MÓDULO 03 COMPLETADO.\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Abre el nuevo chat para los Módulos 04-08\n")






noticias <- read_csv("data/raw/noticias_completas.csv", show_col_types=FALSE)

# Verificación 1: muestra aleatoria de 5 artículos
cat("=== MUESTRA ALEATORIA ===\n")
noticias |> slice_sample(n=5) |>
  select(ticker, date, fuente, titulo) |>
  print()

# Verificación 2: distribución temporal
cat("\n=== DISTRIBUCIÓN POR MES ===\n")
noticias |>
  mutate(mes = format(date, "%Y-%m")) |>
  count(mes) |> print()

# Verificación 3: artículos más recientes y más antiguos
cat("\n5 más recientes:\n")
noticias |> arrange(desc(date)) |> select(ticker,date,titulo) |> head(5) |> print()
cat("\n5 más antiguos:\n")
noticias |> arrange(date) |> select(ticker,date,titulo) |> head(5) |> print()

# Verificación 4: textos muy cortos (posible problema de extracción)
cat("\nTextós con < 50 chars (posibles problemas):\n")
noticias |> filter(nchar(texto) < 50) |>
  select(ticker, date, texto) |> print()




