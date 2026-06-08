# ============================================================
# MÓDULO 02: Extracción de datos de Reddit
# Archivo: 02_reddit_extraction.R
# Input:   data/config_global.RData
# Output:  data/raw/reddit_completo.csv
#          data/raw/reddit_resumen.csv
#          data/processed/cobertura_reddit.csv
# ============================================================

# ── 1. Carga de configuración y librerías ───────────────────
load("data/config_global.RData")

library(httr)
library(jsonlite)
library(dplyr)
library(readr)
library(stringr)
library(tibble)

# ── 2. Constantes ───────────────────────────────────────────
UA        <- "TFG_BIA_UV/1.0 (Universitat de Valencia, academic)"
PAUSA_OK  <- 2    # segundos entre peticiones normales
PAUSA_429 <- 65   # segundos de espera si Reddit responde 429
MAX_POSTS <- 100  # máximo de posts por query (límite de la API)

# ── 3. Funciones auxiliares ─────────────────────────────────

# Extrae una columna del dataframe tolerando que pueda llamarse
# "title" o "data.title" según la versión de jsonlite
gc <- function(df, nombre) {
  for (cn in c(paste0("data.", nombre), nombre)) {
    if (cn %in% names(df) && !all(is.na(df[[cn]]))) return(df[[cn]])
  }
  rep(NA_character_, nrow(df))
}

gc_num <- function(df, nombre) {
  suppressWarnings(as.numeric(gc(df, nombre)))
}

# Limpia el texto crudo de Reddit
limpiar_texto <- function(x) {
  x |>
    str_replace_all("https?://\\S+",              "") |>
    str_replace_all("r/\\w+|u/\\w+",              "") |>
    str_replace_all("\\$[A-Z]{1,5}\\b",           "") |>
    str_replace_all("[^a-zA-Z0-9\\s'.,!?\\-]",    " ") |>
    str_squish()
}

# ── 4. Función principal de extracción ──────────────────────
extraer_posts <- function(ticker, subreddit, query) {
  
  url <- sprintf(
    paste0("https://www.reddit.com/r/%s/search.json",
           "?q=%s&restrict_sr=1&sort=new&limit=%d&t=year"),
    subreddit,
    URLencode(query, reserved = TRUE),
    MAX_POSTS
  )
  
  Sys.sleep(PAUSA_OK)
  
  # Petición HTTP
  resp <- tryCatch(
    GET(url, user_agent(UA), timeout(30)),
    error = function(e) {
      cat(sprintf("✗ Error de red: %s\n", e$message))
      NULL
    }
  )
  if (is.null(resp)) return(NULL)
  
  # Gestión de códigos HTTP
  codigo <- status_code(resp)
  if (codigo == 429) {
    cat(sprintf("⚠ Rate limit (429). Esperando %ds...", PAUSA_429))
    Sys.sleep(PAUSA_429)
    resp <- tryCatch(
      GET(url, user_agent(UA), timeout(30)),
      error = function(e) NULL
    )
    if (is.null(resp) || status_code(resp) != 200) return(NULL)
  } else if (codigo != 200) {
    cat(sprintf("✗ HTTP %d\n", codigo))
    return(NULL)
  }
  
  # Lectura del cuerpo de la respuesta
  texto_resp <- tryCatch(
    content(resp, as = "text", encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(texto_resp) || nchar(texto_resp) < 10) return(NULL)
  
  # Parseo del JSON
  datos <- tryCatch(
    fromJSON(texto_resp, flatten = TRUE),
    error = function(e) {
      cat(sprintf("✗ Error JSON: %s\n", e$message))
      NULL
    }
  )
  if (is.null(datos)) return(NULL)
  
  # Extraemos el dataframe de posts
  ch <- datos$data$children
  if (is.null(ch) || nrow(ch) == 0) {
    cat("→ respuesta vacía\n")
    return(NULL)
  }
  
  # Seleccionamos solo las columnas que necesitamos
  # (evita fallos por list-columns como richtext, awards, etc.)
  cols_quiero <- c("data.title", "data.selftext", "data.score",
                   "data.created_utc", "data.permalink", "data.num_comments")
  cols_ok <- intersect(cols_quiero, names(ch))
  
  if (length(cols_ok) == 0) {
    cat("✗ Sin columnas esperadas\n")
    return(NULL)
  }
  
  posts_df <- tryCatch(
    as_tibble(ch[, cols_ok, drop = FALSE]),
    error = function(e) {
      cat(sprintf("✗ as_tibble: %s\n", e$message))
      NULL
    }
  )
  if (is.null(posts_df) || nrow(posts_df) == 0) {
    cat("→ tibble vacío\n")
    return(NULL)
  }
  
  # Construimos el resultado final
  resultado <- tibble(
    ticker     = ticker,
    subreddit  = subreddit,
    keyword    = query,
    tipo       = "post",
    titulo     = gc(posts_df, "title"),
    cuerpo     = gc(posts_df, "selftext"),
    score      = gc_num(posts_df, "score"),
    n_comments = gc_num(posts_df, "num_comments"),
    created    = gc_num(posts_df, "created_utc"),
    permalink  = gc(posts_df, "permalink")
  ) |>
    mutate(
      date = as.Date(
        as.POSIXct(created, origin = "1970-01-01", tz = "UTC")
      ),
      cuerpo = case_when(
        is.na(cuerpo)         ~ "",
        cuerpo == "[removed]" ~ "",
        cuerpo == "[deleted]" ~ "",
        TRUE                  ~ cuerpo
      ),
      texto = str_squish(paste(titulo, cuerpo)),
      url   = ifelse(
        !is.na(permalink),
        paste0("https://reddit.com", permalink),
        NA_character_
      )
    ) |>
    filter(
      !is.na(date),
      date >= FECHA_INICIO,
      date <= FECHA_FIN,
      nchar(texto) >= 15
    ) |>
    select(ticker, date, tipo, texto, titulo,
           subreddit, keyword, score, n_comments, url)
  
  return(resultado)
}

# ── 5. Verificación rápida antes del bucle ──────────────────
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("MÓDULO 02: Extracción Reddit\n")
cat(sprintf("Período: %s → %s\n",
            as.character(FECHA_INICIO), as.character(FECHA_FIN)))
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n")

cat("Verificando conexión con NVDA / r/stocks...\n")
test <- extraer_posts("NVDA", "stocks", "NVDA")

if (!is.null(test) && nrow(test) > 0) {
  cat(sprintf("Conexión OK — %d posts de prueba\n\n", nrow(test)))
} else {
  stop("El test falló. Revisa la conexión a Internet antes de continuar.")
}

# ── 6. Bucle principal de extracción ────────────────────────
todos_los_datos <- list()
contador        <- 0

for (ticker in TICKERS) {
  
  cat(sprintf("\n[%s — %s]\n", ticker, EMPRESA_NOMBRES[ticker]))
  
  for (subreddit in SUBREDDITS) {
    for (query in REDDIT_QUERIES[[ticker]]) {
      
      contador <- contador + 1
      cat(sprintf("  [%02d] r/%-14s | %-25s ... ",
                  contador, subreddit, query))
      
      datos <- extraer_posts(ticker, subreddit, query)
      
      if (!is.null(datos) && nrow(datos) > 0) {
        todos_los_datos[[length(todos_los_datos) + 1]] <- datos
        cat(sprintf("✓ %d posts\n", nrow(datos)))
      } else {
        cat("0\n")
      }
    }
  }
  
  # Guardado incremental al terminar cada empresa
  # Si R se cuelga a mitad, los datos no se pierden
  if (length(todos_los_datos) > 0) {
    parcial <- bind_rows(todos_los_datos)
    write_csv(parcial,
              sprintf("data/raw/reddit_parcial_%s.csv", ticker))
    cat(sprintf("  → Parcial guardado: %d registros acumulados\n",
                nrow(parcial)))
  }
}

# ── 7. Consolidación final ───────────────────────────────────
cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Consolidando datos...\n")

if (length(todos_los_datos) == 0) {
  stop("Sin datos. Revisa la conexión y vuelve a ejecutar.")
}

reddit_raw <- bind_rows(todos_los_datos)

reddit_limpio <- reddit_raw |>
  distinct(url, .keep_all = TRUE) |>
  mutate(texto = limpiar_texto(texto)) |>
  filter(nchar(texto) >= 15) |>
  arrange(ticker, date)

# ── 8. Resumen y cobertura ───────────────────────────────────
resumen <- reddit_limpio |>
  group_by(ticker, subreddit) |>
  summarise(
    n_posts        = n(),
    dias_cubiertos = n_distinct(date),
    score_medio    = round(mean(score, na.rm = TRUE), 1),
    .groups = "drop"
  )

precios_ref <- read_csv("data/processed/precios_historicos.csv",
                        show_col_types = FALSE)

cobertura <- reddit_limpio |>
  group_by(ticker) |>
  summarise(dias_reddit = n_distinct(date), .groups = "drop") |>
  left_join(
    precios_ref |>
      group_by(ticker) |>
      summarise(dias_bolsa = n()),
    by = "ticker"
  ) |>
  mutate(pct_cobertura = round(dias_reddit / dias_bolsa * 100, 1))

cat(sprintf("\nPosts brutos:   %d\n", nrow(reddit_raw)))
cat(sprintf("Tras limpiar:   %d\n", nrow(reddit_limpio)))
cat(sprintf("Rango fechas:   %s → %s\n",
            as.character(min(reddit_limpio$date)),
            as.character(max(reddit_limpio$date))))

cat("\n--- Posts por empresa y subreddit ---\n")
print(resumen, n = Inf)

cat("\n--- Cobertura temporal ---\n")
print(cobertura)

# ── 9. Guardado ──────────────────────────────────────────────
write_csv(reddit_limpio, "data/raw/reddit_completo.csv")
write_csv(resumen,       "data/raw/reddit_resumen.csv")
write_csv(cobertura,     "data/processed/cobertura_reddit.csv")

cat("\n✓ Guardado: data/raw/reddit_completo.csv\n")
cat(sprintf("  Total posts: %d | Empresas: %d\n",
            nrow(reddit_limpio), n_distinct(reddit_limpio$ticker)))
cat("✓ MÓDULO 02 COMPLETADO.\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("Siguiente paso: ejecutar 03_news_scraping.R\n")



