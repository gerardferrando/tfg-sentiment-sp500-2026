# =============================================================================
# TFG: ANÁLISIS DE SENTIMIENTO EN EL S&P 500
# Grado en Inteligencia y Analítica de Negocios — Universitat de València
# =============================================================================
# MÓDULO 04: PREPROCESAMIENTO DE TEXTO
# =============================================================================
# Objetivo:
#   Transformar los textos en bruto (posts de Reddit y artículos de noticias)
#   en una colección de tokens limpios y filtrados, listos para el análisis
#   léxico de sentimiento del Módulo 05.
#
# Pipeline aplicado:
#   1. Carga de datos en bruto y configuración global
#   2. Limpieza de texto previo a la tokenización
#      (URLs, menciones, caracteres especiales, normalización a minúsculas)
#   3. Tokenización con unnest_tokens() de {tidytext}
#      (una fila = un token, conservando metadatos de origen)
#   4. Eliminación de stopwords estándar en inglés ({tidytext} / {stopwords})
#   5. Eliminación de stopwords financieras custom
#      (términos genéricos del dominio bursátil que no aportan señal afectiva)
#   6. Filtros adicionales: números, tokens de longitud <= 2, URLs residuales
#   7. Estadísticos descriptivos del corpus tokenizado
#   8. Guardado de los datasets de tokens procesados
#
# Decisiones metodológicas:
#   - SIN stemming ni lematización: preservamos la forma exacta de las palabras
#     para maximizar la cobertura de los diccionarios léxicos (AFINN, Bing,
#     NRC, Loughran-McDonald), que están indexados por la forma original.
#   - Tokenización a nivel de palabra (token = "words"): compatible con todos
#     los diccionarios de sentimiento que se utilizarán en el Módulo 05.
#   - Se combina título + cuerpo del texto para maximizar la información
#     disponible, especialmente en noticias donde el título resume la carga
#     semántica principal.
#
# Outputs generados:
#   data/processed/reddit_tokens.csv   — tokens de posts de Reddit
#   data/processed/noticias_tokens.csv — tokens de artículos de noticias
#
# Período de análisis: 2025-01-01 a 2026-05-28
# Empresas: AAPL, MSFT, NVDA, AMZN, META, GOOGL
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENTORNO Y PAQUETES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
set.seed(42)

paquetes_necesarios <- c(
  "tidyverse", "tidytext", "stopwords",
  "readr", "lubridate", "glue", "janitor", "skimr"
)

paquetes_faltantes <- paquetes_necesarios[
  !sapply(paquetes_necesarios, requireNamespace, quietly = TRUE)
]
if (length(paquetes_faltantes) > 0) {
  message("Instalando paquetes: ", paste(paquetes_faltantes, collapse = ", "))
  install.packages(paquetes_faltantes, repos = "https://cloud.r-project.org")
}

invisible(lapply(paquetes_necesarios, library, character.only = TRUE))

cat("Paquetes cargados correctamente\n")

# Helper para formatear números con separador de miles en mensajes cat/glue.
# Uso: fmt(nrow(df))  ->  "12,345"
# Evita la sintaxis Python {:,} que no es válida en glue() de R.
fmt <- function(x) format(as.integer(x), big.mark = ",", scientific = FALSE)

# -----------------------------------------------------------------------------
# 1. RUTAS Y DIRECTORIOS
# -----------------------------------------------------------------------------

# El directorio de trabajo ya ES la raíz del proyecto.
cat("Directorio de trabajo actual:\n")
cat(getwd(), "\n\n")

DIR_PROYECTO  <- "."
DIR_DATA_RAW  <- file.path(DIR_PROYECTO, "data", "raw")
DIR_PROCESSED <- file.path(DIR_PROYECTO, "data", "processed")

if (!dir.exists(DIR_PROCESSED)) {
  dir.create(DIR_PROCESSED, recursive = TRUE)
  message("Directorio creado: ", DIR_PROCESSED)
}

RUTA_REDDIT          <- file.path(DIR_DATA_RAW,  "reddit_completo.csv")
RUTA_NOTICIAS        <- file.path(DIR_DATA_RAW,  "noticias_completas.csv")
RUTA_CONFIG          <- file.path(DIR_PROYECTO,  "data", "config_global.RData")
RUTA_TOKENS_REDDIT   <- file.path(DIR_PROCESSED, "reddit_tokens.csv")
RUTA_TOKENS_NOTICIAS <- file.path(DIR_PROCESSED, "noticias_tokens.csv")

# Verificar archivos de entrada antes de continuar
for (ruta in c(RUTA_REDDIT, RUTA_NOTICIAS)) {
  if (!file.exists(ruta)) {
    stop(
      "Archivo no encontrado: ", ruta,
      "\nComprueba que existen:\n",
      "  data/raw/reddit_completo.csv\n",
      "  data/raw/noticias_completas.csv"
    )
  }
}

cat("Rutas configuradas\n")
cat(glue("  raw/       -> {normalizePath(DIR_DATA_RAW)}\n"))
cat(glue("  processed/ -> {normalizePath(DIR_PROCESSED)}\n"))

# -----------------------------------------------------------------------------
# 2. CARGA DE CONFIGURACIÓN Y DATOS EN BRUTO
# -----------------------------------------------------------------------------

if (file.exists(RUTA_CONFIG)) {
  load(RUTA_CONFIG)
  cat("Configuracion global cargada desde config_global.RData\n")
} else {
  warning("config_global.RData no encontrado. Usando valores predeterminados.")
  TICKERS         <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")
  EMPRESA_NOMBRES <- c("Apple", "Microsoft", "Nvidia", "Amazon", "Meta", "Alphabet")
  FECHA_INICIO    <- as.Date("2025-01-01")
  FECHA_FIN       <- as.Date("2026-05-28")
}

# --- Reddit ---
cat("\nCargando datos de Reddit...\n")

reddit_raw <- read_csv(
  RUTA_REDDIT,
  col_types = cols(
    ticker     = col_character(),
    date       = col_date(),
    tipo       = col_character(),
    texto      = col_character(),
    titulo     = col_character(),
    subreddit  = col_character(),
    keyword    = col_character(),
    score      = col_double(),
    n_comments = col_double(),
    url        = col_character()
  ),
  show_col_types = FALSE
)

cat(glue("  Posts cargados:  {fmt(nrow(reddit_raw))}\n"))
cat(glue("  Rango temporal:  {min(reddit_raw$date)} a {max(reddit_raw$date)}\n"))
cat("  Distribucion por ticker:\n")
print(count(reddit_raw, ticker, sort = TRUE))

# --- Noticias ---
cat("\nCargando datos de noticias...\n")

noticias_raw <- read_csv(
  RUTA_NOTICIAS,
  col_types = cols(
    ticker      = col_character(),
    date        = col_date(),
    titulo      = col_character(),
    texto       = col_character(),
    url_noticia = col_character(),
    sitio       = col_character(),
    fuente      = col_character()
  ),
  show_col_types = FALSE
)

cat(glue("  Articulos cargados: {fmt(nrow(noticias_raw))}\n"))
cat(glue("  Rango temporal:     {min(noticias_raw$date)} a {max(noticias_raw$date)}\n"))
cat("  Distribucion por fuente y ticker:\n")
print(count(noticias_raw, fuente, ticker))

# -----------------------------------------------------------------------------
# 3. DEFINICIÓN DE STOPWORDS
# -----------------------------------------------------------------------------

# 3.1 Stopwords estándar en inglés
# Combinamos dos colecciones para maximizar cobertura:
#   "snowball" : coleccion clásica (175 palabras)
#   "smart"    : coleccion SMART IR system (571 palabras)

sw_snowball <- get_stopwords(language = "en", source = "snowball") %>%
  select(word)

sw_smart <- get_stopwords(language = "en", source = "smart") %>%
  select(word)

sw_estandar <- bind_rows(sw_snowball, sw_smart) %>%
  distinct(word) %>%
  arrange(word)

cat(glue("\nStopwords estandar: {fmt(nrow(sw_estandar))} terminos unicos\n"))

# 3.2 Stopwords financieras custom
# Criterio: términos frecuentes en texto financiero sin carga afectiva propia.
# Se preservan deliberadamente: negaciones (not, no, never, nor, neither),
# comparativos con valor evaluativo y términos presentes en los diccionarios
# AFINN/Bing/NRC/Loughran-McDonald.

stopwords_financieras <- c(
  
  # Nombres de empresas y tickers
  "apple", "microsoft", "nvidia", "amazon", "meta", "alphabet", "google",
  "aapl", "msft", "nvda", "amzn", "googl", "goog",
  
  # Productos y divisiones
  "openai", "chatgpt", "gemini", "copilot", "azure", "aws",
  "instagram", "whatsapp", "facebook", "youtube", "bing",
  "iphone", "ipad", "mac", "macbook", "ios", "macos",
  "windows", "xbox", "linkedin", "teams",
  
  # Terminología bursátil genérica (sin carga afectiva)
  "stock", "stocks", "share", "shares", "equity", "equities",
  "market", "markets", "trading", "trade", "trader", "traders",
  "price", "prices", "priced", "pricing",
  "buy", "sell", "buying", "selling", "sold", "bought",
  "bullish", "bearish",
  "ticker", "symbol",
  "sp500", "nasdaq", "nyse", "dow",
  "index", "indices", "etf", "fund", "funds",
  
  # Terminología corporativa
  "company", "companies", "corp", "corporation", "inc", "ltd",
  "business", "businesses", "enterprise", "firm", "firms",
  "ceo", "cfo", "cto", "executive", "executives",
  "quarter", "quarterly", "annual", "annually", "fiscal",
  "q1", "q2", "q3", "q4", "fy", "fy2025", "fy2026",
  "revenue", "revenues", "earnings", "eps", "ebitda",
  "guidance", "forecast", "outlook",
  "analyst", "analysts",
  "report", "reports", "reported",
  "billion", "million", "trillion",
  "percent", "percentage",
  
  # Términos de Reddit y plataformas sociales
  "reddit", "subreddit", "post", "posted", "comment", "comments",
  "upvote", "upvoted", "downvote", "dd",
  "edit", "update", "repost", "crosspost",
  "op", "oc",
  "tldr",
  "lol", "lmao", "imo", "imho", "afaik", "fwiw", "iirc",
  "https", "http", "www", "com", "html",
  
  # Verbos y conectores genéricos sin valor afectivo en finanzas
  "said", "says", "saying",
  "thinks", "think", "thought",
  "want", "wants", "wanted",
  "know", "knows", "knew",
  "going", "went", "gone",
  "look", "looks", "looking",
  "need", "needs",
  "ago", "today", "yesterday", "tomorrow",
  "week", "weeks", "month", "months", "year", "years",
  "time", "times",
  "people", "person",
  "thing", "things",
  "way", "ways",
  "lot", "lots",
  
  # Unidades y medidas
  "usd", "eur", "gbp", "cad",
  "pts", "bps",
  
  # Miscelánea numérica y simbólica
  "1st", "2nd", "3rd", "4th",
  "vs"
)

sw_financieras <- tibble(word = unique(stopwords_financieras))

cat(glue("Stopwords financieras custom: {fmt(nrow(sw_financieras))} terminos\n"))

# Union total
sw_total <- bind_rows(sw_estandar, sw_financieras) %>%
  distinct(word) %>%
  arrange(word)

cat(glue("Stopwords totales (estandar + financieras): {fmt(nrow(sw_total))} terminos unicos\n"))

# -----------------------------------------------------------------------------
# 4. FUNCIÓN DE LIMPIEZA DE TEXTO PREVIO A TOKENIZACIÓN
# -----------------------------------------------------------------------------
# unnest_tokens() ya elimina puntuación y pasa a minúsculas, pero conviene
# limpiar patrones específicos del dominio antes de tokenizar.

limpiar_texto <- function(texto) {
  texto %>%
    # 1. Reemplazar NA por cadena vacía
    replace_na("") %>%
    # 2. Eliminar URLs
    str_replace_all("https?://\\S+|ftp://\\S+|www\\.\\S+", " ") %>%
    # 3. Eliminar menciones (@usuario)
    str_replace_all("@\\w+", " ") %>%
    # 4. Eliminar hashtags (#tema)
    str_replace_all("#\\w+", " ") %>%
    # 5. Eliminar caracteres HTML escapados
    str_replace_all("&amp;|&lt;|&gt;|&quot;|&#\\d+;", " ") %>%
    # 6. Eliminar emojis y caracteres no ASCII
    str_replace_all("[^\x01-\x7F]", " ") %>%
    # 7. Sustituir guiones y barras por espacio
    #    ("well-known" -> "well known", tratados como tokens separados)
    str_replace_all("[-/]", " ") %>%
    # 8. Eliminar números de 4+ dígitos (años, códigos)
    str_replace_all("\\b\\d{4,}\\b", " ") %>%
    # 9. Normalizar espacios múltiples
    str_squish() %>%
    # 10. Convertir a minúsculas
    str_to_lower()
}

cat("Funcion limpiar_texto() definida\n")

# -----------------------------------------------------------------------------
# 5. PREPROCESAMIENTO DE DATOS DE REDDIT
# -----------------------------------------------------------------------------

cat("\n=== PROCESANDO DATOS DE REDDIT ===\n")

# 5.1 Preparación: combinar título y cuerpo del post
# El título concentra la afirmación principal; el cuerpo elabora argumentación.
# Combinarlos maximiza la cobertura de tokens con carga afectiva.

reddit_preparado <- reddit_raw %>%
  mutate(
    doc_id = row_number(),
    texto_completo = paste(
      coalesce(titulo, ""),
      coalesce(texto,  ""),
      sep = ". "
    ),
    texto_limpio = limpiar_texto(texto_completo)
  ) %>%
  filter(str_length(texto_limpio) > 5) %>%
  select(doc_id, ticker, date, tipo, subreddit, score, n_comments, texto_limpio)

cat(glue(
  "  Documentos tras limpieza: {fmt(nrow(reddit_preparado))} ",
  "(de {fmt(nrow(reddit_raw))} originales)\n"
))

# 5.2 Tokenización
# unnest_tokens() realiza: minúsculas, eliminación de puntuación, separación.

reddit_tokens_raw <- reddit_preparado %>%
  unnest_tokens(
    output        = word,
    input         = texto_limpio,
    token         = "words",
    to_lower      = TRUE,
    strip_punct   = TRUE,
    strip_numeric = FALSE   # los números se filtran manualmente en 5.3
  )

cat(glue("  Tokens antes de filtrado: {fmt(nrow(reddit_tokens_raw))}\n"))

# 5.3 Filtrado de tokens no informativos
reddit_tokens <- reddit_tokens_raw %>%
  # A) Stopwords estándar + financieras
  anti_join(sw_total, by = "word") %>%
  # B) Tokens puramente numéricos
  filter(!str_detect(word, "^\\d+$")) %>%
  # C) Alfanuméricos que comienzan por dígito (p.ej. "10k", "5g")
  filter(!str_detect(word, "^\\d+\\w*$")) %>%
  # D) Tokens de longitud <= 2 (sin cobertura en diccionarios)
  filter(str_length(word) >= 3) %>%
  # E) Tokens con caracteres no alfabéticos residuales
  filter(str_detect(word, "^[a-z]+$")) %>%
  # F) Dentro del período de análisis
  filter(date >= FECHA_INICIO, date <= FECHA_FIN)

cat(glue("  Tokens despues de filtrado: {fmt(nrow(reddit_tokens))}\n"))
cat(glue(
  "  Ratio de reduccion: ",
  "{round((1 - nrow(reddit_tokens) / nrow(reddit_tokens_raw)) * 100, 1)}%\n"
))

# 5.4 Estadísticos descriptivos
cat("\n--- Estadisticos del corpus Reddit ---\n")

tokens_por_doc_reddit <- reddit_tokens %>%
  group_by(doc_id, ticker, date) %>%
  summarise(n_tokens = n(), .groups = "drop")

cat(glue("  Tokens totales:               {fmt(nrow(reddit_tokens))}\n"))
cat(glue("  Vocabulario unico:            {fmt(n_distinct(reddit_tokens$word))} terminos\n"))
cat(glue("  Documentos con tokens:        {fmt(n_distinct(reddit_tokens$doc_id))}\n"))
cat(glue("  Mediana tokens por documento: {median(tokens_por_doc_reddit$n_tokens)}\n"))
cat(glue("  Media tokens por documento:   {round(mean(tokens_por_doc_reddit$n_tokens), 1)}\n"))

cat("\n  Tokens por ticker (Reddit):\n")
reddit_tokens %>%
  count(ticker, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  print()

cat("\n  Top 20 palabras mas frecuentes en Reddit:\n")
reddit_tokens %>%
  count(word, sort = TRUE) %>%
  slice_head(n = 20) %>%
  print()

cat("\n  Dias con cobertura (al menos 1 token) por ticker:\n")
reddit_tokens %>%
  group_by(ticker) %>%
  summarise(
    dias_con_datos = n_distinct(date),
    tokens_totales = n(),
    .groups = "drop"
  ) %>%
  mutate(tokens_por_dia = round(tokens_totales / dias_con_datos, 1)) %>%
  arrange(desc(dias_con_datos)) %>%
  print()

# -----------------------------------------------------------------------------
# 6. PREPROCESAMIENTO DE DATOS DE NOTICIAS
# -----------------------------------------------------------------------------

cat("\n=== PROCESANDO DATOS DE NOTICIAS ===\n")

# 6.1 Preparación
# Estrategia: si el cuerpo tiene < 50 caracteres (habitual en Marketaux),
# se usa solo el título, que concentra la carga semántica principal.

noticias_preparadas <- noticias_raw %>%
  mutate(
    doc_id    = row_number(),
    len_texto = str_length(coalesce(texto, "")),
    texto_completo = case_when(
      len_texto >= 50 ~ paste(
        coalesce(titulo, ""),
        coalesce(texto,  ""),
        sep = ". "
      ),
      TRUE ~ coalesce(titulo, "")
    ),
    texto_limpio = limpiar_texto(texto_completo)
  ) %>%
  filter(str_length(texto_limpio) > 5) %>%
  select(doc_id, ticker, date, fuente, sitio, texto_limpio)

cat(glue(
  "  Documentos tras limpieza: {fmt(nrow(noticias_preparadas))} ",
  "(de {fmt(nrow(noticias_raw))} originales)\n"
))

prop_cuerpo <- noticias_raw %>%
  mutate(tiene_cuerpo = str_length(coalesce(texto, "")) >= 50) %>%
  count(tiene_cuerpo) %>%
  mutate(pct = round(n / sum(n) * 100, 1))
cat("  Proporcion con cuerpo >= 50 chars:\n")
print(prop_cuerpo)

# 6.2 Tokenización
noticias_tokens_raw <- noticias_preparadas %>%
  unnest_tokens(
    output        = word,
    input         = texto_limpio,
    token         = "words",
    to_lower      = TRUE,
    strip_punct   = TRUE,
    strip_numeric = FALSE
  )

cat(glue("  Tokens antes de filtrado: {fmt(nrow(noticias_tokens_raw))}\n"))

# 6.3 Filtrado (mismos criterios que Reddit)
noticias_tokens <- noticias_tokens_raw %>%
  anti_join(sw_total, by = "word") %>%
  filter(!str_detect(word, "^\\d+$")) %>%
  filter(!str_detect(word, "^\\d+\\w*$")) %>%
  filter(str_length(word) >= 3) %>%
  filter(str_detect(word, "^[a-z]+$")) %>%
  filter(date >= FECHA_INICIO, date <= FECHA_FIN)

cat(glue("  Tokens despues de filtrado: {fmt(nrow(noticias_tokens))}\n"))
cat(glue(
  "  Ratio de reduccion: ",
  "{round((1 - nrow(noticias_tokens) / nrow(noticias_tokens_raw)) * 100, 1)}%\n"
))

# 6.4 Estadísticos descriptivos
cat("\n--- Estadisticos del corpus de noticias ---\n")

tokens_por_doc_noticias <- noticias_tokens %>%
  group_by(doc_id, ticker, date) %>%
  summarise(n_tokens = n(), .groups = "drop")

cat(glue("  Tokens totales:               {fmt(nrow(noticias_tokens))}\n"))
cat(glue("  Vocabulario unico:            {fmt(n_distinct(noticias_tokens$word))} terminos\n"))
cat(glue("  Documentos con tokens:        {fmt(n_distinct(noticias_tokens$doc_id))}\n"))
cat(glue("  Mediana tokens por documento: {median(tokens_por_doc_noticias$n_tokens)}\n"))
cat(glue("  Media tokens por documento:   {round(mean(tokens_por_doc_noticias$n_tokens), 1)}\n"))

cat("\n  Tokens por ticker (noticias):\n")
noticias_tokens %>%
  count(ticker, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  print()

cat("\n  Top 20 palabras mas frecuentes en noticias:\n")
noticias_tokens %>%
  count(word, sort = TRUE) %>%
  slice_head(n = 20) %>%
  print()

cat("\n  Dias con cobertura por ticker (noticias):\n")
noticias_tokens %>%
  group_by(ticker) %>%
  summarise(
    dias_con_datos = n_distinct(date),
    tokens_totales = n(),
    .groups = "drop"
  ) %>%
  mutate(tokens_por_dia = round(tokens_totales / dias_con_datos, 1)) %>%
  arrange(desc(dias_con_datos)) %>%
  print()

# -----------------------------------------------------------------------------
# 7. VALIDACIÓN CRUZADA: COBERTURA EN LOS DICCIONARIOS DE SENTIMIENTO
# -----------------------------------------------------------------------------
# Comprueba qué porcentaje del vocabulario final tiene entrada en cada
# diccionario. Permite anticipar la cobertura del análisis en el Módulo 05.

cat("\n=== VALIDACION DE COBERTURA EN DICCIONARIOS ===\n")

if (!requireNamespace("textdata", quietly = TRUE)) {
  install.packages("textdata", repos = "https://cloud.r-project.org")
}

options(textdata_license = "auto")

tryCatch({
  
  lex_afinn <- get_sentiments("afinn")
  lex_bing  <- get_sentiments("bing")
  lex_nrc   <- get_sentiments("nrc")
  
  lex_lm <- tryCatch(
    get_sentiments("loughran"),
    error = function(e) {
      message("  Lexicon Loughran-McDonald no disponible via textdata.")
      message("  Intentando con paquete {lexicon}...")
      if (!requireNamespace("lexicon", quietly = TRUE)) {
        install.packages("lexicon", repos = "https://cloud.r-project.org")
      }
      lexicon::hash_sentiment_loughran_mcdonald %>%
        as_tibble() %>%
        rename(word = x, sentiment = y) %>%
        mutate(sentiment = ifelse(sentiment > 0, "positive", "negative"))
    }
  )
  
  vocab_reddit   <- unique(reddit_tokens$word)
  vocab_noticias <- unique(noticias_tokens$word)
  
  cobertura <- function(vocabulario, lexicon_words, nombre_lexicon) {
    n_match <- sum(vocabulario %in% lexicon_words)
    pct     <- round(n_match / length(vocabulario) * 100, 1)
    cat(glue(
      "  {nombre_lexicon}: {fmt(n_match)} / {fmt(length(vocabulario))} terminos ({pct}%)\n"
    ))
  }
  
  cat("Cobertura del vocabulario de REDDIT en los diccionarios:\n")
  cobertura(vocab_reddit, lex_afinn$word, "AFINN")
  cobertura(vocab_reddit, lex_bing$word,  "Bing")
  cobertura(vocab_reddit, lex_nrc$word,   "NRC")
  cobertura(vocab_reddit, lex_lm$word,    "Loughran-McDonald")
  
  cat("\nCobertura del vocabulario de NOTICIAS en los diccionarios:\n")
  cobertura(vocab_noticias, lex_afinn$word, "AFINN")
  cobertura(vocab_noticias, lex_bing$word,  "Bing")
  cobertura(vocab_noticias, lex_nrc$word,   "NRC")
  cobertura(vocab_noticias, lex_lm$word,    "Loughran-McDonald")
  
}, error = function(e) {
  message("\n  No se pudo cargar algun diccionario: ", e$message)
  message("  Esto no afecta al preprocesamiento. Los lexicones se cargaran en el Modulo 05.")
})

# -----------------------------------------------------------------------------
# 8. VERIFICACIONES DE CALIDAD (QA)
# -----------------------------------------------------------------------------

cat("\n=== VERIFICACIONES DE CALIDAD ===\n")

# QA 1: No deben quedar NAs en columnas críticas
qa_na_reddit <- reddit_tokens %>%
  summarise(across(c(ticker, date, word), ~ sum(is.na(.))))
cat("NAs en reddit_tokens (ticker, date, word):\n")
print(qa_na_reddit)

qa_na_noticias <- noticias_tokens %>%
  summarise(across(c(ticker, date, word), ~ sum(is.na(.))))
cat("NAs en noticias_tokens (ticker, date, word):\n")
print(qa_na_noticias)

# QA 2: Solo tickers válidos
tickers_invalidos_reddit <- reddit_tokens %>%
  filter(!ticker %in% TICKERS) %>%
  count(ticker)
if (nrow(tickers_invalidos_reddit) > 0) {
  warning("Tickers invalidos en reddit_tokens:")
  print(tickers_invalidos_reddit)
} else {
  cat("Todos los tickers en reddit_tokens son validos\n")
}

tickers_invalidos_noticias <- noticias_tokens %>%
  filter(!ticker %in% TICKERS) %>%
  count(ticker)
if (nrow(tickers_invalidos_noticias) > 0) {
  warning("Tickers invalidos en noticias_tokens:")
  print(tickers_invalidos_noticias)
} else {
  cat("Todos los tickers en noticias_tokens son validos\n")
}

# QA 3: Rango temporal correcto
cat(glue("Reddit   — rango de fechas: {min(reddit_tokens$date)} a {max(reddit_tokens$date)}\n"))
cat(glue("Noticias — rango de fechas: {min(noticias_tokens$date)} a {max(noticias_tokens$date)}\n"))

# QA 4: Longitud mínima de tokens (esperado: 0 en ambos casos)
tokens_cortos_reddit <- reddit_tokens %>%
  filter(str_length(word) < 3) %>%
  nrow()
tokens_cortos_noticias <- noticias_tokens %>%
  filter(str_length(word) < 3) %>%
  nrow()
cat(glue("Tokens con < 3 chars en Reddit:   {tokens_cortos_reddit} (esperado: 0)\n"))
cat(glue("Tokens con < 3 chars en Noticias: {tokens_cortos_noticias} (esperado: 0)\n"))

# QA 5: Ausencia de caracteres no alfabéticos (esperado: 0 en ambos casos)
tokens_no_alfa_reddit <- reddit_tokens %>%
  filter(!str_detect(word, "^[a-z]+$")) %>%
  nrow()
tokens_no_alfa_noticias <- noticias_tokens %>%
  filter(!str_detect(word, "^[a-z]+$")) %>%
  nrow()
cat(glue("Tokens con chars no alfabeticos en Reddit:   {tokens_no_alfa_reddit} (esperado: 0)\n"))
cat(glue("Tokens con chars no alfabeticos en Noticias: {tokens_no_alfa_noticias} (esperado: 0)\n"))

# -----------------------------------------------------------------------------
# 9. GUARDADO DE OUTPUTS
# -----------------------------------------------------------------------------

cat("\n=== GUARDANDO ARCHIVOS DE TOKENS ===\n")

# reddit_tokens:   doc_id | ticker | date | tipo | subreddit | score | n_comments | word
write_csv(reddit_tokens, RUTA_TOKENS_REDDIT)
cat(glue("Reddit tokens guardados en:   {RUTA_TOKENS_REDDIT}\n"))
cat(glue("  Filas: {fmt(nrow(reddit_tokens))} | Columnas: {ncol(reddit_tokens)}\n"))
cat(glue("  Columnas: {paste(names(reddit_tokens), collapse = ', ')}\n"))

# noticias_tokens: doc_id | ticker | date | fuente | sitio | word
write_csv(noticias_tokens, RUTA_TOKENS_NOTICIAS)
cat(glue("Noticias tokens guardados en: {RUTA_TOKENS_NOTICIAS}\n"))
cat(glue("  Filas: {fmt(nrow(noticias_tokens))} | Columnas: {ncol(noticias_tokens)}\n"))
cat(glue("  Columnas: {paste(names(noticias_tokens), collapse = ', ')}\n"))

# -----------------------------------------------------------------------------
# 10. RESUMEN EJECUTIVO DEL MÓDULO
# -----------------------------------------------------------------------------

cat("\n")
cat(strrep("=", 70), "\n")
cat("RESUMEN MODULO 04 - PREPROCESAMIENTO DE TEXTO\n")
cat(strrep("=", 70), "\n")

cat(glue("Periodo analizado: {FECHA_INICIO} a {FECHA_FIN}\n"))
cat(glue("Empresas: {paste(TICKERS, collapse = ', ')}\n\n"))

cat("CORPUS REDDIT:\n")
cat(glue("  Documentos origen:        {fmt(nrow(reddit_raw))}\n"))
cat(glue("  Documentos procesados:    {fmt(nrow(reddit_preparado))}\n"))
cat(glue("  Tokens totales:           {fmt(nrow(reddit_tokens))}\n"))
cat(glue("  Vocabulario unico:        {fmt(n_distinct(reddit_tokens$word))}\n"))
cat(glue("  Dias con cobertura:       {fmt(n_distinct(reddit_tokens$date))}\n\n"))

cat("CORPUS NOTICIAS:\n")
cat(glue("  Documentos origen:        {fmt(nrow(noticias_raw))}\n"))
cat(glue("  Documentos procesados:    {fmt(nrow(noticias_preparadas))}\n"))
cat(glue("  Tokens totales:           {fmt(nrow(noticias_tokens))}\n"))
cat(glue("  Vocabulario unico:        {fmt(n_distinct(noticias_tokens$word))}\n"))
cat(glue("  Dias con cobertura:       {fmt(n_distinct(noticias_tokens$date))}\n\n"))

cat("ARCHIVOS GENERADOS:\n")
cat(glue("  {RUTA_TOKENS_REDDIT}\n"))
cat(glue("  {RUTA_TOKENS_NOTICIAS}\n"))

cat(strrep("=", 70), "\n")
cat("Modulo 04 completado. Siguiente paso: 05_sentiment_analysis.R\n")

# -----------------------------------------------------------------------------
# FIN DEL MÓDULO 04
# -----------------------------------------------------------------------------