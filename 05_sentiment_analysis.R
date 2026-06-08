# =============================================================================
# TFG: ANÁLISIS DE SENTIMIENTO EN EL S&P 500
# Grado en Inteligencia y Analítica de Negocios — Universitat de València
# =============================================================================
# MÓDULO 05: ANÁLISIS DE SENTIMIENTO
# =============================================================================
# Objetivo:
#   Calcular scores de sentimiento para cada documento tokenizado usando cuatro
#   diccionarios léxicos, agregar los scores a nivel diario ponderado por
#   número de palabras de sentimiento, y construir un índice compuesto.
#
# Diccionarios utilizados:
#   AFINN            — valores continuos [-5, +5] por palabra
#   Bing             — clasificación binaria positivo/negativo
#   NRC              — 8 emociones + polaridad positivo/negativo
#   Loughran-McDonald — léxico específico para texto financiero (SEC filings)
#
# Índice compuesto:
#   sent_compuesto = mean(afinn_norm, bing_ratio, nrc_ratio)
#   donde afinn_norm = mean(value)/5 → [-1, +1]
#         bing_ratio = (pos - neg) / (pos + neg) → [-1, +1]
#         nrc_ratio  = (pos - neg) / (pos + neg) → [-1, +1]
#   LM se calcula pero NO entra en el compuesto (es validación financiera)
#
# Agregación diaria ponderada:
#   Para cada ticker-fecha se hace la media ponderada de los scores de
#   cada documento, donde el peso es el número de palabras de sentimiento
#   matched en ese documento (más texto → más influencia).
#
# Inputs:
#   data/processed/reddit_tokens.csv
#   data/processed/noticias_tokens.csv
#
# Outputs:
#   data/processed/sentimiento_reddit.csv
#   data/processed/sentimiento_noticias.csv
#   data/processed/sentimiento_total.csv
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
  "tidyverse", "tidytext", "textdata",
  "readr", "lubridate", "glue"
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

# Helper: separador de miles para cat()/glue() — evita sintaxis Python {:,}
fmt <- function(x) format(as.integer(x), big.mark = ",", scientific = FALSE)

# Helper: redondeo seguro (devuelve NA si el input es NA)
rnd <- function(x, digits = 4) round(x, digits)

# -----------------------------------------------------------------------------
# 1. RUTAS
# -----------------------------------------------------------------------------

DIR_PROYECTO  <- "."
DIR_PROCESSED <- file.path(DIR_PROYECTO, "data", "processed")

RUTA_TOKENS_REDDIT   <- file.path(DIR_PROCESSED, "reddit_tokens.csv")
RUTA_TOKENS_NOTICIAS <- file.path(DIR_PROCESSED, "noticias_tokens.csv")
RUTA_CONFIG          <- file.path(DIR_PROYECTO,  "data", "config_global.RData")

RUTA_SENT_REDDIT   <- file.path(DIR_PROCESSED, "sentimiento_reddit.csv")
RUTA_SENT_NOTICIAS <- file.path(DIR_PROCESSED, "sentimiento_noticias.csv")
RUTA_SENT_TOTAL    <- file.path(DIR_PROCESSED, "sentimiento_total.csv")

# Verificar que existen los tokens del módulo anterior
for (ruta in c(RUTA_TOKENS_REDDIT, RUTA_TOKENS_NOTICIAS)) {
  if (!file.exists(ruta)) {
    stop("Archivo no encontrado: ", ruta,
         "\nEjecuta primero el Modulo 04.")
  }
}

# Cargar configuración global
if (file.exists(RUTA_CONFIG)) {
  load(RUTA_CONFIG)
  cat("Configuracion global cargada\n")
} else {
  TICKERS      <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")
  FECHA_INICIO <- as.Date("2025-01-01")
  FECHA_FIN    <- as.Date("2026-05-28")
}

# -----------------------------------------------------------------------------
# 2. CARGA DE TOKENS
# -----------------------------------------------------------------------------

cat("\nCargando tokens del Modulo 04...\n")

reddit_tokens <- read_csv(
  RUTA_TOKENS_REDDIT,
  col_types = cols(
    doc_id     = col_integer(),
    ticker     = col_character(),
    date       = col_date(),
    tipo       = col_character(),
    subreddit  = col_character(),
    score      = col_double(),
    n_comments = col_double(),
    word       = col_character()
  ),
  show_col_types = FALSE
)

noticias_tokens <- read_csv(
  RUTA_TOKENS_NOTICIAS,
  col_types = cols(
    doc_id = col_integer(),
    ticker = col_character(),
    date   = col_date(),
    fuente = col_character(),
    sitio  = col_character(),
    word   = col_character()
  ),
  show_col_types = FALSE
)

cat(glue("  Reddit tokens:   {fmt(nrow(reddit_tokens))} filas\n"))
cat(glue("  Noticias tokens: {fmt(nrow(noticias_tokens))} filas\n"))

# -----------------------------------------------------------------------------
# 3. CARGA DE DICCIONARIOS DE SENTIMIENTO
# -----------------------------------------------------------------------------

cat("\nCargando diccionarios de sentimiento...\n")

options(textdata_license = "auto")

# AFINN: value en [-5, +5]
lex_afinn <- get_sentiments("afinn")
cat(glue("  AFINN:  {fmt(nrow(lex_afinn))} entradas | ",
         "rango: [{min(lex_afinn$value)}, +{max(lex_afinn$value)}]\n"))

# Bing: sentiment = "positive" / "negative"
lex_bing <- get_sentiments("bing")
cat(glue("  Bing:   {fmt(nrow(lex_bing))} entradas | ",
         "pos: {fmt(sum(lex_bing$sentiment=='positive'))} | ",
         "neg: {fmt(sum(lex_bing$sentiment=='negative'))}\n"))

# NRC: 10 categorias (8 emociones + positive + negative)
lex_nrc <- get_sentiments("nrc")
cat(glue("  NRC:    {fmt(nrow(lex_nrc))} entradas | ",
         "{n_distinct(lex_nrc$sentiment)} categorias\n"))
cat("    Categorias NRC: ")
cat(paste(sort(unique(lex_nrc$sentiment)), collapse = ", "), "\n")

# Loughran-McDonald: lexico financiero especifico (SEC/10-K filings)
# Intentamos textdata primero; fallback al paquete {lexicon}
lex_lm <- tryCatch(
  {
    lm_tmp <- get_sentiments("loughran")
    cat(glue("  LM:     {fmt(nrow(lm_tmp))} entradas (via textdata)\n"))
    cat("    Categorias LM: ")
    cat(paste(sort(unique(lm_tmp$sentiment)), collapse = ", "), "\n")
    lm_tmp
  },
  error = function(e) {
    message("  LM no disponible via textdata. Intentando paquete {lexicon}...")
    if (!requireNamespace("lexicon", quietly = TRUE)) {
      install.packages("lexicon", repos = "https://cloud.r-project.org")
    }
    library(lexicon)
    lm_tmp <- lexicon::hash_sentiment_loughran_mcdonald %>%
      as_tibble() %>%
      rename(word = x, sentiment = y) %>%
      mutate(sentiment = ifelse(sentiment > 0, "positive", "negative"))
    cat(glue("  LM:     {fmt(nrow(lm_tmp))} entradas (via lexicon pkg)\n"))
    lm_tmp
  }
)

# Emociones NRC disponibles (excluyendo positive/negative)
EMOCIONES_NRC <- c("anger", "fear", "anticipation", "trust",
                   "surprise", "sadness", "joy", "disgust")

# =============================================================================
# 4. FUNCIÓN PRINCIPAL: CALCULAR SENTIMIENTO DIARIO
# =============================================================================
# Toma un dataframe de tokens (reddit o noticias) y devuelve un dataframe
# con una fila por ticker-fecha con todos los scores de sentimiento.
#
# Pipeline:
#   Doc level:   inner_join tokens + lexicon → score por documento
#   Daily level: weighted.mean(score_doc, w = n_tokens_matched) por ticker-fecha
#   Composite:   mean(afinn_norm, bing_ratio, nrc_ratio, na.rm = TRUE)

calcular_sentimiento_diario <- function(tokens_df, fuente_label) {
  
  cat(glue("\n  [{fuente_label}] Calculando scores por diccionario...\n"))
  
  # --------------------------------------------------------------------------
  # A. AFINN
  # Score por documento: mean(value)/5 → [-1, +1]
  # Peso para agregación diaria: n tokens AFINN matched
  # --------------------------------------------------------------------------
  afinn_doc <- tokens_df %>%
    inner_join(lex_afinn, by = "word") %>%
    group_by(doc_id, ticker, date) %>%
    summarise(
      n_afinn    = n(),
      afinn_norm = mean(value) / 5,   # promedio por palabra, normalizado
      .groups    = "drop"
    )
  
  afinn_diario <- afinn_doc %>%
    group_by(ticker, date) %>%
    summarise(
      afinn_medio    = weighted.mean(afinn_norm, w = n_afinn, na.rm = TRUE),
      n_tokens_afinn = sum(n_afinn),
      .groups        = "drop"
    )
  
  cat(glue("    AFINN:  {fmt(nrow(afinn_diario))} ticker-dias\n"))
  
  # --------------------------------------------------------------------------
  # B. Bing
  # ratio_bing = (pos - neg) / (pos + neg) → [-1, +1]
  # Peso: n tokens Bing matched (pos + neg)
  # --------------------------------------------------------------------------
  bing_doc_raw <- tokens_df %>%
    inner_join(lex_bing, by = "word") %>%
    count(doc_id, ticker, date, sentiment)
  
  bing_doc <- bing_doc_raw %>%
    pivot_wider(
      names_from   = sentiment,
      values_from  = n,
      values_fill  = 0L,
      names_prefix = "bing_"
    )
  
  # Garantizar ambas columnas aunque un sentimiento no aparezca
  if (!"bing_positive" %in% names(bing_doc)) bing_doc$bing_positive <- 0L
  if (!"bing_negative" %in% names(bing_doc)) bing_doc$bing_negative <- 0L
  
  bing_doc <- bing_doc %>%
    mutate(
      n_bing     = bing_positive + bing_negative,
      ratio_bing = ifelse(n_bing > 0,
                          (bing_positive - bing_negative) / n_bing,
                          NA_real_)
    ) %>%
    filter(n_bing > 0)
  
  bing_diario <- bing_doc %>%
    group_by(ticker, date) %>%
    summarise(
      bing_ratio    = weighted.mean(ratio_bing, w = n_bing, na.rm = TRUE),
      n_tokens_bing = sum(n_bing),
      .groups       = "drop"
    )
  
  cat(glue("    Bing:   {fmt(nrow(bing_diario))} ticker-dias\n"))
  
  # --------------------------------------------------------------------------
  # C. NRC — polaridad (para el índice compuesto)
  # ratio_nrc = (positive - negative) / (positive + negative) → [-1, +1]
  # Peso: n tokens NRC matched (pos + neg)
  # --------------------------------------------------------------------------
  nrc_pol_doc_raw <- tokens_df %>%
    inner_join(
      lex_nrc %>% filter(sentiment %in% c("positive", "negative")),
      by = "word"
    ) %>%
    count(doc_id, ticker, date, sentiment)
  
  nrc_pol_doc <- nrc_pol_doc_raw %>%
    pivot_wider(
      names_from   = sentiment,
      values_from  = n,
      values_fill  = 0L,
      names_prefix = "nrc_"
    )
  
  if (!"nrc_positive" %in% names(nrc_pol_doc)) nrc_pol_doc$nrc_positive <- 0L
  if (!"nrc_negative" %in% names(nrc_pol_doc)) nrc_pol_doc$nrc_negative <- 0L
  
  nrc_pol_doc <- nrc_pol_doc %>%
    mutate(
      n_nrc     = nrc_positive + nrc_negative,
      ratio_nrc = ifelse(n_nrc > 0,
                         (nrc_positive - nrc_negative) / n_nrc,
                         NA_real_)
    ) %>%
    filter(n_nrc > 0)
  
  nrc_diario <- nrc_pol_doc %>%
    group_by(ticker, date) %>%
    summarise(
      nrc_ratio    = weighted.mean(ratio_nrc, w = n_nrc, na.rm = TRUE),
      n_tokens_nrc = sum(n_nrc),
      .groups      = "drop"
    )
  
  cat(glue("    NRC:    {fmt(nrow(nrc_diario))} ticker-dias\n"))
  
  # --------------------------------------------------------------------------
  # D. NRC — 8 emociones (proporciones diarias)
  # Cada emocion como proporcion del total de tokens de emocion ese dia
  # --------------------------------------------------------------------------
  nrc_em_doc <- tokens_df %>%
    inner_join(
      lex_nrc %>% filter(sentiment %in% EMOCIONES_NRC),
      by = "word"
    ) %>%
    count(doc_id, ticker, date, sentiment) %>%
    pivot_wider(
      names_from   = sentiment,
      values_from  = n,
      values_fill  = 0L,
      names_prefix = "emocion_"
    )
  
  # Añadir columnas de emociones ausentes
  for (em in EMOCIONES_NRC) {
    col_nm <- paste0("emocion_", em)
    if (!col_nm %in% names(nrc_em_doc)) nrc_em_doc[[col_nm]] <- 0L
  }
  
  nrc_em_diario <- nrc_em_doc %>%
    group_by(ticker, date) %>%
    summarise(
      across(starts_with("emocion_"), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    mutate(
      n_emocion_total = rowSums(across(starts_with("emocion_"))),
      across(
        starts_with("emocion_"),
        ~ ifelse(n_emocion_total > 0, round(.x / n_emocion_total, 4), NA_real_)
      )
    ) %>%
    select(-n_emocion_total)
  
  # --------------------------------------------------------------------------
  # E. Loughran-McDonald
  # ratio_lm = (positive - negative) / (positive + negative) → [-1, +1]
  # Adicionalmente: proporcion de tokens de incertidumbre (si disponible)
  # --------------------------------------------------------------------------
  lm_pol_doc_raw <- tokens_df %>%
    inner_join(
      lex_lm %>% filter(sentiment %in% c("positive", "negative")),
      by = "word"
    ) %>%
    count(doc_id, ticker, date, sentiment)
  
  lm_pol_doc <- lm_pol_doc_raw %>%
    pivot_wider(
      names_from   = sentiment,
      values_from  = n,
      values_fill  = 0L,
      names_prefix = "lm_"
    )
  
  if (!"lm_positive" %in% names(lm_pol_doc)) lm_pol_doc$lm_positive <- 0L
  if (!"lm_negative" %in% names(lm_pol_doc)) lm_pol_doc$lm_negative <- 0L
  
  lm_pol_doc <- lm_pol_doc %>%
    mutate(
      n_lm     = lm_positive + lm_negative,
      ratio_lm = ifelse(n_lm > 0,
                        (lm_positive - lm_negative) / n_lm,
                        NA_real_)
    ) %>%
    filter(n_lm > 0)
  
  lm_diario <- lm_pol_doc %>%
    group_by(ticker, date) %>%
    summarise(
      lm_ratio    = weighted.mean(ratio_lm, w = n_lm, na.rm = TRUE),
      n_tokens_lm = sum(n_lm),
      .groups     = "drop"
    )
  
  # Incertidumbre LM (solo si el lexicon tiene esa categoria)
  tiene_uncertainty <- "uncertainty" %in% unique(lex_lm$sentiment)
  
  if (tiene_uncertainty) {
    lm_unc_diario <- tokens_df %>%
      inner_join(
        lex_lm %>% filter(sentiment == "uncertainty"),
        by = "word"
      ) %>%
      count(ticker, date, name = "lm_n_incertidumbre") %>%
      left_join(
        tokens_df %>% count(ticker, date, name = "n_tokens_total"),
        by = c("ticker", "date")
      ) %>%
      mutate(
        lm_prop_incertidumbre = round(lm_n_incertidumbre / n_tokens_total, 4)
      ) %>%
      select(ticker, date, lm_n_incertidumbre, lm_prop_incertidumbre)
  } else {
    # El lexicon del paquete {lexicon} no tiene esta categoria
    lm_unc_diario <- tibble(
      ticker                = character(),
      date                  = as.Date(character()),
      lm_n_incertidumbre    = integer(),
      lm_prop_incertidumbre = double()
    )
    message("    LM uncertainty no disponible en este lexicon.")
  }
  
  cat(glue("    LM:     {fmt(nrow(lm_diario))} ticker-dias\n"))
  
  # --------------------------------------------------------------------------
  # F. Número de documentos con al menos un match (cualquier diccionario)
  # --------------------------------------------------------------------------
  n_docs_diario <- bind_rows(
    afinn_doc  %>% select(ticker, date, doc_id),
    bing_doc   %>% select(ticker, date, doc_id),
    nrc_pol_doc %>% select(ticker, date, doc_id)
  ) %>%
    distinct(ticker, date, doc_id) %>%
    count(ticker, date, name = "n_docs")
  
  # --------------------------------------------------------------------------
  # G. Join de todos los scores diarios
  # --------------------------------------------------------------------------
  sent_diario <- n_docs_diario %>%
    left_join(afinn_diario,  by = c("ticker", "date")) %>%
    left_join(bing_diario,   by = c("ticker", "date")) %>%
    left_join(nrc_diario,    by = c("ticker", "date")) %>%
    left_join(lm_diario,     by = c("ticker", "date")) %>%
    left_join(nrc_em_diario, by = c("ticker", "date"))
  
  # Añadir LM uncertainty solo si hay filas
  if (nrow(lm_unc_diario) > 0) {
    sent_diario <- sent_diario %>%
      left_join(lm_unc_diario, by = c("ticker", "date"))
  } else {
    sent_diario$lm_n_incertidumbre    <- NA_integer_
    sent_diario$lm_prop_incertidumbre <- NA_real_
  }
  
  # --------------------------------------------------------------------------
  # H. Índice compuesto: mean(afinn_norm, bing_ratio, nrc_ratio)
  # LM es validacion financiera, NO entra en el compuesto.
  # Se incluyen solo los diccionarios con dato disponible ese dia (na.rm=TRUE).
  # Si los 3 son NA, el compuesto es NA.
  # --------------------------------------------------------------------------
  sent_diario <- sent_diario %>%
    mutate(
      sent_compuesto = rowMeans(
        cbind(afinn_medio, bing_ratio, nrc_ratio),
        na.rm = TRUE
      ),
      sent_compuesto = ifelse(
        is.na(afinn_medio) & is.na(bing_ratio) & is.na(nrc_ratio),
        NA_real_,
        sent_compuesto
      ),
      # Número de diccionarios que contribuyen al compuesto
      n_dicts_compuesto = as.integer(
        !is.na(afinn_medio) + !is.na(bing_ratio) + !is.na(nrc_ratio)
      )
    ) %>%
    # Redondear scores a 4 decimales
    mutate(
      across(c(afinn_medio, bing_ratio, nrc_ratio, lm_ratio,
               sent_compuesto), ~ rnd(.x, 4)),
      across(starts_with("emocion_"), ~ rnd(.x, 4))
    ) %>%
    arrange(ticker, date)
  
  n_validos <- sum(!is.na(sent_diario$sent_compuesto))
  cat(glue("    Indice compuesto: {fmt(n_validos)} ticker-dias validos\n"))
  
  return(sent_diario)
}

# =============================================================================
# 5. APLICAR A REDDIT
# =============================================================================

cat("\n=== SENTIMIENTO REDDIT ===\n")
sent_reddit <- calcular_sentimiento_diario(reddit_tokens, "Reddit")

cat("\nDistribucion del indice compuesto por ticker (Reddit):\n")
sent_reddit %>%
  filter(!is.na(sent_compuesto)) %>%
  group_by(ticker) %>%
  summarise(
    dias      = n(),
    media     = round(mean(sent_compuesto), 4),
    mediana   = round(median(sent_compuesto), 4),
    desv_tip  = round(sd(sent_compuesto), 4),
    minimo    = round(min(sent_compuesto), 4),
    maximo    = round(max(sent_compuesto), 4),
    pct_pos   = round(mean(sent_compuesto > 0) * 100, 1),
    .groups   = "drop"
  ) %>%
  print()

# =============================================================================
# 6. APLICAR A NOTICIAS
# =============================================================================

cat("\n=== SENTIMIENTO NOTICIAS ===\n")
sent_noticias <- calcular_sentimiento_diario(noticias_tokens, "Noticias")

cat("\nDistribucion del indice compuesto por ticker (Noticias):\n")
sent_noticias %>%
  filter(!is.na(sent_compuesto)) %>%
  group_by(ticker) %>%
  summarise(
    dias      = n(),
    media     = round(mean(sent_compuesto), 4),
    mediana   = round(median(sent_compuesto), 4),
    desv_tip  = round(sd(sent_compuesto), 4),
    minimo    = round(min(sent_compuesto), 4),
    maximo    = round(max(sent_compuesto), 4),
    pct_pos   = round(mean(sent_compuesto > 0) * 100, 1),
    .groups   = "drop"
  ) %>%
  print()

# =============================================================================
# 7. DATASET COMBINADO: sentimiento_total
# =============================================================================
# Combina Reddit y Noticias en un único dataset con columnas prefijadas.
# Este es el input directo del Módulo 06 (alineación temporal).
# sent_compuesto_total = media de los índices disponibles de ambas fuentes.

cat("\n=== CONSTRUYENDO SENTIMIENTO TOTAL ===\n")

# Renombrar columnas de score con prefijo de fuente
cols_score <- c("sent_compuesto", "afinn_medio", "bing_ratio",
                "nrc_ratio", "lm_ratio", "n_docs",
                "n_tokens_afinn", "n_tokens_bing",
                "n_tokens_nrc", "n_tokens_lm",
                "n_dicts_compuesto",
                "lm_n_incertidumbre", "lm_prop_incertidumbre",
                paste0("emocion_", EMOCIONES_NRC))

# Renombrar solo las columnas que existen en cada dataset
renombrar_con_prefijo <- function(df, prefijo) {
  cols_existentes <- intersect(cols_score, names(df))
  df %>%
    rename_with(~ paste0(prefijo, "_", .x), .cols = all_of(cols_existentes))
}

sent_reddit_pref   <- renombrar_con_prefijo(sent_reddit,   "reddit")
sent_noticias_pref <- renombrar_con_prefijo(sent_noticias, "noticias")

# Full join: mantiene todos los días con dato en cualquier fuente
sent_total <- full_join(
  sent_reddit_pref,
  sent_noticias_pref,
  by = c("ticker", "date")
) %>%
  # Índice compuesto total: media de compuestos disponibles
  mutate(
    sent_compuesto_total = rowMeans(
      cbind(reddit_sent_compuesto, noticias_sent_compuesto),
      na.rm = TRUE
    ),
    sent_compuesto_total = ifelse(
      is.na(reddit_sent_compuesto) & is.na(noticias_sent_compuesto),
      NA_real_,
      round(sent_compuesto_total, 4)
    ),
    # Indicador de disponibilidad de cada fuente
    tiene_reddit   = !is.na(reddit_sent_compuesto),
    tiene_noticias = !is.na(noticias_sent_compuesto),
    tiene_ambas    = tiene_reddit & tiene_noticias
  ) %>%
  arrange(ticker, date)

cat(glue("  Filas en sentimiento_total: {fmt(nrow(sent_total))}\n"))
cat(glue("  Ticker-dias con Reddit:    {fmt(sum(sent_total$tiene_reddit, na.rm=TRUE))}\n"))
cat(glue("  Ticker-dias con Noticias:  {fmt(sum(sent_total$tiene_noticias, na.rm=TRUE))}\n"))
cat(glue("  Ticker-dias con ambas:     {fmt(sum(sent_total$tiene_ambas, na.rm=TRUE))}\n"))

# Cobertura por ticker
cat("\nCobertura de ticker-dias con indice compuesto total:\n")
sent_total %>%
  group_by(ticker) %>%
  summarise(
    dias_total      = n(),
    dias_reddit     = sum(tiene_reddit,   na.rm = TRUE),
    dias_noticias   = sum(tiene_noticias, na.rm = TRUE),
    dias_compuesto  = sum(!is.na(sent_compuesto_total)),
    media_compuesto = round(mean(sent_compuesto_total, na.rm = TRUE), 4),
    .groups = "drop"
  ) %>%
  print()

# =============================================================================
# 8. ESTADÍSTICOS DESCRIPTIVOS Y ACUERDO ENTRE DICCIONARIOS
# =============================================================================

cat("\n=== ESTADISTICOS DESCRIPTIVOS ===\n")

# Correlación entre diccionarios para Reddit (acuerdo inter-diccionario)
cat("Correlacion entre diccionarios (Reddit, Pearson):\n")
sent_reddit %>%
  select(afinn_medio, bing_ratio, nrc_ratio, lm_ratio) %>%
  drop_na() %>%
  cor(method = "pearson") %>%
  round(3) %>%
  print()

cat("\nCorrelacion entre diccionarios (Noticias, Pearson):\n")
sent_noticias %>%
  select(afinn_medio, bing_ratio, nrc_ratio, lm_ratio) %>%
  drop_na() %>%
  cor(method = "pearson") %>%
  round(3) %>%
  print()

# Acuerdo en signo: % de dias en que los 3 diccionarios del compuesto
# apuntan en la misma direccion (todos positivos o todos negativos)
cat("\nAcuerdo de signo entre AFINN, Bing y NRC (Reddit):\n")
sent_reddit %>%
  drop_na(afinn_medio, bing_ratio, nrc_ratio) %>%
  mutate(
    signo_afinn = sign(afinn_medio),
    signo_bing  = sign(bing_ratio),
    signo_nrc   = sign(nrc_ratio),
    acuerdo_3   = (signo_afinn == signo_bing) & (signo_bing == signo_nrc),
    acuerdo_2   = (signo_afinn == signo_bing) | 
      (signo_bing  == signo_nrc)  | 
      (signo_afinn == signo_nrc)
  ) %>%
  summarise(
    n_obs          = n(),
    pct_acuerdo_3  = round(mean(acuerdo_3) * 100, 1),
    pct_acuerdo_2  = round(mean(acuerdo_2) * 100, 1),
    .groups = "drop"
  ) %>%
  print()

# Emociones dominantes en Reddit por ticker
cat("\nEmocion dominante promedio por ticker (Reddit):\n")
sent_reddit %>%
  select(ticker, starts_with("emocion_")) %>%
  group_by(ticker) %>%
  summarise(across(starts_with("emocion_"), ~ round(mean(.x, na.rm = TRUE), 3)),
            .groups = "drop") %>%
  pivot_longer(-ticker, names_to = "emocion", values_to = "proporcion") %>%
  mutate(emocion = str_remove(emocion, "emocion_")) %>%
  group_by(ticker) %>%
  slice_max(proporcion, n = 3) %>%
  arrange(ticker, desc(proporcion)) %>%
  print(n = 30)

# =============================================================================
# 9. GUARDADO DE OUTPUTS
# =============================================================================

cat("\n=== GUARDANDO ARCHIVOS ===\n")

write_csv(sent_reddit,   RUTA_SENT_REDDIT)
cat(glue("Guardado: {RUTA_SENT_REDDIT}\n"))
cat(glue("  Filas: {fmt(nrow(sent_reddit))} | Columnas: {ncol(sent_reddit)}\n"))

write_csv(sent_noticias, RUTA_SENT_NOTICIAS)
cat(glue("Guardado: {RUTA_SENT_NOTICIAS}\n"))
cat(glue("  Filas: {fmt(nrow(sent_noticias))} | Columnas: {ncol(sent_noticias)}\n"))

write_csv(sent_total,    RUTA_SENT_TOTAL)
cat(glue("Guardado: {RUTA_SENT_TOTAL}\n"))
cat(glue("  Filas: {fmt(nrow(sent_total))} | Columnas: {ncol(sent_total)}\n"))

# Lista de columnas clave en sentimiento_total (para el Modulo 06)
cols_clave <- c("ticker", "date",
                "reddit_sent_compuesto",
                "noticias_sent_compuesto",
                "sent_compuesto_total",
                "tiene_reddit", "tiene_noticias")
cat("\nColumnas clave disponibles en sentimiento_total:\n")
cat(paste(
  ifelse(cols_clave %in% names(sent_total), "[OK]", "[FALTA]"),
  cols_clave, "\n"
))

# =============================================================================
# 10. RESUMEN EJECUTIVO
# =============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("RESUMEN MODULO 05 - ANALISIS DE SENTIMIENTO\n")
cat(strrep("=", 70), "\n")

cat("REDDIT:\n")
cat(glue("  Ticker-dias con indice compuesto: {fmt(sum(!is.na(sent_reddit$sent_compuesto)))}\n"))
cat(glue("  Media global sent_compuesto:      {round(mean(sent_reddit$sent_compuesto, na.rm=TRUE), 4)}\n"))
cat(glue("  Sd global sent_compuesto:         {round(sd(sent_reddit$sent_compuesto, na.rm=TRUE), 4)}\n"))

cat("NOTICIAS:\n")
cat(glue("  Ticker-dias con indice compuesto: {fmt(sum(!is.na(sent_noticias$sent_compuesto)))}\n"))
cat(glue("  Media global sent_compuesto:      {round(mean(sent_noticias$sent_compuesto, na.rm=TRUE), 4)}\n"))
cat(glue("  Sd global sent_compuesto:         {round(sd(sent_noticias$sent_compuesto, na.rm=TRUE), 4)}\n"))

cat("TOTAL COMBINADO:\n")
cat(glue("  Filas en dataset total:           {fmt(nrow(sent_total))}\n"))
cat(glue("  Ticker-dias con sent_total:       {fmt(sum(!is.na(sent_total$sent_compuesto_total)))}\n"))

cat("\nARCHIVOS GENERADOS:\n")
cat(glue("  {RUTA_SENT_REDDIT}\n"))
cat(glue("  {RUTA_SENT_NOTICIAS}\n"))
cat(glue("  {RUTA_SENT_TOTAL}\n"))

cat(strrep("=", 70), "\n")
cat("Modulo 05 completado. Siguiente paso: 06_time_alignment.R\n")

# -----------------------------------------------------------------------------
# FIN DEL MÓDULO 05
# -----------------------------------------------------------------------------