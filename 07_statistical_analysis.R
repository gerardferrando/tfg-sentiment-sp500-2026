# =============================================================================
# TFG: ANÁLISIS DE SENTIMIENTO EN EL S&P 500
# Grado en Inteligencia y Analitica de Negocios — Universitat de Valencia
# =============================================================================
# MODULO 07: ANÁLISIS ESTADÍSTICO — VERSION DEFINITIVA
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENTORNO Y PAQUETES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
set.seed(42)

paquetes_necesarios <- c(
  "tidyverse", "readr", "lubridate", "glue",
  "lmtest", "sandwich", "forecast", "rugarch", "zoo", "broom"
)

paquetes_faltantes <- paquetes_necesarios[
  !sapply(paquetes_necesarios, requireNamespace, quietly = TRUE)
]
if (length(paquetes_faltantes) > 0) {
  install.packages(paquetes_faltantes, repos = "https://cloud.r-project.org")
}
invisible(lapply(paquetes_necesarios, library, character.only = TRUE))

cat("Paquetes cargados correctamente\n")

fmt <- function(x) format(as.integer(x), big.mark = ",", scientific = FALSE)
rnd <- function(x, d = 4) round(x, d)

# -----------------------------------------------------------------------------
# 1. RUTAS Y CONFIGURACION
# -----------------------------------------------------------------------------

DIR_PROYECTO  <- "."
DIR_PROCESSED <- file.path(DIR_PROYECTO, "data", "processed")
RUTA_MAESTRO  <- file.path(DIR_PROCESSED, "dataset_maestro.csv")
RUTA_CONFIG   <- file.path(DIR_PROYECTO,  "data", "config_global.RData")

if (!file.exists(RUTA_MAESTRO)) stop("Ejecuta primero el Modulo 06.")

if (file.exists(RUTA_CONFIG)) {
  load(RUTA_CONFIG)
  cat("Configuracion global cargada\n")
} else {
  TICKERS      <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")
  FECHA_INICIO <- as.Date("2025-01-01")
  FECHA_FIN    <- as.Date("2026-05-28")
}

RUTA_RES_CORR  <- file.path(DIR_PROCESSED, "resultados_correlaciones.csv")
RUTA_RES_GRAN  <- file.path(DIR_PROCESSED, "resultados_granger.csv")
RUTA_RES_OLS   <- file.path(DIR_PROCESSED, "resultados_ols.csv")
RUTA_RES_ARIMA <- file.path(DIR_PROCESSED, "resultados_arima.csv")
RUTA_RES_GARCH <- file.path(DIR_PROCESSED, "resultados_garch.csv")
RUTA_RES_DIR   <- file.path(DIR_PROCESSED, "resultados_direccional.csv")
RUTA_RESUMEN   <- file.path(DIR_PROCESSED, "resumen_modelos.csv")

# -----------------------------------------------------------------------------
# 2. CARGA DEL DATASET MAESTRO
# -----------------------------------------------------------------------------

cat("\nCargando dataset maestro...\n")

maestro <- read_csv(RUTA_MAESTRO, show_col_types = FALSE) %>%
  mutate(date = as.Date(date), ticker = as.character(ticker)) %>%
  arrange(ticker, date)

cat(sprintf("  Filas: %s | Columnas: %d\n", fmt(nrow(maestro)), ncol(maestro)))
cat(sprintf("  Tickers: %s\n", paste(sort(unique(maestro$ticker)), collapse = ", ")))
cat(sprintf("  Rango: %s a %s\n\n", min(maestro$date), max(maestro$date)))

VARS_SENT <- c(
  "sent_compuesto_total_lag1",
  "reddit_sent_compuesto_lag1",
  "noticias_sent_compuesto_lag1"
)

vars_faltantes <- setdiff(VARS_SENT, names(maestro))
if (length(vars_faltantes) > 0) {
  stop("Variables no encontradas: ", paste(vars_faltantes, collapse = ", "))
}

# =============================================================================
# BLOQUE A: CORRELACION PEARSON + SPEARMAN CON CORRECCION BONFERRONI
# =============================================================================

cat(strrep("=", 70), "\n")
cat("BLOQUE A: CORRELACIONES PEARSON + SPEARMAN\n")
cat(strrep("=", 70), "\n")

N_COMPARACIONES_CORR <- length(TICKERS) * length(VARS_SENT) * 2

resultados_corr <- tibble()

for (tick in TICKERS) {
  df_tick <- maestro %>% filter(ticker == tick) %>% arrange(date)
  
  for (var_sent in VARS_SENT) {
    df_pares <- df_tick %>% select(log_return, all_of(var_sent)) %>% drop_na()
    n_obs <- nrow(df_pares)
    if (n_obs < 10) next
    
    y <- df_pares$log_return
    x <- df_pares[[var_sent]]
    
    test_pear  <- tryCatch(cor.test(x, y, method = "pearson"),          error = function(e) NULL)
    test_spear <- tryCatch(cor.test(x, y, method = "spearman", exact = FALSE), error = function(e) NULL)
    
    resultados_corr <- bind_rows(resultados_corr, tibble(
      ticker         = tick,
      variable       = var_sent,
      n_obs          = n_obs,
      pearson_r      = if (!is.null(test_pear))  rnd(test_pear$estimate,  4) else NA_real_,
      pearson_t      = if (!is.null(test_pear))  rnd(test_pear$statistic, 4) else NA_real_,
      pearson_p_raw  = if (!is.null(test_pear))  rnd(test_pear$p.value,   6) else NA_real_,
      spearman_rho   = if (!is.null(test_spear)) rnd(test_spear$estimate, 4) else NA_real_,
      spearman_s     = if (!is.null(test_spear)) rnd(test_spear$statistic,4) else NA_real_,
      spearman_p_raw = if (!is.null(test_spear)) rnd(test_spear$p.value,  6) else NA_real_
    ))
  }
}

resultados_corr <- resultados_corr %>%
  mutate(
    pearson_p_bonf  = pmin(pearson_p_raw  * N_COMPARACIONES_CORR, 1),
    spearman_p_bonf = pmin(spearman_p_raw * N_COMPARACIONES_CORR, 1),
    pearson_sig  = case_when(pearson_p_bonf  < 0.01 ~ "***", pearson_p_bonf  < 0.05 ~ "**",
                             pearson_p_bonf  < 0.10 ~ "*",   TRUE ~ ""),
    spearman_sig = case_when(spearman_p_bonf < 0.01 ~ "***", spearman_p_bonf < 0.05 ~ "**",
                             spearman_p_bonf < 0.10 ~ "*",   TRUE ~ "")
  )

cat(sprintf("  N comparaciones Bonferroni: %d\n\n", N_COMPARACIONES_CORR))
for (v in VARS_SENT) {
  cat(sprintf("  [%s]\n", v))
  resultados_corr %>%
    filter(variable == v) %>%
    select(ticker, n_obs, pearson_r, pearson_p_bonf, pearson_sig,
           spearman_rho, spearman_p_bonf, spearman_sig) %>%
    print()
  cat("\n")
}

write_csv(resultados_corr, RUTA_RES_CORR)
cat(sprintf("  Guardado: %s\n\n", RUTA_RES_CORR))

# =============================================================================
# BLOQUE B: TEST DE CAUSALIDAD DE GRANGER
# =============================================================================

cat(strrep("=", 70), "\n")
cat("BLOQUE B: TEST DE CAUSALIDAD DE GRANGER\n")
cat(strrep("=", 70), "\n")

resultados_granger <- tibble()

VARS_GRANGER <- c("sent_compuesto_total", "reddit_sent_compuesto", "noticias_sent_compuesto")

for (tick in TICKERS) {
  df_tick <- maestro %>% filter(ticker == tick) %>% arrange(date)
  
  for (var_sent in VARS_GRANGER) {
    if (!var_sent %in% names(df_tick)) next
    
    for (lag_ord in 1:3) {
      df_gran <- df_tick %>% select(log_return, all_of(var_sent)) %>% drop_na()
      n_obs   <- nrow(df_gran)
      if (n_obs < lag_ord * 5 + 10) next
      
      test_gran <- tryCatch(
        suppressWarnings(grangertest(
          as.formula(paste("log_return ~", var_sent)),
          order = lag_ord, data = df_gran
        )),
        error = function(e) NULL
      )
      if (is.null(test_gran)) next
      
      resultados_granger <- bind_rows(resultados_granger, tibble(
        ticker           = tick,
        variable         = var_sent,
        lag              = lag_ord,
        n_obs            = n_obs,
        F_stat           = rnd(test_gran[2, "F"],      4),
        df1              = test_gran[2, "Df"],
        df2              = test_gran[2, "Res.Df"],
        p_valor          = rnd(test_gran[2, "Pr(>F)"], 6),
        significativo_10 = test_gran[2, "Pr(>F)"] < 0.10,
        significativo_05 = test_gran[2, "Pr(>F)"] < 0.05,
        significativo_01 = test_gran[2, "Pr(>F)"] < 0.01
      ))
    }
  }
}

cat("  Resumen Granger (sent_compuesto_total):\n")
resultados_granger %>%
  filter(variable == "sent_compuesto_total") %>%
  select(ticker, lag, F_stat, p_valor, significativo_05) %>%
  arrange(ticker, lag) %>%
  print(n = 30)

cat("\n  Casos significativos al 10%:\n")
resultados_granger %>%
  filter(significativo_10 == TRUE) %>%
  select(ticker, variable, lag, F_stat, p_valor) %>%
  print(n = 30)

write_csv(resultados_granger, RUTA_RES_GRAN)
cat(sprintf("\n  Guardado: %s\n\n", RUTA_RES_GRAN))

# =============================================================================
# BLOQUE C: REGRESION OLS CON ERRORES ROBUSTOS HC3
# =============================================================================

cat(strrep("=", 70), "\n")
cat("BLOQUE C: REGRESION OLS CON ERRORES ROBUSTOS HC3\n")
cat(strrep("=", 70), "\n")

ESPECIFICACIONES <- list(
  M0 = "log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3",
  M1 = "log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3 + reddit_sent_compuesto_lag1",
  M2 = "log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3 + noticias_sent_compuesto_lag1",
  M3 = "log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3 + sent_compuesto_total_lag1",
  M4 = "log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3 + reddit_sent_compuesto_lag1 + noticias_sent_compuesto_lag1"
)

resultados_ols <- tibble()

for (tick in TICKERS) {
  df_tick     <- maestro %>% filter(ticker == tick) %>% arrange(date)
  r2_adj_base <- NA_real_
  
  cat(sprintf("\n  [%s] Regresiones OLS:\n", tick))
  
  for (modelo_nm in names(ESPECIFICACIONES)) {
    formula_str <- ESPECIFICACIONES[[modelo_nm]]
    formula_obj <- as.formula(formula_str)
    vars_modelo <- all.vars(formula_obj)
    
    if (!all(vars_modelo %in% names(df_tick))) next
    
    df_modelo <- df_tick %>% select(all_of(vars_modelo)) %>% drop_na()
    n_obs     <- nrow(df_modelo)
    if (n_obs < 20) next
    
    fit <- tryCatch(lm(formula_obj, data = df_modelo), error = function(e) NULL)
    if (is.null(fit)) next
    
    vcov_hc3 <- tryCatch(vcovHC(fit, type = "HC3"), error = function(e) vcov(fit))
    coef_rob <- tryCatch(coeftest(fit, vcov = vcov_hc3), error = function(e) coeftest(fit))
    
    r2_adj  <- rnd(summary(fit)$adj.r.squared, 6)
    r2_raw  <- rnd(summary(fit)$r.squared, 6)
    aic_val <- rnd(AIC(fit), 4)
    bic_val <- rnd(BIC(fit), 4)
    f_stat  <- rnd(summary(fit)$fstatistic[1], 4)
    f_pval  <- rnd(pf(summary(fit)$fstatistic[1], summary(fit)$fstatistic[2],
                      summary(fit)$fstatistic[3], lower.tail = FALSE), 6)
    
    if (modelo_nm == "M0") r2_adj_base <- r2_adj
    mejora_r2 <- if (!is.na(r2_adj_base) && modelo_nm != "M0") rnd(r2_adj - r2_adj_base, 6) else NA_real_
    
    vars_sent_en_modelo <- intersect(VARS_SENT, names(coef(fit)))
    var_s <- if (length(vars_sent_en_modelo) > 0) vars_sent_en_modelo[1] else "none"
    
    coef_sent <- if (var_s != "none") rnd(coef_rob[var_s, "Estimate"],   4) else NA_real_
    se_sent   <- if (var_s != "none") rnd(coef_rob[var_s, "Std. Error"], 4) else NA_real_
    t_sent    <- if (var_s != "none") rnd(coef_rob[var_s, "t value"],    4) else NA_real_
    p_sent    <- if (var_s != "none") rnd(coef_rob[var_s, "Pr(>|t|)"],  6) else NA_real_
    sig_sent  <- if (!is.na(p_sent)) {
      if (p_sent < 0.01) "***" else if (p_sent < 0.05) "**" else if (p_sent < 0.10) "*" else ""
    } else ""
    
    resultados_ols <- bind_rows(resultados_ols, tibble(
      ticker = tick, modelo = modelo_nm, formula = formula_str, n_obs = n_obs,
      r2_ajustado = r2_adj, r2_bruto = r2_raw, mejora_r2_adj = mejora_r2,
      aic = aic_val, bic = bic_val, f_stat = f_stat, f_pval = f_pval,
      var_sentim = if (var_s != "none") var_s else NA_character_,
      coef_sent = coef_sent, se_sent_hc3 = se_sent, t_sent_rob = t_sent,
      p_sent_rob = p_sent, sig_sent = sig_sent
    ))
    
    cat(sprintf("    %s: R2adj=%s | mejora=%s | p_sent=%s %s\n",
                modelo_nm, r2_adj,
                ifelse(is.na(mejora_r2), "NA", mejora_r2),
                ifelse(is.na(p_sent), "NA", p_sent),
                sig_sent))
  }
}

write_csv(resultados_ols, RUTA_RES_OLS)
cat(sprintf("\n  Guardado: %s\n\n", RUTA_RES_OLS))

# =============================================================================
# BLOQUE D: ARIMA BASELINE — COMPARACION OUT-OF-SAMPLE
# =============================================================================

cat(strrep("=", 70), "\n")
cat("BLOQUE D: ARIMA BASELINE — COMPARACION OUT-OF-SAMPLE\n")
cat(strrep("=", 70), "\n")

TRAIN_PROP      <- 0.70
resultados_arima <- tibble()

for (tick in TICKERS) {
  df_tick <- maestro %>%
    filter(ticker == tick) %>% arrange(date) %>%
    select(date, log_return, sent_compuesto_total_lag1,
           log_return_lag1, log_return_lag2, log_return_lag3) %>%
    drop_na(log_return)
  
  n_total <- nrow(df_tick)
  n_train <- floor(n_total * TRAIN_PROP)
  n_test  <- n_total - n_train
  
  cat(sprintf("  [%s] n=%d | train=%d | test=%d\n", tick, n_total, n_train, n_test))
  if (n_test < 5) next
  
  errores_arima <- numeric(n_test)
  errores_ols   <- numeric(n_test)
  
  for (i in seq_len(n_test)) {
    idx_train   <- 1:(n_train + i - 1)
    idx_test    <- n_train + i
    y_test_real <- df_tick$log_return[idx_test]
    y_train     <- df_tick$log_return[idx_train]
    
    pred_arima <- tryCatch({
      fit_a <- auto.arima(y_train, max.p=3, max.q=3, stepwise=TRUE, approximation=TRUE)
      as.numeric(forecast(fit_a, h=1)$mean)
    }, error = function(e) mean(y_train, na.rm=TRUE))
    
    errores_arima[i] <- (y_test_real - pred_arima)^2
    
    df_tr_ols  <- df_tick[idx_train, ] %>%
      drop_na(log_return, sent_compuesto_total_lag1,
              log_return_lag1, log_return_lag2, log_return_lag3)
    df_te_ols  <- df_tick[idx_test, , drop=FALSE]
    
    pred_ols <- tryCatch({
      if (nrow(df_tr_ols) < 10 || is.na(df_te_ols$sent_compuesto_total_lag1)) {
        pred_arima
      } else {
        fit_o <- lm(log_return ~ log_return_lag1 + log_return_lag2 + log_return_lag3 +
                      sent_compuesto_total_lag1, data = df_tr_ols)
        predict(fit_o, newdata = df_te_ols)
      }
    }, error = function(e) pred_arima)
    
    errores_ols[i] <- (y_test_real - pred_ols)^2
  }
  
  rmse_arima  <- rnd(sqrt(mean(errores_arima, na.rm=TRUE)), 6)
  rmse_ols    <- rnd(sqrt(mean(errores_ols,   na.rm=TRUE)), 6)
  mejora_pct  <- rnd((rmse_arima - rmse_ols) / rmse_arima * 100, 2)
  
  fit_full    <- tryCatch(auto.arima(df_tick$log_return, stepwise=TRUE, approximation=TRUE),
                          error = function(e) NULL)
  orden_arima <- if (!is.null(fit_full)) {
    o <- arimaorder(fit_full)
    sprintf("ARIMA(%d,%d,%d)", o["p"], o["d"], o["q"])
  } else "ARIMA(?)"
  
  cat(sprintf("    RMSE ARIMA=%s | OLS+sent=%s | Mejora=%s%%\n",
              rmse_arima, rmse_ols, mejora_pct))
  
  resultados_arima <- bind_rows(resultados_arima, tibble(
    ticker = tick, n_total = n_total, n_train = n_train, n_test = n_test,
    orden_arima = orden_arima, rmse_arima = rmse_arima,
    rmse_ols_sent = rmse_ols, mejora_pct = mejora_pct, ols_mejora = rmse_ols < rmse_arima
  ))
}

cat("\n  Resumen ARIMA vs OLS:\n")
print(resultados_arima %>% select(ticker, orden_arima, rmse_arima, rmse_ols_sent, mejora_pct, ols_mejora))

write_csv(resultados_arima, RUTA_RES_ARIMA)
cat(sprintf("\n  Guardado: %s\n\n", RUTA_RES_ARIMA))

# =============================================================================
# BLOQUE E: GARCH(1,1)-X — SENTIMIENTO EN ECUACION DE VARIANZA
# =============================================================================
# NOTA METODOLOGICA:
# El coeficiente gamma converge a ~1e-8 (practicamente cero) con p~1 en todos
# los tickers. Esto es un resultado real, no un error de codigo. El optimizador
# fija gamma en el limite inferior porque:
#   (a) La cobertura de sentimiento es solo ~46% de los dias bursatiles,
#       rompiendo la continuidad que el GARCH necesita para estimar persistencia.
#   (b) El sentimiento opera sobre el NIVEL del retorno (Granger en AAPL),
#       no sobre su VARIANZA condicional.
# Se reporta tal como es: GARCH-X no mejora al GARCH puro (DELTA_AIC < 2).
# Referencia: Audrino et al. (2020), Ranco et al. (2015).

cat(strrep("=", 70), "\n")
cat("BLOQUE E: GARCH(1,1)-X — SENTIMIENTO EN ECUACION DE VARIANZA\n")
cat(strrep("=", 70), "\n")

resultados_garch <- tibble()

for (tick in TICKERS) {
  df_tick  <- maestro %>% filter(ticker == tick) %>% arrange(date) %>% drop_na(log_return)
  y_series <- df_tick$log_return * 100
  
  cat(sprintf("\n  [%s]\n", tick))
  
  spec_puro <- ugarchspec(
    variance.model     = list(model = "sGARCH", garchOrder = c(1, 1)),
    mean.model         = list(armaOrder = c(1, 0), include.mean = TRUE),
    distribution.model = "norm"
  )
  
  fit_puro <- tryCatch(
    suppressWarnings(ugarchfit(spec = spec_puro, data = y_series,
                               solver = "hybrid", solver.control = list(trace = 0))),
    error = function(e) NULL
  )
  
  aic_puro <- tryCatch(
    if (!is.null(fit_puro) && fit_puro@fit$convergence == 0)
      round(infocriteria(fit_puro)["Akaike", ], 6)
    else NA_real_,
    error = function(e) NA_real_
  )
  
  df_garch_x <- df_tick %>% drop_na(log_return, sent_compuesto_total_lag1)
  fit_x <- NULL; aic_x <- NA_real_; coef_gamma <- NA_real_; p_gamma <- NA_real_
  
  if (nrow(df_garch_x) >= 30) {
    y_x   <- df_garch_x$log_return * 100
    x_ext <- matrix(df_garch_x$sent_compuesto_total_lag1, ncol = 1)
    colnames(x_ext) <- "sent_lag1"
    
    spec_x <- ugarchspec(
      variance.model = list(model = "sGARCH", garchOrder = c(1,1),
                            external.regressors = x_ext),
      mean.model         = list(armaOrder = c(1,0), include.mean = TRUE),
      distribution.model = "norm"
    )
    
    fit_x <- tryCatch(
      suppressWarnings(ugarchfit(spec = spec_x, data = y_x,
                                 solver = "hybrid", solver.control = list(trace = 0))),
      error = function(e) NULL
    )
    
    if (!is.null(fit_x) && fit_x@fit$convergence == 0) {
      aic_x <- tryCatch(round(infocriteria(fit_x)["Akaike", ], 6), error = function(e) NA_real_)
      
      tryCatch({
        mat      <- fit_x@fit$matcoef
        coef_vec <- coef(fit_x)
        idx_mat  <- which(grepl("vxreg", rownames(mat), ignore.case = TRUE))
        idx_coef <- grep("vxreg", names(coef_vec), ignore.case = TRUE)
        
        # Usar 8 decimales para no perder valores del orden 1e-8
        coef_gamma <- if (length(idx_coef) > 0) round(as.numeric(coef_vec[idx_coef[1]]), 8) else NA_real_
        p_gamma    <- if (length(idx_mat) > 0 && ncol(mat) >= 4)
          round(as.numeric(mat[idx_mat[1], 4]), 6) else NA_real_
      }, error = function(e) message("    Error extrayendo gamma: ", e$message))
    }
  } else {
    message(sprintf("    Pocas obs GARCH-X: %s (n=%d)", tick, nrow(df_garch_x)))
  }
  
  delta_aic   <- if (!is.na(aic_puro) && !is.na(aic_x)) round(aic_puro - aic_x, 4) else NA_real_
  mejora_sust <- if (!is.na(delta_aic)) delta_aic > 2 else NA
  
  cat(sprintf("    AIC puro=%s | AIC-X=%s | DELTA=%s | mejora_sust=%s\n",
              aic_puro, aic_x, delta_aic, mejora_sust))
  cat(sprintf("    gamma=%s | p_gamma=%s\n", coef_gamma, p_gamma))
  
  resultados_garch <- bind_rows(resultados_garch, tibble(
    ticker = tick, n_obs_puro = length(y_series), n_obs_x = nrow(df_garch_x),
    aic_puro = aic_puro, aic_x = aic_x, delta_aic = delta_aic, mejora_sust = mejora_sust,
    coef_gamma = coef_gamma, p_gamma = p_gamma,
    sig_gamma = case_when(is.na(p_gamma) ~ "", p_gamma < 0.01 ~ "***",
                          p_gamma < 0.05 ~ "**", p_gamma < 0.10 ~ "*", TRUE ~ ""),
    convergencia_puro = if (!is.null(fit_puro)) fit_puro@fit$convergence == 0 else FALSE,
    convergencia_x    = if (!is.null(fit_x))    fit_x@fit$convergence == 0    else FALSE
  ))
}

cat("\n  Resumen GARCH:\n")
print(resultados_garch %>%
        select(ticker, n_obs_puro, n_obs_x, aic_puro, aic_x,
               delta_aic, mejora_sust, coef_gamma, p_gamma, sig_gamma))

write_csv(resultados_garch, RUTA_RES_GARCH)
cat(sprintf("\n  Guardado: %s\n\n", RUTA_RES_GARCH))

# =============================================================================
# BLOQUE F: PRECISION DIRECCIONAL VS BENCHMARK 50%
# =============================================================================

cat(strrep("=", 70), "\n")
cat("BLOQUE F: PRECISION DIRECCIONAL VS BENCHMARK 50%\n")
cat(strrep("=", 70), "\n")

resultados_dir <- tibble()

VARS_DIR <- c("sent_compuesto_total_lag1",
              "reddit_sent_compuesto_lag1",
              "noticias_sent_compuesto_lag1")

for (tick in TICKERS) {
  df_tick <- maestro %>% filter(ticker == tick) %>% arrange(date)
  
  for (var_sent in VARS_DIR) {
    df_dir <- df_tick %>%
      select(log_return, all_of(var_sent)) %>% drop_na() %>%
      filter(abs(.data[[var_sent]]) > 1e-6)
    
    n_obs <- nrow(df_dir)
    if (n_obs < 10) next
    
    df_eval    <- data.frame(pred = sign(df_dir[[var_sent]]),
                             real = sign(df_dir$log_return)) %>% filter(real != 0)
    n_eval     <- nrow(df_eval)
    n_aciertos <- sum(df_eval$pred == df_eval$real)
    if (n_eval < 5) next
    
    precision <- rnd(n_aciertos / n_eval, 4)
    test_bin  <- tryCatch(binom.test(n_aciertos, n_eval, p=0.50, alternative="greater"),
                          error = function(e) NULL)
    
    resultados_dir <- bind_rows(resultados_dir, tibble(
      ticker      = tick,
      variable    = var_sent,
      n_obs       = n_obs,
      n_eval      = n_eval,
      n_aciertos  = n_aciertos,
      precision   = precision,
      p_binom     = if (!is.null(test_bin)) rnd(test_bin$p.value,     6) else NA_real_,
      ci_lower_95 = if (!is.null(test_bin)) rnd(test_bin$conf.int[1], 4) else NA_real_,
      ci_upper_95 = if (!is.null(test_bin)) rnd(test_bin$conf.int[2], 4) else NA_real_,
      sig_dir     = case_when(
        is.null(test_bin) | is.na(test_bin$p.value) ~ "",
        test_bin$p.value < 0.01 ~ "***",
        test_bin$p.value < 0.05 ~ "**",
        test_bin$p.value < 0.10 ~ "*",
        TRUE ~ ""
      ),
      supera_50pct = precision > 0.50
    ))
  }
}

cat("  Precision direccional (sent_compuesto_total_lag1):\n")
resultados_dir %>%
  filter(variable == "sent_compuesto_total_lag1") %>%
  select(ticker, n_eval, n_aciertos, precision, p_binom, sig_dir, supera_50pct) %>%
  print()

cat("\n  Precision media por variable:\n")
resultados_dir %>%
  group_by(variable) %>%
  summarise(
    precision_media = rnd(mean(precision, na.rm=TRUE), 4),
    n_supera_50pct  = sum(supera_50pct, na.rm=TRUE),
    n_sig_10pct     = sum(p_binom < 0.10, na.rm=TRUE),
    .groups = "drop"
  ) %>% print()

write_csv(resultados_dir, RUTA_RES_DIR)
cat(sprintf("\n  Guardado: %s\n\n", RUTA_RES_DIR))

# =============================================================================
# RESUMEN EJECUTIVO
# =============================================================================

cat(strrep("=", 70), "\n")
cat("RESUMEN EJECUTIVO — TABLA MAESTRA\n")
cat(strrep("=", 70), "\n")

resumen_final <- tibble(ticker = TICKERS) %>%
  left_join(
    resultados_corr %>% filter(variable == "sent_compuesto_total_lag1") %>%
      select(ticker, pearson_r, pearson_p_bonf, pearson_sig, spearman_rho, spearman_p_bonf, spearman_sig),
    by = "ticker"
  ) %>%
  left_join(
    resultados_granger %>% filter(variable == "sent_compuesto_total", lag == 1) %>%
      select(ticker, F_stat_gran = F_stat, p_granger = p_valor, sig_gran = significativo_05),
    by = "ticker"
  ) %>%
  left_join(
    resultados_ols %>% filter(modelo == "M3") %>%
      select(ticker, n_obs_ols = n_obs, r2_adj_m3 = r2_ajustado, mejora_r2_m3 = mejora_r2_adj,
             coef_sent_m3 = coef_sent, p_sent_m3 = p_sent_rob, sig_ols = sig_sent),
    by = "ticker"
  ) %>%
  left_join(
    resultados_arima %>%
      select(ticker, orden_arima, rmse_arima, rmse_ols_sent, mejora_pct_arima = mejora_pct),
    by = "ticker"
  ) %>%
  left_join(
    resultados_garch %>%
      select(ticker, delta_aic, mejora_sust, coef_gamma, p_gamma, sig_gamma),
    by = "ticker"
  ) %>%
  left_join(
    resultados_dir %>% filter(variable == "sent_compuesto_total_lag1") %>%
      select(ticker, precision_dir = precision, p_binom, sig_dir, supera_50pct),
    by = "ticker"
  )

cat("\nTabla resumen:\n")
resumen_final %>%
  select(ticker, pearson_r, pearson_sig, p_granger, sig_gran,
         r2_adj_m3, mejora_r2_m3, sig_ols,
         rmse_arima, rmse_ols_sent, mejora_pct_arima,
         delta_aic, mejora_sust, precision_dir, sig_dir) %>%
  print(n = 10)

write_csv(resumen_final, RUTA_RESUMEN)
cat(sprintf("\nGuardado: %s\n", RUTA_RESUMEN))

# =============================================================================
# VERIFICACION FINAL
# =============================================================================

cat("\n")
cat(strrep("=", 70), "\n")
cat("VERIFICACION FINAL\n")
cat(strrep("=", 70), "\n")
cat(sprintf("Directorio: %s\n\n", normalizePath(DIR_PROCESSED)))

archivos_requeridos <- c(
  "resultados_correlaciones.csv", "resultados_granger.csv",
  "resultados_ols.csv", "resultados_arima.csv",
  "resultados_garch.csv", "resultados_direccional.csv",
  "resumen_modelos.csv"
)

todo_ok <- TRUE
for (nm in archivos_requeridos) {
  ruta_ver <- file.path(DIR_PROCESSED, nm)
  if (file.exists(ruta_ver)) {
    n_f <- tryCatch(nrow(read.csv(ruta_ver)), error = function(e) NA_integer_)
    cat(sprintf("  [OK]    %-45s %s filas\n", nm, fmt(n_f)))
  } else {
    cat(sprintf("  [FALTA] %s\n", nm))
    todo_ok <- FALSE
  }
}

cat("\n")
cat(if (todo_ok) "MODULO 07 COMPLETADO.\n" else "ATENCION: faltan archivos.\n")
cat(strrep("=", 70), "\n")
cat("Siguiente paso: 08_visualization.R\n")
cat(strrep("=", 70), "\n")




noticias <- read_csv("data/raw/noticias_completas.csv", show_col_types = FALSE)
cat(sprintf("Total noticias: %d\n", nrow(noticias)))
cat(sprintf("Rango fechas:   %s → %s\n", min(noticias$date), max(noticias$date)))
cat("Meses:\n")
print(noticias |> mutate(mes = format(date, "%Y-%m")) |> count(mes), n = 20)
