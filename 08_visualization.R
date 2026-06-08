# =============================================================================
# TFG: ANÁLISIS DE SENTIMIENTO EN EL S&P 500
# Grado en Inteligencia y Analitica de Negocios — Universitat de Valencia
# =============================================================================
# MODULO 08: VISUALIZACIONES — VERSION DEFINITIVA
# =============================================================================
# Figuras generadas:
#   Fig 1 — Evolucion temporal sentimiento vs precio (NVDA)
#   Fig 2 — Heatmap de correlaciones sentimiento-retorno
#   Fig 3 — Estadistico F del test de Granger
#   Fig 4 — Precision direccional vs benchmark 50%
#   Fig 5 — Distribucion sentimiento por empresa y fuente (violin + boxplot)
#   Fig A1 — Evolucion comparativa 6 empresas (Anexo)
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENTORNO Y PAQUETES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
set.seed(42)

paquetes_necesarios <- c(
  "tidyverse", "readr", "lubridate", "glue",
  "scales", "patchwork", "ggtext"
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

# -----------------------------------------------------------------------------
# 1. RUTAS Y DIRECTORIOS
# -----------------------------------------------------------------------------

DIR_PROYECTO  <- "."
DIR_PROCESSED <- file.path(DIR_PROYECTO, "data", "processed")
DIR_FIGURAS   <- file.path(DIR_PROYECTO, "figuras")

if (!dir.exists(DIR_FIGURAS)) dir.create(DIR_FIGURAS, recursive = TRUE)

RUTA_MAESTRO  <- file.path(DIR_PROCESSED, "dataset_maestro.csv")
RUTA_CORR     <- file.path(DIR_PROCESSED, "resultados_correlaciones.csv")
RUTA_GRANGER  <- file.path(DIR_PROCESSED, "resultados_granger.csv")
RUTA_DIR      <- file.path(DIR_PROCESSED, "resultados_direccional.csv")
RUTA_SENT_RED <- file.path(DIR_PROCESSED, "sentimiento_reddit.csv")
RUTA_SENT_NOT <- file.path(DIR_PROCESSED, "sentimiento_noticias.csv")
RUTA_PRECIOS  <- file.path(DIR_PROCESSED, "precios_historicos.csv")
RUTA_CONFIG   <- file.path(DIR_PROYECTO,  "data", "config_global.RData")

for (ruta in c(RUTA_MAESTRO, RUTA_CORR, RUTA_GRANGER, RUTA_DIR,
               RUTA_SENT_RED, RUTA_SENT_NOT, RUTA_PRECIOS)) {
  if (!file.exists(ruta)) stop("Archivo no encontrado: ", ruta)
}

if (file.exists(RUTA_CONFIG)) {
  load(RUTA_CONFIG)
  cat("Configuracion global cargada\n")
} else {
  TICKERS      <- c("AAPL", "MSFT", "NVDA", "AMZN", "META", "GOOGL")
  FECHA_INICIO <- as.Date("2025-01-01")
  FECHA_FIN    <- as.Date("2026-05-28")
}

EMPRESA_NOMBRES <- c(
  AAPL = "Apple", MSFT = "Microsoft", NVDA = "NVIDIA",
  AMZN = "Amazon", META = "Meta",     GOOGL = "Alphabet"
)

# -----------------------------------------------------------------------------
# 2. TEMA Y PALETAS
# -----------------------------------------------------------------------------

# Colores por fuente — definidos como vectores simples sin alpha()
# para que scale_fill_manual los encuentre correctamente
COLOR_REDDIT   <- "#E8572A"
COLOR_NOTICIAS <- "#2176AE"
COLOR_TOTAL    <- "#3D3D3D"

COLORES_FUENTE <- c(
  "Reddit"   = COLOR_REDDIT,
  "Noticias" = COLOR_NOTICIAS,
  "Total"    = COLOR_TOTAL
)

COLORES_TICKER <- c(
  "AAPL"  = "#1B4F8A", "MSFT"  = "#2CA02C",
  "NVDA"  = "#76B900", "AMZN"  = "#FF9900",
  "META"  = "#1877F2", "GOOGL" = "#EA4335"
)

tema_tfg <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 12, hjust = 0,
                                    margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 10, hjust = 0, color = "grey40",
                                    margin = margin(b = 8)),
    plot.caption     = element_text(size = 8, color = "grey50", hjust = 0,
                                    margin = margin(t = 8)),
    axis.title       = element_text(size = 10),
    axis.text        = element_text(size = 9, color = "grey30"),
    axis.ticks       = element_line(color = "grey70", linewidth = 0.3),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    panel.border     = element_rect(color = "grey80", fill = NA, linewidth = 0.5),
    legend.position  = "bottom",
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 9),
    legend.key.size  = unit(0.5, "cm"),
    strip.text       = element_text(size = 10, face = "bold"),
    strip.background = element_rect(fill = "grey95", color = "grey80"),
    plot.margin      = margin(12, 12, 8, 12)
  )

DPI   <- 300
ANCHO <- 8
ALTO  <- 5

cat("Tema y paleta configurados\n\n")

# -----------------------------------------------------------------------------
# 3. CARGA DE DATOS
# -----------------------------------------------------------------------------

cat("Cargando datasets...\n")

maestro <- read_csv(RUTA_MAESTRO, show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

corr_df    <- read_csv(RUTA_CORR,     show_col_types = FALSE)
granger_df <- read_csv(RUTA_GRANGER,  show_col_types = FALSE)
dir_df     <- read_csv(RUTA_DIR,      show_col_types = FALSE)

sent_reddit <- read_csv(RUTA_SENT_RED, show_col_types = FALSE) %>%
  mutate(date = as.Date(date), fuente = "Reddit")

sent_noticias <- read_csv(RUTA_SENT_NOT, show_col_types = FALSE) %>%
  mutate(date = as.Date(date), fuente = "Noticias")

precios <- read_csv(RUTA_PRECIOS, show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

cat(sprintf("  Maestro: %s | Granger: %s | Direccional: %s\n",
            fmt(nrow(maestro)), fmt(nrow(granger_df)), fmt(nrow(dir_df))))
cat(sprintf("  Reddit: %s | Noticias: %s | Precios: %s\n\n",
            fmt(nrow(sent_reddit)), fmt(nrow(sent_noticias)), fmt(nrow(precios))))


# =============================================================================
# FIGURA 1: DISTRIBUCION SENTIMIENTO POR EMPRESA Y FUENTE
# =============================================================================
# FIX colores: definir los valores de fill ANTES de aplicar alpha(),
# usando los vectores COLOR_REDDIT y COLOR_NOTICIAS directamente.
# scale_fill_manual busca los nombres "Reddit" y "Noticias" en la columna
# fuente del dataframe — si los valores del vector tienen alpha() aplicado
# al nombre, R no los encuentra. Solucion: aplicar alpha() solo al valor
# hexadecimal, no al nombre del vector.

cat("Generando Figura 1...\n")

sent_combinado <- bind_rows(
  sent_reddit   %>% select(ticker, date, sent_compuesto, fuente),
  sent_noticias %>% select(ticker, date, sent_compuesto, fuente)
) %>%
  filter(!is.na(sent_compuesto)) %>%
  mutate(
    empresa = factor(EMPRESA_NOMBRES[ticker], levels = EMPRESA_NOMBRES[TICKERS]),
    fuente  = factor(fuente, levels = c("Reddit", "Noticias"))  # factor explicito
  )

medias_sent <- sent_combinado %>%
  group_by(empresa, fuente) %>%
  summarise(media = mean(sent_compuesto, na.rm = TRUE), .groups = "drop")

n_obs_grupo <- sent_combinado %>%
  group_by(empresa, fuente) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(label_n = paste0("n=", n))

fig5 <- ggplot(sent_combinado,
               aes(x = empresa, y = sent_compuesto, fill = fuente)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "grey40", linewidth = 0.5) +
  geom_violin(alpha = 0.55, trim = TRUE, scale = "width",
              position = position_dodge(width = 0.85)) +
  geom_boxplot(width = 0.12, alpha = 0.85,
               outlier.size = 0.5, outlier.alpha = 0.25, coef = 1.5,
               position = position_dodge(width = 0.85),
               show.legend = FALSE) +
  geom_point(data    = medias_sent,
             mapping = aes(y = media, group = fuente),
             shape = 18, size = 3, color = "black",
             position = position_dodge(width = 0.85),
             show.legend = FALSE) +
  geom_text(data    = n_obs_grupo,
            mapping = aes(y = -1.08, label = label_n, group = fuente),
            size = 2.2, color = "grey50",
            position = position_dodge(width = 0.85),
            show.legend = FALSE) +
  # FIX: aplicar alpha() directamente al valor hex, no al nombre del vector
  scale_fill_manual(
    values = c(
      "Reddit"   = adjustcolor(COLOR_REDDIT,   alpha.f = 0.65),
      "Noticias" = adjustcolor(COLOR_NOTICIAS, alpha.f = 0.65)
    ),
    name = "Fuente"
  ) +
  scale_y_continuous(
    limits = c(-1.18, 1.05),
    breaks = c(-1, -0.5, 0, 0.5, 1),
    labels = c("-1", "-0.5", "0", "0.5", "1")
  ) +
  labs(title    = "Figura 1. Distribucion del indice de sentimiento compuesto por empresa y fuente",
       subtitle = "Violin: distribucion completa. Caja: Q1-Q3 y mediana. Rombo negro: media aritmetica.",
       x = "Empresa", y = "Indice de sentimiento compuesto [-1, +1]",
       caption = "Fuente: elaboracion propia. Linea discontinua: sentimiento neutro (0). n = dias con dato.") +
  tema_tfg +
  theme(axis.text.x = element_text(angle = 20, hjust = 1, size = 9))

ggsave(file.path(DIR_FIGURAS, "fig1_distribucion_sentimiento.png"),
       fig5, width = ANCHO * 1.1, height = ALTO, dpi = DPI, bg = "white")
cat("  Guardada: fig1_distribucion_sentimiento.png\n")


# =============================================================================
# FIGURA 2: EVOLUCION TEMPORAL SENTIMIENTO VS PRECIO — NVDA
# =============================================================================

cat("Generando Figura 2...\n")

precio_nvda <- precios %>%
  filter(ticker == "NVDA", date >= FECHA_INICIO, date <= FECHA_FIN) %>%
  select(date, adj_close)

sent_nvda_ma <- bind_rows(
  sent_reddit   %>% filter(ticker == "NVDA") %>% select(date, sent_compuesto, fuente),
  sent_noticias %>% filter(ticker == "NVDA") %>% select(date, sent_compuesto, fuente)
) %>%
  filter(date >= FECHA_INICIO, date <= FECHA_FIN) %>%
  group_by(fuente) %>% arrange(date) %>%
  mutate(sent_ma7 = zoo::rollmean(sent_compuesto, k = 7, fill = NA, align = "right")) %>%
  ungroup()

p1a <- ggplot(precio_nvda, aes(x = date, y = adj_close)) +
  geom_area(alpha = 0.08, fill = COLORES_TICKER["NVDA"]) +
  geom_line(color = COLORES_TICKER["NVDA"], linewidth = 0.7) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "2 months",
               limits = c(FECHA_INICIO, FECHA_FIN)) +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(title    = "Figura 2. Evolucion temporal del sentimiento y precio de NVIDIA (NVDA)",       
       subtitle = "Panel A: Precio de cierre ajustado",
       x = NULL, y = "Precio ($)") +
  tema_tfg +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        plot.margin = margin(12, 12, 2, 12))

p1b <- ggplot(sent_nvda_ma, aes(x = date, color = fuente, fill = fuente)) +
  geom_point(aes(y = sent_compuesto), alpha = 0.2, size = 0.8) +
  geom_line(aes(y = sent_ma7), linewidth = 0.9, na.rm = TRUE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.4) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "2 months",
               limits = c(FECHA_INICIO, FECHA_FIN)) +
  scale_y_continuous(limits = c(-1, 1), breaks = c(-1, -0.5, 0, 0.5, 1)) +
  scale_color_manual(values = COLORES_FUENTE[c("Reddit", "Noticias")], name = "Fuente") +
  scale_fill_manual(values  = COLORES_FUENTE[c("Reddit", "Noticias")], name = "Fuente") +
  labs(subtitle = "Panel B: Indice de sentimiento compuesto diario (media movil 7 dias)",
       x = "Fecha", y = "Sentimiento [-1, +1]",
       caption = "Fuente: elaboracion propia. Puntos: valores diarios. Linea: media movil 7 dias.") +
  tema_tfg +
  theme(plot.margin = margin(2, 12, 8, 12))

fig1 <- p1a / p1b + plot_layout(heights = c(1.4, 1))

ggsave(file.path(DIR_FIGURAS, "fig2_sentimiento_precio_nvda.png"),
       fig1, width = ANCHO, height = ALTO * 1.6, dpi = DPI, bg = "white")
cat("  Guardada: fig2_sentimiento_precio_nvda.png\n")

# =============================================================================
# FIGURA 3: HEATMAP DE CORRELACIONES
# =============================================================================

cat("Generando Figura 3...\n")

heatmap_data <- corr_df %>%
  mutate(
    fuente_label = case_when(
      variable == "reddit_sent_compuesto_lag1"   ~ "Reddit",
      variable == "noticias_sent_compuesto_lag1" ~ "Noticias",
      variable == "sent_compuesto_total_lag1"    ~ "Total",
      TRUE ~ variable
    ),
    empresa     = EMPRESA_NOMBRES[ticker],
    sig_label   = ifelse(!is.na(pearson_p_raw) & pearson_p_raw < 0.05, "*", ""),
    label_celda = sprintf("%.3f%s", pearson_r, sig_label),
    pearson_r   = as.numeric(pearson_r)
  ) %>%
  group_by(ticker) %>%
  mutate(r_medio = mean(pearson_r, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    empresa = factor(empresa, levels = rev(
      EMPRESA_NOMBRES[TICKERS[order(tapply(pearson_r,
                                           match(ticker, TICKERS),
                                           mean, na.rm = TRUE))]]
    )),
    fuente_label = factor(fuente_label, levels = c("Reddit", "Noticias", "Total"))
  )

fig2 <- ggplot(heatmap_data, aes(x = fuente_label, y = empresa, fill = pearson_r)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = label_celda), size = 3.2, color = "black", fontface = "bold") +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-0.25, 0.25), oob = scales::squish,
                       name = "Pearson r", labels = function(x) sprintf("%.2f", x)) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(title    = "Figura 3. Correlacion de Pearson entre sentimiento (t-1) y retorno logaritmico (t)",
       subtitle = "Valores en cada celda: r de Pearson. Asterisco (*): p < 0.05 sin correccion multiple.",
       x = "Fuente de sentimiento", y = NULL,
       caption = "Fuente: elaboracion propia. Lag t-1: sentimiento del dia anterior al retorno.") +
  tema_tfg +
  theme(legend.position = "right", axis.text.x = element_text(face = "bold", size = 10),
        panel.grid = element_blank(),
        panel.border = element_rect(color = "grey60", fill = NA, linewidth = 0.8))

ggsave(file.path(DIR_FIGURAS, "fig3_heatmap_correlaciones.png"),
       fig2, width = ANCHO * 0.85, height = ALTO, dpi = DPI, bg = "white")
cat("  Guardada: fig3_heatmap_correlaciones.png\n")

# =============================================================================
# FIGURA 4: ESTADISTICO F DE GRANGER
# =============================================================================

cat("Generando Figura 4...\n")

granger_plot <- granger_df %>%
  mutate(
    empresa      = EMPRESA_NOMBRES[ticker],
    lag_label    = paste0("Lag ", lag),
    fuente_label = case_when(
      variable == "sent_compuesto_total"    ~ "Total combinado",
      variable == "reddit_sent_compuesto"   ~ "Reddit",
      variable == "noticias_sent_compuesto" ~ "Noticias",
      TRUE ~ variable
    ),
    sig_nivel = case_when(
      p_valor < 0.01 ~ "p < 0.01",
      p_valor < 0.05 ~ "p < 0.05",
      p_valor < 0.10 ~ "p < 0.10",
      TRUE           ~ "No sig."
    ),
    sig_nivel    = factor(sig_nivel, levels = c("p < 0.01", "p < 0.05",
                                                "p < 0.10", "No sig.")),
    lag_label    = factor(lag_label, levels = c("Lag 1", "Lag 2", "Lag 3")),
    fuente_label = factor(fuente_label, levels = c("Noticias", "Reddit", "Total combinado"))
  ) %>%
  filter(!is.na(F_stat))

F_CRITICO_05 <- qf(0.95, df1 = 1, df2 = 150)

# Etiqueta F critico usando nombre real del primer nivel de empresa
primera_emp_granger <- sort(unique(granger_plot$empresa))[1]
fcrit_labels <- data.frame(
  fuente_label = factor(c("Noticias", "Reddit", "Total combinado"),
                        levels = c("Noticias", "Reddit", "Total combinado")),
  empresa = primera_emp_granger,
  y_pos   = F_CRITICO_05 + 0.25,
  label   = sprintf("F crit. 5%% = %.2f", F_CRITICO_05)
)

fig3 <- ggplot(granger_plot,
               aes(x = empresa, y = F_stat, fill = sig_nivel, alpha = lag_label)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  geom_hline(yintercept = F_CRITICO_05, linetype = "dashed",
             color = "black", linewidth = 0.6) +
  geom_text(data = fcrit_labels,
            mapping = aes(x = empresa, y = y_pos, label = label),
            inherit.aes = FALSE, hjust = -0.05, size = 2.8, color = "black") +
  scale_fill_manual(
    values = c("p < 0.01" = "#B2182B", "p < 0.05" = "#E8572A",
               "p < 0.10" = "#F4A582", "No sig."  = "grey75"),
    name = "Significancia"
  ) +
  scale_alpha_manual(
    values = c("Lag 1" = 1.0, "Lag 2" = 0.70, "Lag 3" = 0.40),
    name   = "Rezago"
  ) +
  facet_wrap(~ fuente_label, ncol = 3) +
  labs(title    = "Figura 4. Estadistico F del test de causalidad de Granger por empresa y rezago",
       subtitle = "Barras por rezago (opacidad decreciente: lag 1 > 2 > 3). Linea discontinua: F critico al 5%.",
       x = "Empresa", y = "Estadistico F",
       caption = "Fuente: elaboracion propia. H0: el sentimiento no causa en sentido Granger el retorno.") +
  tema_tfg +
  theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
        legend.box  = "horizontal")

ggsave(file.path(DIR_FIGURAS, "fig4_granger_F_stat.png"),
       fig3, width = ANCHO * 1.3, height = ALTO, dpi = DPI, bg = "white")
cat("  Guardada: fig4_granger_F_stat.png\n")

# =============================================================================
# FIGURA 5: PRECISION DIRECCIONAL VS BENCHMARK 50%
# =============================================================================

cat("Generando Figura 5...\n")

dir_plot <- dir_df %>%
  mutate(
    empresa      = EMPRESA_NOMBRES[ticker],
    fuente_label = case_when(
      variable == "sent_compuesto_total_lag1"    ~ "Total combinado",
      variable == "reddit_sent_compuesto_lag1"   ~ "Reddit",
      variable == "noticias_sent_compuesto_lag1" ~ "Noticias",
      TRUE ~ variable
    ),
    precision_pct = precision * 100,
    ci_lower_pct  = ci_lower_95 * 100,
    color_punto   = case_when(
      p_binom < 0.05 ~ "Significativo (p<0.05)",
      p_binom < 0.10 ~ "Marginal (p<0.10)",
      TRUE           ~ "No significativo"
    ),
    color_punto  = factor(color_punto,
                          levels = c("Significativo (p<0.05)",
                                     "Marginal (p<0.10)", "No significativo")),
    fuente_label = factor(fuente_label,
                          levels = c("Reddit", "Noticias", "Total combinado"))
  )

# Etiqueta benchmark con coordenada discreta (nombre de empresa)
primera_emp_dir <- sort(unique(dir_plot$empresa))[1]
benchmark_labels <- data.frame(
  fuente_label = factor(c("Reddit", "Noticias", "Total combinado"),
                        levels = c("Reddit", "Noticias", "Total combinado")),
  empresa = primera_emp_dir,
  y_pos   = 51.8,
  label   = "Benchmark 50%"
)

fig4 <- ggplot(dir_plot, aes(x = empresa, y = precision_pct, color = color_punto)) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "grey40", linewidth = 0.7) +
  geom_text(data = benchmark_labels,
            mapping = aes(x = empresa, y = y_pos, label = label),
            inherit.aes = FALSE, hjust = -0.05, size = 2.8, color = "grey40") +
  geom_errorbar(aes(ymin = ci_lower_pct, ymax = 100),
                width = 0.25, linewidth = 0.5, alpha = 0.6) +
  geom_point(size = 3.5, shape = 19) +
  geom_text(aes(label = sprintf("%.1f%%", precision_pct)),
            vjust = -1.1, size = 2.8, show.legend = FALSE) +
  scale_color_manual(
    values = c("Significativo (p<0.05)" = "#B2182B",
               "Marginal (p<0.10)"      = "#E8572A",
               "No significativo"       = "grey55"),
    name = "Nivel de significancia\n(test binomial unilateral)"
  ) +
  scale_y_continuous(limits = c(28, 75),
                     breaks = c(30, 40, 50, 60, 70),
                     labels = function(x) paste0(x, "%")) +
  facet_wrap(~ fuente_label, ncol = 3) +
  labs(title    = "Figura 5. Precision direccional del sentimiento vs benchmark del 50%",
       subtitle = "Puntos: tasa de acierto en prediccion de direccion (sube/baja). Barras: IC 95% inferior.",
       x = "Empresa", y = "Precision direccional (%)",
       caption = "Fuente: elaboracion propia. H0: precision <= 50%. Test binomial unilateral.") +
  tema_tfg +
  theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8))

ggsave(file.path(DIR_FIGURAS, "fig5_precision_direccional.png"),
       fig4, width = ANCHO * 1.3, height = ALTO, dpi = DPI, bg = "white")
cat("  Guardada: fig5_precision_direccional.png\n")


# =============================================================================
# FIGURA A1: EVOLUCION COMPARATIVA 6 EMPRESAS — REDDIT (ANEXO)
# =============================================================================

cat("Generando Figura A1...\n")

sent_all_reddit <- sent_reddit %>%
  filter(!is.na(sent_compuesto)) %>%
  mutate(empresa = EMPRESA_NOMBRES[ticker]) %>%
  group_by(ticker, empresa) %>% arrange(date) %>%
  mutate(sent_ma14 = zoo::rollmean(sent_compuesto, k = 14,
                                   fill = NA, align = "right")) %>%
  ungroup() %>%
  filter(date >= FECHA_INICIO, date <= FECHA_FIN)

fig_a1 <- ggplot(sent_all_reddit, aes(x = date, y = sent_ma14, color = ticker)) +
  geom_line(linewidth = 0.7, na.rm = TRUE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50", linewidth = 0.4) +
  scale_color_manual(values = COLORES_TICKER, labels = EMPRESA_NOMBRES, name = "Empresa") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "2 months",
               limits = c(FECHA_INICIO, FECHA_FIN)) +
  scale_y_continuous(limits = c(-0.8, 0.8)) +
  labs(title    = "Figura A1. Evolucion del sentimiento compuesto (Reddit) — media movil 14 dias",
       subtitle = "Comparativa de las 6 empresas analizadas. Linea discontinua: sentimiento neutro (0).",
       x = "Fecha", y = "Sentimiento compuesto (MA14)",
       caption = "Fuente: elaboracion propia.") +
  tema_tfg +
  theme(legend.position = "right")

ggsave(file.path(DIR_FIGURAS, "fig_a1_sentimiento_todas_empresas.png"),
       fig_a1, width = ANCHO * 1.2, height = ALTO, dpi = DPI, bg = "white")
cat("  Guardada: fig_a1_sentimiento_todas_empresas.png\n\n")

# =============================================================================
# VERIFICACION FINAL
# =============================================================================

cat(strrep("=", 70), "\n")
cat("VERIFICACION FINAL — MODULO 08\n")
cat(strrep("=", 70), "\n")
cat(sprintf("Directorio: %s\n\n", normalizePath(DIR_FIGURAS)))


figuras_requeridas <- c(
  "fig1_distribucion_sentimiento.png",
  "fig2_sentimiento_precio_nvda.png",
  "fig3_heatmap_correlaciones.png",
  "fig4_granger_F_stat.png",
  "fig5_precision_direccional.png",
  "fig_a1_sentimiento_todas_empresas.png"
)

todo_ok <- TRUE
for (nm in figuras_requeridas) {
  ruta_fig <- file.path(DIR_FIGURAS, nm)
  if (file.exists(ruta_fig)) {
    tam_kb <- round(file.size(ruta_fig) / 1024, 1)
    cat(sprintf("  [OK]    %-52s %.1f KB\n", nm, tam_kb))
  } else {
    cat(sprintf("  [FALTA] %s\n", nm))
    todo_ok <- FALSE
  }
}

cat("\n")
cat(if (todo_ok) "MODULO 08 COMPLETADO. Siguiente paso: redaccion del TFG.\n"
    else "ATENCION: faltan figuras. Revisar errores arriba.\n")
cat(strrep("=", 70), "\n")