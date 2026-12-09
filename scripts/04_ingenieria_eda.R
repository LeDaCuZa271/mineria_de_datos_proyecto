# ==============================================================================
# FASE 2 (PASO 2.2): INGENIERÍA DE CARACTERÍSTICAS, DOBLE ICL, ESTANDARIZACIÓN
# Y ANÁLISIS EXPLORATORIO DE DATOS (EDA) — 343 MUNICIPIOS DE BOLIVIA
# Salidas:
#   - data/processed/bolivia_343_maestro.rds y .csv
#   - data/processed/bolivia_343_zscore.rds
#   - outputs/tables/fase2_descriptivos_343.csv
#   - outputs/tables/fase2_correlaciones.csv
#   - paper/figures/fig01_distribucion_nbi_bolivia.png (4.3 in, 300 dpi)
#   - paper/figures/fig02_transformaciones_eda.png (4.3 in, 300 dpi)
#   - paper/figures/fig03_correlacion_predictores.png (4.3 in, 300 dpi)
#   - outputs/logs/fase2_ingenieria_eda.txt
# ==============================================================================
set.seed(2026)
options(width = 160, scipen = 999, tibble.width = Inf)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(sf)
  library(recipes)
  library(ggplot2)
  library(patchwork)
  library(scales)
})

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
dir.create("paper/figures", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase2_ingenieria_eda.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 2 (PASO 2.2) — INGENIERÍA DE CARACTERÍSTICAS, DOBLE ICL Y EDA\n")
cat("Ejecución:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| Semilla: 2026\n")
cat("======================================================================\n\n")

# Función auxiliar de asimetría muestral (momento central estandarizado g1)
calc_skew <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3) return(NA_real_)
  s <- sd(x)
  if (s == 0) return(0)
  mean(((x - mean(x)) / s)^3)
}

# ------------------------------------------------------------------------------
# 1. CARGA Y CONSTRUCCIÓN DE VARIABLES BASE, MACROREGIÓN Y RATIOS DERIVADOS
# ------------------------------------------------------------------------------
stopifnot(file.exists("data/interim/bolivia_343_con_flags.rds"))
df_in <- readRDS("data/interim/bolivia_343_con_flags.rds")
stopifnot(nrow(df_in) == 343L)

df_m <- df_in |>
  mutate(
    pop = pob_nbi_2024,
    er  = er_2024,
    auo = m2_auo_dw / (area_km2 * 1e6),
    macroregion = factor(
      case_when(
        idep %in% c("02", "04", "05") ~ "Altiplano",
        idep %in% c("01", "03", "06") ~ "Valles",
        idep %in% c("07", "08", "09") ~ "Llanos"
      ),
      levels = c("Altiplano", "Valles", "Llanos")
    ),
    dens_pob        = pop / area_km2,
    dens_vial       = km_vias / area_km2,
    edi_x_10k       = (edi / pop) * 1e4,
    edu_x_10k       = (edu / pop) * 1e4,
    serv_x_10k      = (serv / pop) * 1e4,
    viirs_pc        = viirs_sum_2024 / pop,
    delta_viirs_12_24 = log1p(viirs_avg_2024) - log1p(viirs_avg_2012)
  )

cat("1. Distribución territorial por macroregion:\n")
print(table(df_m$macroregion))
cat("\n")

# ------------------------------------------------------------------------------
# 2. DOBLE ICL (PEÑAFIEL 2026 EC. 2 VS. VERSIÓN ESTABILIZADA EN 343 MUNICIPIOS)
# ------------------------------------------------------------------------------
cat("=== 2. CÁLCULO Y CRÍTICA EMPÍRICA DEL DOBLE ICL (PEÑAFIEL, 2026, EC. 2) ===\n")
# Peñafiel (2026, p. 108, nota al pie 1): VIIRS se convierte de cm^-2 a m^-2 (x 10,000)
viirs_m2_vec <- df_m$viirs_avg_2024 * 10000
rpc_raw      <- viirs_m2_vec / df_m$pop
de_raw       <- df_m$edi / df_m$m2_auo_dw

icl_penafiel <- ifelse(
  viirs_m2_vec > 0 & df_m$edi > 0 & abs(de_raw - 1) > 1e-12,
  log(rpc_raw) / log(de_raw),
  NA_real_
)

eps1 <- 0.5 * min(viirs_m2_vec[viirs_m2_vec > 0])
eps2 <- 0.5 * min(df_m$edi[df_m$edi > 0])
rpc_adj <- (viirs_m2_vec + eps1) / df_m$pop
de_adj  <- (df_m$edi + eps2) / df_m$m2_auo_dw
icl_adj <- log(rpc_adj) / log(de_adj)

df_m$viirs_m2     <- viirs_m2_vec
df_m$icl_penafiel <- icl_penafiel
df_m$icl_adj      <- icl_adj

stopifnot(sum(!is.finite(df_m$icl_adj)) == 0L)

na_icl <- is.na(df_m$icl_penafiel)
cat(sprintf("Constantes de estabilización: eps1 = %.4f nW*m^-2*sr^-1 (0.5 * min pos VIIRS[m^2]) | eps2 = %.2f edificaciones (0.5 * min pos edi)\n",
            eps1, eps2))
cat(sprintf("Municipios con icl_penafiel = NA por ceros rurales (VIIRS==0 o edi==0): %d / 343 (%.2f%%)\n",
            sum(na_icl), 100 * mean(na_icl)))
cat(sprintf("Municipios finitos con icl_adj: %d / 343 (100.00%%)\n", sum(is.finite(df_m$icl_adj))))

tab_na_icl <- df_m |>
  st_drop_geometry() |>
  filter(is.na(icl_penafiel)) |>
  select(cod_mun, nombre_dep, nombre_mun, pop, viirs_avg_2024, edi, nbi_2024, icl_adj)
cat("\nMunicipios perdidos bajo fórmula original icl_penafiel:\n")
print(as.data.frame(tab_na_icl))

wx_icl <- wilcox.test(df_m$nbi_2024 ~ na_icl, exact = FALSE)
cat(sprintf("\nSesgo de selección (Wilcoxon nbi_2024 según is.na(icl_penafiel)):\n"))
cat(sprintf("  NBI mediano con icl_penafiel = NA (n=%d): %.4f (media=%.4f) vs válidos (n=%d): %.4f (media=%.4f) | W = %.1f, p = %.6g\n",
            sum(na_icl), median(df_m$nbi_2024[na_icl]), mean(df_m$nbi_2024[na_icl]),
            sum(!na_icl), median(df_m$nbi_2024[!na_icl]), mean(df_m$nbi_2024[!na_icl]),
            as.numeric(wx_icl$statistic), wx_icl$p.value))
cat(sprintf("  Correlación icl_penafiel vs icl_adj en muestra válida (n=%d): Pearson r = %.4f | Spearman rho = %.4f\n\n",
            sum(!na_icl),
            cor(df_m$icl_penafiel, df_m$icl_adj, use = "complete.obs", method = "pearson"),
            cor(df_m$icl_penafiel, df_m$icl_adj, use = "complete.obs", method = "spearman")))

# ------------------------------------------------------------------------------
# 3. TRANSFORMACIONES LOGARÍTMICAS (log O log1p SEGÚN PRESENCIA DE CEROS)
# ------------------------------------------------------------------------------
df_m <- df_m |>
  mutate(
    # Estrictamente > 0 en las 343 observaciones -> log()
    log_pop       = log(pop),
    log_area      = log(area_km2),
    log_auo       = log(auo),
    log_dens_pob  = log(dens_pob),
    log_crts      = log(crts),
    log_km_vias   = log(km_vias),
    log_dens_vial = log(dens_vial),
    log_serv      = log(serv),
    log_serv_x_10k = log(serv_x_10k),
    log_ct        = log(ct),
    log_dt        = log(dt),
    log_cs        = log(cs),
    # Con ceros reales en la muestra -> log1p()
    log_viirs      = log1p(viirs_avg_2024),
    log_viirs_2012 = log1p(viirs_avg_2012),
    log_viirs_pc   = log1p(viirs_pc),
    log_edi        = log1p(edi),
    log_edi_x_10k  = log1p(edi_x_10k),
    log_edu        = log1p(edu),
    log_edu_x_10k  = log1p(edu_x_10k),
    log_ds         = log1p(ds)
  )

# Verificar 0 NA en todas las columnas excepto la columna diagnóstica icl_penafiel
df_m_tab <- st_drop_geometry(df_m)
na_por_col <- sapply(df_m_tab, function(x) sum(is.na(x)))
na_inesperados <- na_por_col[names(na_por_col) != "icl_penafiel" & na_por_col > 0]
cat("=== 3. VERIFICACIÓN DE INTEGRIDAD EN bolivia_343_maestro ===\n")
cat("NAs inesperados fuera de icl_penafiel:", length(na_inesperados), "\n")
stopifnot(length(na_inesperados) == 0L, nrow(df_m) == 343L)

saveRDS(df_m, "data/processed/bolivia_343_maestro.rds")
write_csv(df_m_tab, "data/processed/bolivia_343_maestro.csv")
cat("Datasets maestros guardados:\n")
cat("  - data/processed/bolivia_343_maestro.rds (", file.info("data/processed/bolivia_343_maestro.rds")$size, "bytes )\n")
cat("  - data/processed/bolivia_343_maestro.csv (", file.info("data/processed/bolivia_343_maestro.csv")$size, "bytes )\n\n")

# ------------------------------------------------------------------------------
# 4. ESTANDARIZACIÓN Z-SCORE CON RECIPES (EXCLUYENDO ESTRICTAMENTE TARGET Y COMP)
# ------------------------------------------------------------------------------
cols_excluidas_objetivo <- c(
  "nbi_2024", "nbi_2012", "delta_nbi_12_24",
  "nbs_2024", "umbral_2024", "pobre_mod_2024", "pobre_indig_2024", "pobre_marg_2024",
  "pob_nbi_2012", "pob_nbi_2024",
  "comp_mat_viv", "comp_esp_viv", "comp_agua_san", "comp_energia", "comp_educ", "comp_salud",
  "icl_penafiel"
)

predictores_modelo <- c(
  "log_viirs", "log_viirs_pc", "delta_viirs_12_24",
  "log_auo", "ndvi_2024", "mndwi_2024", "icl_adj",
  "log_crts", "log_km_vias", "log_dens_vial",
  "log_ct", "log_dt",
  "log_edi", "log_edi_x_10k",
  "log_edu", "log_edu_x_10k",
  "log_serv", "log_serv_x_10k",
  "log_cs", "log_ds",
  "er", "tbp_2024", "tgp_2024", "ice_2024",
  "log_pop", "log_dens_pob", "log_area"
)

stopifnot(length(intersect(cols_excluidas_objetivo, predictores_modelo)) == 0L)

df_rec_input <- df_m_tab |>
  select(cod_mun, nombre_dep, nombre_mun, macroregion, all_of(predictores_modelo))

rec_z <- recipes::recipe(~ ., data = df_rec_input) |>
  recipes::update_role(cod_mun, nombre_dep, nombre_mun, macroregion, new_role = "id") |>
  recipes::step_normalize(recipes::all_numeric_predictors())

rec_prep <- recipes::prep(rec_z, training = df_rec_input, retain = TRUE)
df_z     <- recipes::bake(rec_prep, new_data = NULL)

stopifnot(
  nrow(df_z) == 343L,
  sum(sapply(df_z, function(x) sum(is.na(x)))) == 0L,
  !any(cols_excluidas_objetivo %in% names(df_z))
)

obj_zscore <- list(
  recipe_prep     = rec_prep,
  data_z          = df_z,
  predictor_names = predictores_modelo,
  excluded_vars   = cols_excluidas_objetivo
)
saveRDS(obj_zscore, "data/processed/bolivia_343_zscore.rds")

cat("=== 4. ESTANDARIZACIÓN Z-SCORE (recipes::recipe + step_normalize) ===\n")
cat("Objeto guardado -> data/processed/bolivia_343_zscore.rds\n")
cat("Predictores estandarizados (", length(predictores_modelo), "):\n  ",
    paste(predictores_modelo, collapse = ", "), "\n", sep = "")
cat("Verificación de exclusión estricta (nbi_*, delta_nbi_*, nbs_*, umbral_*, pobre_*, comp_*): OK (0 fugas).\n\n")

# ------------------------------------------------------------------------------
# 5. TABLA DESCRIPTIVA Y REDUCCIÓN DE ASIMETRÍA + MATRIZ DE CORRELACIONES
# ------------------------------------------------------------------------------
pares_eda <- tribble(
  ~var_cruda, ~var_transf,
  "nbi_2024", NA_character_,
  "nbi_2012", NA_character_,
  "delta_nbi_12_24", NA_character_,
  "pop", "log_pop",
  "area_km2", "log_area",
  "dens_pob", "log_dens_pob",
  "er", NA_character_,
  "viirs_avg_2024", "log_viirs",
  "viirs_avg_2012", "log_viirs_2012",
  "viirs_pc", "log_viirs_pc",
  "delta_viirs_12_24", NA_character_,
  "auo", "log_auo",
  "ndvi_2024", NA_character_,
  "mndwi_2024", NA_character_,
  "icl_penafiel", NA_character_,
  "icl_adj", NA_character_,
  "crts", "log_crts",
  "km_vias", "log_km_vias",
  "dens_vial", "log_dens_vial",
  "ct", "log_ct",
  "dt", "log_dt",
  "edi", "log_edi",
  "edi_x_10k", "log_edi_x_10k",
  "edu", "log_edu",
  "edu_x_10k", "log_edu_x_10k",
  "serv", "log_serv",
  "serv_x_10k", "log_serv_x_10k",
  "cs", "log_cs",
  "ds", "log_ds"
)

tab_desc <- bind_rows(lapply(seq_len(nrow(pares_eda)), function(i) {
  vc <- pares_eda$var_cruda[i]
  vt <- pares_eda$var_transf[i]
  x  <- df_m_tab[[vc]]
  sk_c <- calc_skew(x)
  sk_t <- if (!is.na(vt)) calc_skew(df_m_tab[[vt]]) else NA_real_
  tibble(
    variable = vc,
    par_transformado = ifelse(is.na(vt), "-", vt),
    n = sum(!is.na(x)),
    media = round(mean(x, na.rm = TRUE), 4),
    DE = round(sd(x, na.rm = TRUE), 4),
    min = round(min(x, na.rm = TRUE), 4),
    p25 = round(quantile(x, 0.25, na.rm = TRUE, names = FALSE), 4),
    mediana = round(median(x, na.rm = TRUE), 4),
    p75 = round(quantile(x, 0.75, na.rm = TRUE, names = FALSE), 4),
    max = round(max(x, na.rm = TRUE), 4),
    asimetria_cruda = round(sk_c, 3),
    asimetria_transf = round(sk_t, 3)
  )
}))
write_csv(tab_desc, "outputs/tables/fase2_descriptivos_343.csv")

cat("=== 5. ESTADÍSTICOS DESCRIPTIVOS Y REDUCCIÓN DE ASIMETRÍA (g1) ===\n")
print(as.data.frame(tab_desc))

vars_corr <- c(
  "nbi_2024", "log_viirs", "log_auo", "icl_adj", "ndvi_2024", "mndwi_2024",
  "log_crts", "log_dens_vial", "log_ct", "log_dt",
  "log_edi", "log_edu", "log_serv", "log_cs", "log_ds", "er", "log_dens_pob"
)
mat_cor <- round(cor(df_m_tab[, vars_corr], use = "complete.obs", method = "pearson"), 4)
df_cor_out <- tibble::rownames_to_column(as.data.frame(mat_cor), var = "variable")
write_csv(df_cor_out, "outputs/tables/fase2_correlaciones.csv")

cat("\nTop correlaciones de predictores con nbi_2024 (referencia EDA):\n")
cor_nbi <- sort(mat_cor["nbi_2024", setdiff(vars_corr, "nbi_2024")])
print(round(cor_nbi, 4))
cat("\nTablas exportadas -> outputs/tables/fase2_descriptivos_343.csv y fase2_correlaciones.csv\n\n")

# ------------------------------------------------------------------------------
# 6. GENERACIÓN DE 3 FIGURAS EDA PARA REDES (4.3 in = 11 cm, 300 dpi)
# ------------------------------------------------------------------------------
tema_redes <- theme_minimal(base_size = 7.8) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    plot.title = element_text(face = "bold", size = 8.2, margin = margin(b = 3)),
    plot.subtitle = element_text(size = 6.8, color = "grey30", margin = margin(b = 4)),
    axis.title = element_text(size = 7.3),
    axis.text = element_text(size = 6.8),
    legend.title = element_blank(),
    legend.text = element_text(size = 6.8),
    strip.text = element_text(face = "bold", size = 7.2)
  )

# Figura 1: nbi_2012 vs nbi_2024 + gradiente por macroregion
df_fig1_long <- df_m_tab |>
  select(cod_mun, macroregion, nbi_2012, nbi_2024) |>
  pivot_longer(cols = c(nbi_2012, nbi_2024), names_to = "censo", values_to = "nbi") |>
  mutate(censo = recode(censo, nbi_2012 = "CPV-2012", nbi_2024 = "CPV-2024"))

med_censo <- df_fig1_long |>
  group_by(censo) |>
  summarise(med = median(nbi), .groups = "drop")

p1a <- ggplot(df_fig1_long, aes(x = nbi * 100, fill = censo, color = censo)) +
  geom_density(alpha = 0.30, linewidth = 0.55) +
  geom_vline(data = med_censo, aes(xintercept = med * 100, color = censo),
             linetype = "dashed", linewidth = 0.5, show.legend = FALSE) +
  scale_fill_manual(values = c("CPV-2012" = "#7F8C8D", "CPV-2024" = "#1B4F72")) +
  scale_color_manual(values = c("CPV-2012" = "#566573", "CPV-2024" = "#1B4F72")) +
  labs(title = "A. Cambio intercensal (NBI)",
       x = "Población en situación de NBI (%)", y = "Densidad") +
  tema_redes +
  theme(legend.position = c(0.24, 0.84), legend.key.size = unit(0.32, "cm"))

p1b <- ggplot(df_m_tab, aes(x = macroregion, y = nbi_2024 * 100, fill = macroregion)) +
  geom_boxplot(width = 0.55, outlier.size = 0.8, outlier.alpha = 0.65, linewidth = 0.35, alpha = 0.85) +
  scale_fill_manual(values = c("Altiplano" = "#5D6D7E", "Valles" = "#D4AC0D", "Llanos" = "#2E86C1")) +
  labs(title = "B. NBI 2024 por macroregión",
       x = NULL, y = "NBI 2024 (%)") +
  tema_redes +
  theme(legend.position = "none")

fig01 <- p1a + p1b + plot_layout(widths = c(1.15, 0.85))
ggsave("paper/figures/fig01_distribucion_nbi_bolivia.png", fig01,
       width = 4.3, height = 2.75, dpi = 300, bg = "white")

# Figura 2: Comparación compacta asimetría cruda vs log-transformada
panel_vars <- list(
  list(cruda = "viirs_avg_2024", logv = "log_viirs", nom = "VIIRS 2024", nom_t = "log1p(VIIRS 2024)"),
  list(cruda = "auo",            logv = "log_auo",   nom = "AUO (proporción)", nom_t = "log(AUO)"),
  list(cruda = "edi",            logv = "log_edi",   nom = "Edificaciones OSM",  nom_t = "log1p(Edificaciones)")
)

df_fig2 <- bind_rows(lapply(panel_vars, function(pv) {
  xc <- df_m_tab[[pv$cruda]]
  xt <- df_m_tab[[pv$logv]]
  bind_rows(
    tibble(grupo = paste0(pv$nom, "\nCruda (g1=", round(calc_skew(xc), 2), ")"), valor = xc, tipo = "Cruda"),
    tibble(grupo = paste0(pv$nom_t, "\nTransformada (g1=", round(calc_skew(xt), 2), ")"), valor = xt, tipo = "Transformada")
  )
}))
df_fig2$grupo <- factor(df_fig2$grupo, levels = unique(df_fig2$grupo))

fig02 <- ggplot(df_fig2, aes(x = valor, fill = tipo)) +
  geom_histogram(bins = 24, color = "white", linewidth = 0.15, alpha = 0.9) +
  facet_wrap(~ grupo, scales = "free", ncol = 2) +
  scale_fill_manual(values = c("Cruda" = "#B03A2E", "Transformada" = "#1F618D")) +
  labs(x = NULL, y = "Frecuencia (municipios)") +
  tema_redes +
  theme(
    legend.position = "none",
    strip.text = element_text(size = 6.6, face = "bold"),
    axis.text.y = element_text(size = 6),
    axis.text.x = element_text(size = 6)
  )
ggsave("paper/figures/fig02_transformaciones_eda.png", fig02,
       width = 4.3, height = 3.55, dpi = 300, bg = "white")

# Figura 3: Mapa de calor de correlaciones entre predictores (previa a PCA)
pred_cor_vars <- c(
  "log_viirs", "log_auo", "icl_adj", "ndvi_2024", "mndwi_2024",
  "log_crts", "log_dens_vial", "log_ct", "log_dt",
  "log_edi", "log_edu", "log_serv", "log_cs", "log_ds", "er"
)
etiq_cor <- c(
  "log_viirs" = "VIIRS", "log_auo" = "AUO", "icl_adj" = "ICL adj",
  "ndvi_2024" = "NDVI", "mndwi_2024" = "MNDWI", "log_crts" = "Carreteras",
  "log_dens_vial" = "Dens. vial", "log_ct" = "C. grafo", "log_dt" = "D. grafo",
  "log_edi" = "Edif.", "log_edu" = "Educ.", "log_serv" = "Serv.",
  "log_cs" = "C. serv.", "log_ds" = "D. serv.", "er" = "Empleo (er)"
)
mc <- cor(df_m_tab[, pred_cor_vars], use = "complete.obs")
mc[upper.tri(mc)] <- NA_real_

df_fig3 <- as.data.frame(as.table(mc)) |>
  rename(v1 = Var1, v2 = Var2, r = Freq) |>
  filter(!is.na(r)) |>
  mutate(
    v1_lbl = factor(etiq_cor[as.character(v1)], levels = unname(etiq_cor)),
    v2_lbl = factor(etiq_cor[as.character(v2)], levels = rev(unname(etiq_cor))),
    lbl_txt = ifelse(v1 == v2, "", sprintf("%.2f", r))
  )

fig03 <- ggplot(df_fig3, aes(x = v1_lbl, y = v2_lbl, fill = r)) +
  geom_tile(color = "white", linewidth = 0.25) +
  geom_text(aes(label = lbl_txt), size = 1.85, color = "black") +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-1, 1), name = "r") +
  labs(x = NULL, y = NULL) +
  tema_redes +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 6.3),
    axis.text.y = element_text(size = 6.3),
    panel.grid = element_blank(),
    legend.position = c(0.15, 0.25),
    legend.background = element_rect(fill = "white", color = NA),
    legend.key.height = unit(0.42, "cm"),
    legend.key.width = unit(0.22, "cm"),
    legend.title = element_text(size = 6.8)
  )
ggsave("paper/figures/fig03_correlacion_predictores.png", fig03,
       width = 4.3, height = 3.65, dpi = 300, bg = "white")

cat("Figuras EDA generadas (4.3 in = 11 cm, 300 dpi):\n")
cat("  - paper/figures/fig01_distribucion_nbi_bolivia.png\n")
cat("  - paper/figures/fig02_transformaciones_eda.png\n")
cat("  - paper/figures/fig03_correlacion_predictores.png\n")
cat("======================================================================\n")
cat("FIN INGENIERÍA Y EDA FASE 2:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
