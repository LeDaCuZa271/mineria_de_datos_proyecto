# ==============================================================================
# FASE 2 (PASO 2.1): AUDITORÍA DE CALIDAD (5 DIMENSIONES), FALTANTES (TEMA 5.3)
# Y DETECCIÓN DE ANOMALÍAS UNIVARIANTES Y MULTIVARIANTES (TEMA 5.2, SIN ELIMINACIÓN)
# Salidas:
#   - data/interim/bolivia_343_con_flags.rds
#   - outputs/tables/fase2_diccionario_variables.csv
#   - outputs/tables/fase2_outliers_univariantes.csv
#   - outputs/tables/fase2_outliers_multivariantes.csv
#   - outputs/logs/diag_marginplot_ceros.png
#   - outputs/logs/diag_matplot_perfiles.png
#   - outputs/logs/fase2_calidad_anomalias.txt
# ==============================================================================
set.seed(2026)
options(width = 160, scipen = 999, tibble.width = Inf)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(sf)
  library(mice)
  library(naniar)
  library(VIM)
  library(robustbase)
  library(wbacon)
})

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase2_calidad_anomalias.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 2 (PASO 2.1) — CALIDAD, CEROS ESTRUCTURALES Y ANOMALÍAS\n")
cat("Ejecución:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| Semilla: 2026\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARGA Y RETIRO DOCUMENTADO DE COLUMNAS EXCLUSIVAS DE GEE
# ------------------------------------------------------------------------------
stopifnot(file.exists("data/interim/bolivia_343_integrado.rds"))
df <- readRDS("data/interim/bolivia_343_integrado.rds")
cat("1. Dataset integrado cargado:", nrow(df), "filas x", ncol(df), "columnas.\n")
stopifnot(nrow(df) == 343L)

cols_gee_vacias <- intersect(c("viirs_cf_cvg_2024", "m2_auo_modis"), names(df))
if (length(cols_gee_vacias) > 0) {
  cat("Columnas vacías exclusivas de ruta GEE retiradas tras documentar 100% NA en respaldo R:\n")
  for (cc in cols_gee_vacias) {
    cat(sprintf("  - %-20s (NA = %d / %d)\n", cc, sum(is.na(df[[cc]])), nrow(df)))
  }
  df <- df |> select(-all_of(cols_gee_vacias))
}
cat("Columnas activas retenidas (incluyendo geometría):", ncol(df), "\n\n")

# ------------------------------------------------------------------------------
# 2. AUDITORÍA DE LAS 5 DIMENSIONES DE CALIDAD (TEMA 4)
# ------------------------------------------------------------------------------
cat("=== 2. AUDITORÍA DE LAS 5 DIMENSIONES DE CALIDAD ===\n")

# 2.1 Unicidad e integridad espacial
n_cod_unicos <- n_distinct(df$cod_mun)
n_geom_invalid <- sum(!st_is_valid(df))
cat(sprintf("Dimensión Unicidad e Integridad Espacial: cod_mun únicos = %d/343 | geometrías inválidas = %d | CRS = EPSG:%s\n",
            n_cod_unicos, n_geom_invalid, st_crs(df)$epsg))
stopifnot(n_cod_unicos == 343L, n_geom_invalid == 0L)

# 2.2 Completitud global
df_tab <- st_drop_geometry(df)
n_na_tot <- sum(sapply(df_tab, function(x) sum(is.na(x))))
cat(sprintf("Dimensión Completitud: total de valores NA en tabla de atributos (%d x %d) = %d (100%% completo).\n",
            nrow(df_tab), ncol(df_tab), n_na_tot))

# 2.3 Validez de dominios y rangos esperados
vars_prop <- c(
  "nbi_2012", "nbs_2024", "umbral_2024", "nbi_2024",
  "pobre_mod_2024", "pobre_indig_2024", "pobre_marg_2024",
  "comp_mat_viv", "comp_esp_viv", "comp_agua_san", "comp_energia", "comp_educ", "comp_salud",
  "er_2012", "tbp_2024", "tgp_2024", "er_2024", "ds"
)
fuera_01 <- sapply(vars_prop, function(v) sum(df_tab[[v]] < 0 | df_tab[[v]] > 1, na.rm = TRUE))
cat("Dimensión Validez [0,1] en proporciones: máximo casos fuera de rango =", max(fuera_01), "\n")
cat(sprintf("Dimensión Validez índices espectrales: ndvi_2024 [%.4f, %.4f] | mndwi_2024 [%.4f, %.4f]\n",
            min(df_tab$ndvi_2024), max(df_tab$ndvi_2024),
            min(df_tab$mndwi_2024), max(df_tab$mndwi_2024)))

# 2.4 Consistencia contable NBI y laboral CPV-2024
err_id1 <- abs((df_tab$nbs_2024 + df_tab$umbral_2024 + df_tab$nbi_2024) - 1)
err_id2 <- abs((df_tab$pobre_mod_2024 + df_tab$pobre_indig_2024 + df_tab$pobre_marg_2024) - df_tab$nbi_2024)
viol_emp <- sum(df_tab$er_2024 > df_tab$tgp_2024 + 1e-6)
tasa_desoc_imp <- (df_tab$tgp_2024 - df_tab$er_2024) / df_tab$tgp_2024

cat("\nDimensión Consistencia:\n")
cat(sprintf("  - Identidad (nbs_2024 + umbral_2024 + nbi_2024 ≈ 1): max_abs_diff = %.6f | mediana = %.6f | <=0.002 en %d/343 municipios\n",
            max(err_id1), median(err_id1), sum(err_id1 <= 0.002)))
cat(sprintf("  - Descomposición (pobre_mod + pobre_indig + pobre_marg ≈ nbi_2024): max_abs_diff = %.6f | mediana = %.6f | <=0.002 en %d/343\n",
            max(err_id2), median(err_id2), sum(err_id2 <= 0.002)))
cat(sprintf("  - Consistencia laboral (er_2024 <= tgp_2024): violaciones = %d | desocupación implícita relativa min=%.4f, med=%.4f, max=%.4f\n",
            viol_emp, min(tasa_desoc_imp), median(tasa_desoc_imp), max(tasa_desoc_imp)))
stopifnot(max(err_id1) < 0.005, max(err_id2) < 0.005, viol_emp == 0L)

# 2.5 Precisión y contraste entre fuentes: pob_nbi_2024 vs pop_wp2020
cor_p_pop <- cor(df_tab$pob_nbi_2024, df_tab$pop_wp2020, method = "pearson")
cor_s_pop <- cor(df_tab$pob_nbi_2024, df_tab$pop_wp2020, method = "spearman")
wp_pos <- df_tab |> filter(pop_wp2020 > 0)
dif_rel_med <- median((wp_pos$pop_wp2020 - wp_pos$pob_nbi_2024) / wp_pos$pob_nbi_2024)

cat("\nDimensión Precisión (pob_nbi_2024 [INE CPV-2024] vs pop_wp2020 [WorldPop 2020 Constrained]):\n")
cat(sprintf("  - Suma nacional municipal: CPV-2024 NBI = %s vs WorldPop 2020 = %s\n",
            format(round(sum(df_tab$pob_nbi_2024)), big.mark = ","),
            format(round(sum(df_tab$pop_wp2020)), big.mark = ",")))
cat(sprintf("  - Correlación: Pearson r = %.4f | Spearman rho = %.4f | diferencia relativa mediana (en WP>0) = %.2f%%\n",
            cor_p_pop, cor_s_pop, 100 * dif_rel_med))

wp_cero <- df_tab |>
  filter(pop_wp2020 == 0) |>
  select(cod_mun, nombre_dep, nombre_prov, nombre_mun, area_km2, pob_nbi_2024, nbi_2024, m2_auo_dw, viirs_avg_2024)
cat(sprintf("  - Municipios con pop_wp2020 == 0 (%d casos; WorldPop Constrained enmascara asentamientos dispersos):\n",
            nrow(wp_cero)))
print(as.data.frame(wp_cero))

# 2.6 Diccionario completo de variables -> outputs/tables/fase2_diccionario_variables.csv
dicc_meta <- tribble(
  ~nombre, ~fuente, ~anio, ~unidad, ~rol_analitico,
  "cod_mun", "Lab TecnoSocial / GeoJSON", "2024", "Código 6 dígitos", "Identificador",
  "idep", "Lab TecnoSocial / GeoJSON", "2024", "Código 2 dígitos", "Identificador",
  "nombre_dep", "Lab TecnoSocial / GeoJSON", "2024", "Texto", "Identificador",
  "iprov", "Lab TecnoSocial / GeoJSON", "2024", "Código 2 dígitos", "Identificador",
  "nombre_prov", "Lab TecnoSocial / GeoJSON", "2024", "Texto", "Identificador",
  "imun", "Lab TecnoSocial / GeoJSON", "2024", "Código 2 dígitos", "Identificador",
  "nombre_mun", "Lab TecnoSocial / GeoJSON", "2024", "Texto", "Identificador",
  "capital", "Lab TecnoSocial / GeoJSON", "2024", "Texto", "Metadato",
  "superficie_km2", "Lab TecnoSocial / GeoJSON", "2024", "km^2 (oficial)", "Metadato",
  "area_km2", "Cálculo sf::st_area()", "2024", "km^2 (geodésica)", "Control / Denominador",
  "dep_norm", "Normalización Record Linkage", "2024", "Texto ASCII", "Control Linkage",
  "prov_norm", "Normalización Record Linkage", "2024", "Texto ASCII", "Control Linkage",
  "mun_norm", "Normalización Record Linkage", "2024", "Texto ASCII", "Control Linkage",
  "pop_wp2020", "WorldPop UNadj Constrained", "2020", "Habitantes", "Control externo",
  "dep_ine", "INE POBREZA.xlsx", "2024", "Texto", "Control Linkage",
  "prov_ine", "INE POBREZA.xlsx", "2024", "Texto", "Control Linkage",
  "mun_ine", "INE POBREZA.xlsx", "2024", "Texto", "Control Linkage",
  "pob_nbi_2012", "INE POBREZA.xlsx (Hoja 2)", "2012", "Habitantes", "Contexto histórico",
  "nbi_2012", "INE POBREZA.xlsx (Hoja 2)", "2012", "Proporción [0,1]", "Target histórico (excluido PCA)",
  "pob_nbi_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Habitantes", "Denominador oficial (pop)",
  "nbs_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Partición NBI (excluido PCA)",
  "umbral_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Partición NBI (excluido PCA)",
  "nbi_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Variable objetivo principal (Y)",
  "pobre_mod_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Subestrato NBI (excluido PCA)",
  "pobre_indig_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Subestrato NBI (excluido PCA)",
  "pobre_marg_2024", "INE POBREZA.xlsx (Hoja 2)", "2024", "Proporción [0,1]", "Subestrato NBI (excluido PCA)",
  "delta_nbi_12_24", "Derivada INE (2024 - 2012)", "2012-2024", "Diferencia [pp/100]", "Target cambio (excluido PCA)",
  "comp_mat_viv", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "comp_esp_viv", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "comp_agua_san", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "comp_energia", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "comp_educ", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "comp_salud", "INE POBREZA.xlsx (Hoja 4)", "2024", "Proporción [0,1]", "Componente NBI (excluido PCA)",
  "er_2012", "INE CARACT. ECON. (Hoja 3)", "2012", "Proporción [0,1]", "Contexto laboral 2012",
  "tbp_2024", "INE CARACT. ECON. (Hoja 3)", "2024", "Proporción [0,1]", "Predictor / Control laboral",
  "tgp_2024", "INE CARACT. ECON. (Hoja 3)", "2024", "Proporción [0,1]", "Predictor / Control laboral",
  "ice_2024", "INE CARACT. ECON. (Hoja 3)", "2024", "Ratio", "Predictor laboral",
  "er_2024", "INE CARACT. ECON. (Hoja 3)", "2024", "Proporción [0,1]", "Predictor laboral clave (er)",
  "fuente_satelital", "Metadato pipeline", "2024", "Texto", "Metadato",
  "viirs_avg_2024", "Zenodo VNL V2.1 (escala x0.1)", "2024", "nW*cm^-2*sr^-1", "Predictor satelital nocturno",
  "viirs_med_2024", "Zenodo VNL V2.1 + median_w", "2024", "nW*cm^-2*sr^-1", "Predictor satelital (mediana)",
  "viirs_max_2024", "Zenodo VNL V2.1 (escala x0.1)", "2024", "nW*cm^-2*sr^-1", "Predictor satelital (máximo)",
  "viirs_sum_2024", "Zenodo VNL V2.1 (escala x0.1)", "2024", "nW*cm^-2*sr^-1 (suma)", "Insumo viirs_pc",
  "viirs_avg_2012", "Zenodo VNL V2.1 (escala x0.1)", "2012", "nW*cm^-2*sr^-1", "Insumo delta_viirs_12_24",
  "ndvi_2024", "STAC MODIS MOD13Q1-061", "2024", "Índice [-1,1]", "Predictor biofísico (vegetación)",
  "mndwi_2024", "STAC MODIS MOD09A1-061", "2024", "Índice [-1,1]", "Predictor biofísico (agua/humedad)",
  "m2_auo_dw", "STAC io-lulc-annual-v02 (c7)", "2023", "m^2", "Insumo auo e ICL",
  "modis_year", "Metadato LULC/MODIS", "2023", "Año", "Metadato",
  "crts", "OSM Geofabrik + sf", "2025", "Conteo", "Predictor vial (carreteras)",
  "km_vias", "OSM Geofabrik + sf", "2025", "Kilómetros", "Insumo dens_vial",
  "ct", "OSM Geofabrik + igraph", "2025", "Conteo", "Predictor grafos viales",
  "dt", "OSM Geofabrik + igraph", "2025", "Densidad [0,1]", "Predictor grafos viales",
  "vias_n_nodos", "OSM Geofabrik + igraph", "2025", "Conteo", "Diagnóstico grafo vial",
  "vias_n_aristas", "OSM Geofabrik + igraph", "2025", "Conteo", "Diagnóstico grafo vial",
  "edi", "OSM Geofabrik + sf", "2025", "Conteo", "Predictor infraestructura edificada",
  "edu", "OSM Geofabrik + sf", "2025", "Conteo", "Predictor educativo",
  "serv", "OSM Geofabrik + sf", "2025", "Conteo", "Predictor servicios",
  "cs", "OSM Geofabrik + igraph", "2025", "Conteo", "Predictor diversidad servicios",
  "ds", "OSM Geofabrik + igraph", "2025", "Densidad [0,1]", "Predictor densidad diversidad"
)

dicc_out <- tibble(nombre = names(df_tab)) |>
  left_join(dicc_meta, by = "nombre") |>
  mutate(
    tipo = sapply(nombre, function(v) class(df_tab[[v]])[1]),
    n_obs = sapply(nombre, function(v) sum(!is.na(df_tab[[v]]))),
    n_na = sapply(nombre, function(v) sum(is.na(df_tab[[v]]))),
    n_cero = sapply(nombre, function(v) if (is.numeric(df_tab[[v]])) sum(df_tab[[v]] == 0, na.rm = TRUE) else NA_integer_),
    completitud_pct = round(100 * n_obs / nrow(df_tab), 2)
  ) |>
  select(nombre, fuente, anio, tipo, unidad, rol_analitico, n_obs, n_na, n_cero, completitud_pct)

write_csv(dicc_out, "outputs/tables/fase2_diccionario_variables.csv")
cat("\nDiccionario de variables exportado -> outputs/tables/fase2_diccionario_variables.csv (", nrow(dicc_out), "variables).\n\n")

# ------------------------------------------------------------------------------
# 3. DIAGNÓSTICO DE CEROS ESTRUCTURALES COMO AUSENCIA DE SEÑAL (TEMA 5.3)
# ------------------------------------------------------------------------------
cat("=== 3. DIAGNÓSTICO DE CEROS ESTRUCTURALES (TEMA 5.3: LA NO INFORMACIÓN ES INFORMACIÓN) ===\n")

vars_cero <- c("viirs_avg_2024", "viirs_avg_2012", "edi", "edu", "ds", "pop_wp2020")
vars_ref  <- c("nbi_2024", "er_2024", "ndvi_2024", "m2_auo_dw", "crts")

df_ceros_na <- df_tab |>
  select(all_of(c(vars_ref, vars_cero))) |>
  mutate(across(all_of(vars_cero), ~ ifelse(. == 0, NA_real_, .)))

cat("Conteo de ceros estructurales recodificados temporalmente como NA:\n")
for (v in vars_cero) {
  cat(sprintf("  - %-15s: %2d ceros (%.2f%%)\n", v, sum(is.na(df_ceros_na[[v]])), 100 * mean(is.na(df_ceros_na[[v]]))))
}

cat("\n--- 3.1 Patrones de ausencia (mice::md.pattern sobre las 6 variables con ceros) ---\n")
pat_mat <- mice::md.pattern(df_ceros_na[, vars_cero], plot = FALSE)
print(pat_mat)

cat("\n--- 3.2 Diagnóstico Influx / Outflux (mice::flux) ---\n")
flux_res <- mice::flux(df_ceros_na)
print(round(flux_res, 4))

cat("\n--- 3.3 Test MCAR de Little (naniar::mcar_test) ---\n")
df_ceros_z <- as.data.frame(scale(df_ceros_na))
little_res <- tryCatch(
  naniar::mcar_test(df_ceros_z),
  error = function(e) {
    cat("Nota numérica sobre matriz cruda estandarizada:", conditionMessage(e), "\n")
    cat("Aplicando log1p() en variables fuertemente asimétricas antes de estandarizar para estabilidad numérica de la matriz de covarianzas.\n")
    df_tmp <- df_ceros_na |>
      mutate(across(c(m2_auo_dw, crts, viirs_avg_2024, viirs_avg_2012, edi, edu, pop_wp2020), log1p))
    naniar::mcar_test(as.data.frame(scale(df_tmp)))
  }
)
print(as.data.frame(little_res))
cat(sprintf("Interpretación Little MCAR: chi2 = %.4f, df = %d, p = %.6g -> %s\n",
            little_res$statistic, little_res$df, little_res$p.value,
            ifelse(little_res$p.value < 0.05,
                   "SE RECHAZA MCAR (p < 0.05): la ausencia de señal satelital/OSM NO es aleatoria; responde a estructura rural/pobreza (MNAR/MAR).",
                   "No se rechaza MCAR al 5%.")))

# Flag estructural (al menos un cero en señal satelital VIIRS 2012/2024 u OSM edi/edu/ds)
tiene_cero_2024 <- (df_tab$viirs_avg_2024 == 0 | df_tab$edi == 0 | df_tab$edu == 0 | df_tab$ds == 0)
df$tiene_cero_senal <- (df_tab$viirs_avg_2024 == 0 | df_tab$viirs_avg_2012 == 0 |
                        df_tab$edi == 0 | df_tab$edu == 0 | df_tab$ds == 0)

wx_all <- wilcox.test(df$nbi_2024 ~ df$tiene_cero_senal, exact = FALSE)
wx_24  <- wilcox.test(df_tab$nbi_2024 ~ tiene_cero_2024, exact = FALSE)

cat("\n--- 3.4 Prueba de Wilcoxon: nbi_2024 según presencia de cero satelital/OSM ---\n")
cat(sprintf("Criterio ampliado (VIIRS 12/24, edi, edu o ds == 0): n_cero = %d vs n_completo = %d\n",
            sum(df$tiene_cero_senal), sum(!df$tiene_cero_senal)))
cat(sprintf("  Mediana NBI con cero señal = %.4f (media = %.4f) vs señal completa = %.4f (media = %.4f) | W = %.1f, p = %.6g\n",
            median(df$nbi_2024[df$tiene_cero_senal]), mean(df$nbi_2024[df$tiene_cero_senal]),
            median(df$nbi_2024[!df$tiene_cero_senal]), mean(df$nbi_2024[!df$tiene_cero_senal]),
            as.numeric(wx_all$statistic), wx_all$p.value))

cat(sprintf("Criterio solo corte transversal actual (VIIRS 2024, edi, edu o ds == 0): n_cero = %d vs n_completo = %d\n",
            sum(tiene_cero_2024), sum(!tiene_cero_2024)))
cat(sprintf("  Mediana NBI con cero señal = %.4f (media = %.4f) vs señal completa = %.4f (media = %.4f) | W = %.1f, p = %.6g\n",
            median(df_tab$nbi_2024[tiene_cero_2024]), mean(df_tab$nbi_2024[tiene_cero_2024]),
            median(df_tab$nbi_2024[!tiene_cero_2024]), mean(df_tab$nbi_2024[!tiene_cero_2024]),
            as.numeric(wx_24$statistic), wx_24$p.value))

# Marginplot diagnóstico (VIM::marginplot)
df_mp <- data.frame(
  log1p_viirs_2012 = ifelse(df_tab$viirs_avg_2012 == 0, NA_real_, log1p(df_tab$viirs_avg_2012)),
  nbi_2024 = df_tab$nbi_2024
)
png("outputs/logs/diag_marginplot_ceros.png", width = 1800, height = 1500, res = 300)
VIM::marginplot(
  df_mp,
  col = c("steelblue4", "firebrick3", "orange3"),
  alpha = 0.65,
  cex.lab = 1.0,
  xlab = "log1p(VIIRS 2012) [ceros recodificados a NA]",
  ylab = "NBI 2024 (proporción)"
)
title(main = "Diagnóstico de ceros estructurales vs. NBI 2024 (n = 343)", cex.main = 1.05)
dev.off()
cat("\nGráfico diagnóstico VIM::marginplot guardado -> outputs/logs/diag_marginplot_ceros.png\n\n")

# ------------------------------------------------------------------------------
# 4. DETECCIÓN DE ANOMALÍAS UNIVARIANTES Y MULTIVARIANTES (SIN ELIMINAR FILAS)
# ------------------------------------------------------------------------------
cat("=== 4. DETECCIÓN DE ANOMALÍAS (TEMA 5.2 — DECISIÓN 3A: NO ELIMINACIÓN) ===\n")

vars_uni <- c(
  "nbi_2024", "nbi_2012", "pob_nbi_2024", "area_km2", "er_2024",
  "viirs_avg_2024", "viirs_avg_2012", "ndvi_2024", "mndwi_2024", "m2_auo_dw",
  "crts", "km_vias", "ct", "dt", "edi", "edu", "serv", "cs", "ds"
)

out_uni <- bind_rows(lapply(vars_uni, function(v) {
  x <- df_tab[[v]]
  q1 <- quantile(x, 0.25, names = FALSE)
  q3 <- quantile(x, 0.75, names = FALSE)
  iqr_val <- q3 - q1
  n_iqr <- sum(x < (q1 - 1.5 * iqr_val) | x > (q3 + 1.5 * iqr_val))
  sd_x <- sd(x)
  n_z3 <- if (sd_x > 0) sum(abs((x - mean(x)) / sd_x) > 3) else 0L
  mad_x <- stats::mad(x, constant = 1.4826)
  med_x <- median(x)
  n_mad35 <- if (mad_x > 0) sum(abs(x - med_x) / mad_x > 3.5) else NA_integer_
  tibble(
    variable = v,
    mediana = round(med_x, 4),
    iqr = round(iqr_val, 4),
    mad_esc = round(mad_x, 4),
    n_out_iqr = n_iqr,
    pct_out_iqr = round(100 * n_iqr / length(x), 2),
    n_out_z3 = n_z3,
    n_out_mad35 = n_mad35
  )
}))
write_csv(out_uni, "outputs/tables/fase2_outliers_univariantes.csv")
cat("--- 4.1 Resumen de outliers univariantes sobre variables crudas ---\n")
print(as.data.frame(out_uni))

# 4.2 Anomalías multivariantes (MCD y BACON) sobre los 12 predictores transformados y estandarizados
cat("\n--- 4.2 Outliers multivariantes (MCD alpha=0.75 vs BACON alpha=0.05) ---\n")
auo_tmp <- df_tab$m2_auo_dw / (df_tab$area_km2 * 1e6)
X_pred <- tibble(
  log_viirs = log1p(df_tab$viirs_avg_2024),
  log_auo   = log(auo_tmp),
  ndvi_2024 = df_tab$ndvi_2024,
  mndwi_2024 = df_tab$mndwi_2024,
  log_crts  = log(df_tab$crts),
  log_edi   = log1p(df_tab$edi),
  log_edu   = log1p(df_tab$edu),
  log_ct    = log(df_tab$ct),
  log_dt    = log(df_tab$dt),
  log_cs    = log(df_tab$cs),
  log_ds    = log1p(df_tab$ds),
  er_2024   = df_tab$er_2024
)
stopifnot(all(sapply(X_pred, function(col) all(is.finite(col)))))
X_z <- scale(as.matrix(X_pred))
p_dim <- ncol(X_z)

set.seed(2026)
fit_mcd <- robustbase::covMcd(X_z, alpha = 0.75)
umbral_chisq <- qchisq(0.975, df = p_dim)
dist_mcd_sq <- as.numeric(fit_mcd$mah)
dist_mah_mcd <- sqrt(pmax(dist_mcd_sq, 0))
es_outlier_mcd <- dist_mcd_sq > umbral_chisq

set.seed(2026)
fit_bacon <- wbacon::wBACON(X_z, alpha = 0.05)
es_outlier_bacon <- as.logical(wbacon::is_outlier(fit_bacon))
dist_bacon <- as.numeric(wbacon::distance(fit_bacon))

df$dist_mah_mcd <- dist_mah_mcd
df$es_outlier_mcd <- es_outlier_mcd
df$es_outlier_bacon <- es_outlier_bacon

cat(sprintf("Dimensión p = %d | Umbral chi-cuadrado MCD (0.975, df=%d) = %.4f (D = %.4f)\n",
            p_dim, p_dim, umbral_chisq, sqrt(umbral_chisq)))
cat(sprintf("Outliers MCD (alpha=0.75):   %d / 343 municipios (%.2f%%)\n",
            sum(es_outlier_mcd), 100 * mean(es_outlier_mcd)))
cat(sprintf("Outliers BACON (alpha=0.05): %d / 343 municipios (%.2f%%)\n",
            sum(es_outlier_bacon), 100 * mean(es_outlier_bacon)))
cat(sprintf("Consenso ambos métodos:      %d / 343 municipios\n",
            sum(es_outlier_mcd & es_outlier_bacon)))

tab_multi <- df_tab |>
  transmute(
    cod_mun, nombre_dep, nombre_prov, nombre_mun,
    nbi_2024 = round(nbi_2024, 4),
    pob_nbi_2024,
    dist_mah_mcd = round(dist_mah_mcd, 4),
    dist_mah_mcd_sq = round(dist_mcd_sq, 4),
    dist_bacon = round(dist_bacon, 4),
    es_outlier_mcd = es_outlier_mcd,
    es_outlier_bacon = es_outlier_bacon,
    ambos_metodos = es_outlier_mcd & es_outlier_bacon
  ) |>
  filter(es_outlier_mcd | es_outlier_bacon) |>
  arrange(desc(dist_mah_mcd_sq))

write_csv(tab_multi, "outputs/tables/fase2_outliers_multivariantes.csv")
cat("\nTop 15 municipios atípicos multivariantes (ordenados por D^2 MCD; se conservan en muestra = 343):\n")
print(as.data.frame(head(tab_multi, 15)))

# Gráfico de perfiles paralelos matplot()
cols_perfil <- ifelse(
  es_outlier_mcd & es_outlier_bacon, "#B2182B",
  ifelse(es_outlier_mcd | es_outlier_bacon, "#EF8A62", rgb(0.55, 0.55, 0.55, alpha = 0.28))
)
lwd_perfil <- ifelse(es_outlier_mcd & es_outlier_bacon, 1.4, ifelse(es_outlier_mcd | es_outlier_bacon, 0.9, 0.5))
ord_plot <- order(es_outlier_mcd + es_outlier_bacon) # dibujar outliers encima

png("outputs/logs/diag_matplot_perfiles.png", width = 2400, height = 1400, res = 300)
par(mar = c(7.5, 4.2, 3.2, 1.5))
matplot(
  t(X_z[ord_plot, ]),
  type = "l",
  lty = 1,
  col = cols_perfil[ord_plot],
  lwd = lwd_perfil[ord_plot],
  xaxt = "n",
  ylab = "Valor estandarizado (Z-score)",
  main = "Perfiles paralelos multivariantes (12 predictores transformados): MCD y BACON"
)
abline(h = c(-3, 0, 3), lty = c(3, 2, 3), col = "grey35")
axis(1, at = seq_len(p_dim), labels = colnames(X_z), las = 2, cex.axis = 0.85)
legend(
  "topright",
  legend = c(
    sprintf("Regulares (n=%d)", sum(!es_outlier_mcd & !es_outlier_bacon)),
    sprintf("Un método (n=%d)", sum(xor(es_outlier_mcd, es_outlier_bacon))),
    sprintf("Consenso MCD+BACON (n=%d)", sum(es_outlier_mcd & es_outlier_bacon))
  ),
  col = c("grey60", "#EF8A62", "#B2182B"),
  lwd = c(1, 1.2, 1.8),
  bty = "n",
  cex = 0.85
)
dev.off()
cat("\nGráfico matplot() guardado -> outputs/logs/diag_matplot_perfiles.png\n")

# ------------------------------------------------------------------------------
# 5. GUARDAR DATASET INTERMEDIO CON FLAGS (343 FILAS INTACTAS)
# ------------------------------------------------------------------------------
stopifnot(nrow(df) == 343L)
saveRDS(df, "data/interim/bolivia_343_con_flags.rds")
cat("\nDataset guardado con banderas diagnósticas -> data/interim/bolivia_343_con_flags.rds (343 filas).\n")
cat("======================================================================\n")
cat("FIN AUDITORÍA CALIDAD Y ANOMALÍAS:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
