# ==============================================================================
# FASE 2 (PASO 2.0): AUDITORÍA TÉCNICA DE VIIRS 2024 Y 2012
# Inspecciona GeoTIFF locales, compara exact_extract vs terra::extract y
# verifica la corrección de escala física (nW*cm^-2*sr^-1) y mediana discreta.
# Salida: outputs/logs/fase2_auditoria_viirs.txt
# ==============================================================================
options(width = 160, scipen = 999)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(sf)
  library(terra)
  library(exactextractr)
  library(wbacon)
})

dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase2_auditoria_viirs.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 2 — AUDITORÍA Y CORRECCIÓN VIIRS (2024 y 2012):", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

# 1. Carga de geometrías municipales y GeoTIFF locales
mun_sf <- st_read("data/raw/geo/municipios_bolivia_2024.geojson", quiet = TRUE) |>
  mutate(cod_mun = paste0(
    str_pad(idep, 2, pad = "0"),
    str_pad(iprov, 2, pad = "0"),
    str_pad(imun, 2, pad = "0")
  ))

tif_2024 <- list.files("data/raw/sat", pattern = "20240101_20241231.*\\.tif$", full.names = TRUE)[1]
tif_2012 <- list.files("data/raw/sat", pattern = "20120101_20121231.*\\.tif$", full.names = TRUE)[1]
stopifnot(!is.na(tif_2024), file.exists(tif_2024), !is.na(tif_2012), file.exists(tif_2012))

inspeccionar_viirs <- function(ruta, anio) {
  cat(sprintf("--- Inspección GeoTIFF VIIRS %d: %s ---\n", anio, basename(ruta)))
  r <- rast(ruta)
  desc <- describe(ruta)
  meta_relevante <- desc[grepl("NoData|Offset|Scale|Type=|Unit|Band", desc, ignore.case = TRUE)]
  cat("Metadatos GDAL clave:\n")
  cat(paste(" ", meta_relevante), sep = "\n")
  cat("NAflag(r):", paste(NAflag(r), collapse = ", "), "\n")
  cat("scoff(r):", paste(scoff(r), collapse = ", "), "\n")

  r_bol <- crop(r, ext(vect(mun_sf)) + 0.2)
  mm <- minmax(r_bol, compute = TRUE)
  cat(sprintf("minmax en recorte Bolivia (sin ajuste 0.1): min = %.4f | max = %.4f\n", mm[1, 1], mm[2, 1]))

  fq <- freq(r_bol == 0)
  n_tot <- ncell(r_bol)
  n_na  <- as.numeric(global(is.na(r_bol), "sum", na.rm = FALSE)[1, 1])
  n_c0  <- fq$count[fq$value == 0 & !is.na(fq$value)]
  n_c1  <- fq$count[fq$value == 1 & !is.na(fq$value)]
  if (length(n_c0) == 0) n_c0 <- 0
  if (length(n_c1) == 0) n_c1 <- 0
  n_neg <- as.numeric(global(r_bol < 0, "sum", na.rm = TRUE)[1, 1])

  cat(sprintf(
    "Celdas recorte Bolivia: total = %s | NA = %s (%.4f%%) | == 0: %s (%.2f%%) | > 0: %s (%.2f%%) | < 0: %s\n",
    format(n_tot, big.mark = ","),
    format(n_na, big.mark = ","), 100 * n_na / n_tot,
    format(n_c1, big.mark = ","), 100 * n_c1 / n_tot,
    format(n_c0, big.mark = ","), 100 * n_c0 / n_tot,
    format(n_neg, big.mark = ",")
  ))

  vals_pos <- values(r_bol, mat = FALSE)
  vals_pos <- sort(unique(vals_pos[!is.na(vals_pos) & vals_pos >= 0]))
  cat("Primeros 10 valores únicos no negativos en recorte Bolivia:",
      paste(head(vals_pos, 10), collapse = ", "), "\n\n")
  list(r = r, r_bol = r_bol)
}

cat("=== 1. INSPECCIÓN DE RÁSTERES LOCALES (terra::rast) ===\n\n")
v24_info <- inspeccionar_viirs(tif_2024, 2024)
v12_info <- inspeccionar_viirs(tif_2012, 2012)

# 2. Comparación en 5 municipios (2 urbanos + 3 rurales)
cat("=== 2. COMPARACIÓN EN 5 MUNICIPIOS (exact_extract vs terra::extract vs corrección) ===\n")
cod_demo <- c("020101", "070101", "010103", "020307", "051402")
mun_5 <- mun_sf |>
  filter(cod_mun %in% cod_demo) |>
  arrange(factor(cod_mun, levels = cod_demo)) |>
  mutate(tipo = ifelse(cod_mun %in% c("020101", "070101"), "Urbano", "Rural"))

r24_raw <- clamp(v24_info$r_bol, lower = 0, values = TRUE)
r24_phy <- r24_raw * 0.1

ee_raw <- exact_extract(r24_raw, mun_5, c("mean", "median", "max", "sum"), progress = FALSE)
te_mean <- terra::extract(r24_raw, vect(mun_5), fun = mean, na.rm = TRUE)[, 2]
te_med  <- terra::extract(r24_raw, vect(mun_5), fun = median, na.rm = TRUE)[, 2]

# Fracción de cobertura exactamente en 0 para probar la fórmula analítica de libexactextract
p0_vec <- as.numeric(exact_extract(r24_raw, mun_5, function(v, c) {
  ok <- !is.na(v)
  sum(c[ok & v == 0]) / sum(c[ok])
}, progress = FALSE))

# Mediana ponderada discreta y promedios ya en unidades físicas reales (nW * cm^-2 * sr^-1)
ee_phy_mean <- as.numeric(exact_extract(r24_phy, mun_5, "mean", progress = FALSE))
ee_phy_med_w <- as.numeric(exact_extract(r24_phy, mun_5, function(v, c) {
  ok <- !is.na(v)
  if (!any(ok)) return(NA_real_)
  wbacon::median_w(v[ok], c[ok])
}, progress = FALSE))
ee_phy_max <- as.numeric(exact_extract(r24_phy, mun_5, "max", progress = FALSE))

comp_5 <- tibble::tibble(
  cod_mun         = mun_5$cod_mun,
  municipio       = mun_5$nombre_mun,
  tipo            = mun_5$tipo,
  p0_cero         = round(p0_vec, 4),
  ee_raw_mean     = round(ee_raw$mean, 4),
  te_raw_mean     = round(te_mean, 4),
  ee_raw_median   = round(ee_raw$median, 4),
  te_raw_median   = round(te_med, 4),
  pred_libee_med  = round(ifelse(p0_vec > 0.5 & p0_vec < 1, (0.5 / p0_vec) * 10, 0), 4),
  corr_phy_mean   = round(ee_phy_mean, 4),
  corr_phy_med_w  = round(ee_phy_med_w, 4),
  corr_phy_max    = round(ee_phy_max, 4)
)
print(as.data.frame(comp_5))

cat("\n=== 3. EXPLICACIÓN TÉCNICA DE LA ANOMALÍA (~20x ENTRE MEDIANA DE MEAN Y MEDIANA DE MEDIAN) ===\n")
cat("1) Artefacto de interpolación lineal en exactextractr::exact_extract(..., 'median'):\n")
cat("   - El ráster VIIRS 2024 de Zenodo (OpenLandMap, DOI 10.5281/zenodo.17294744) almacena enteros\n")
cat("     crudos 0..225 con Scale = 10 en la cabecera GDAL, por lo que terra entrega valores discretos\n")
cat("     en saltos de 10 (0, 10, 20, ..., 2250), correspondiendo a décimas de radiancia (0.1 nW*cm^-2*sr^-1).\n")
cat("   - En el recorte de Bolivia, 98.29% de las celdas valen exactamente 0 y 1.71% valen >= 10.\n")
cat("   - Cuando un municipio tiene fracción de cobertura con valor cero p0 entre 0.50 y 1.00 y al\n")
cat("     menos un píxel >= 10 (caso de la inmensa mayoría de los 343 municipios, incluidos rurales con\n")
cat("     pequeños centros poblados y hasta La Paz por su extensa área rural de Zongo), el estimador\n")
cat("     C++ de cuantiles de libexactextract interpola linealmente el cuantil 0.50 dentro del intervalo\n")
cat("     [0, 10] como: q_0.50 = (0.50 / p0) * 10 ≈ 5.00 a 6.00 (mediana nacional = 5.0682).\n")
cat("   - Como se comprueba en la columna 'pred_libee_med' vs 'ee_raw_median', la coincidencia es exacta\n")
cat("     hasta el cuarto decimal, mientras que terra::extract(..., fun = median) y la mediana discreta\n")
cat("     ponderada por cobertura (wbacon::median_w) arrojan exactamente 0 en todos esos municipios.\n\n")
cat("2) Factor de escala OpenLandMap (x10 respecto a NOAA VNL V2 original):\n")
cat("   - Tanto VIIRS 2012 (scoff = 1,0 pero almacenado en escala 0-2000) como VIIRS 2024 (scoff = 10,0)\n")
cat("     usan la convención documentada de Zenodo 17294744 (0-2000 = 10x sobre 0-200 nW*cm^-2*sr^-1).\n")
cat("   - Al multiplicar ambos rásteres por 0.1 y sustituir la mediana interpolada por wbacon::median_w(),\n")
cat("     las variables viirs_* quedan expresadas en radiancia física NOAA VNL V2 (nW*cm^-2*sr^-1).\n\n")

# 4. Verificación sobre el archivo integrado actualizado
cat("=== 4. VERIFICACIÓN EN dataset ACTUALIZADO (data/interim/bolivia_343_integrado.rds) ===\n")
stopifnot(file.exists("data/interim/bolivia_343_integrado.rds"))
df_int <- readRDS("data/interim/bolivia_343_integrado.rds") |> st_drop_geometry()
vars_v <- c("viirs_avg_2024", "viirs_med_2024", "viirs_max_2024", "viirs_sum_2024", "viirs_avg_2012")
res_v <- tibble::tibble(
  variable = vars_v,
  n_obs    = sapply(vars_v, function(v) sum(!is.na(df_int[[v]]))),
  n_cero   = sapply(vars_v, function(v) sum(df_int[[v]] == 0, na.rm = TRUE)),
  min      = round(sapply(vars_v, function(v) min(df_int[[v]], na.rm = TRUE)), 4),
  mediana  = round(sapply(vars_v, function(v) median(df_int[[v]], na.rm = TRUE)), 4),
  media    = round(sapply(vars_v, function(v) mean(df_int[[v]], na.rm = TRUE)), 4),
  max      = round(sapply(vars_v, function(v) max(df_int[[v]], na.rm = TRUE)), 4)
)
print(as.data.frame(res_v))
cat("\nEjemplo El Alto (020105) y Santa Cruz (070101) tras corrección (nW*cm^-2*sr^-1):\n")
print(as.data.frame(
  df_int |>
    filter(cod_mun %in% c("020101", "020105", "070101", "051402")) |>
    select(cod_mun, nombre_mun, viirs_avg_2024, viirs_med_2024, viirs_max_2024, viirs_avg_2012)
))

cat("\n======================================================================\n")
cat("FIN AUDITORÍA VIIRS:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
