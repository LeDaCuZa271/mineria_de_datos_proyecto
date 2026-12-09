# ==============================================================================
# FASE 1B (PASO 1 - RESPALDO CERO DEPENDENCIAS EN R):
# VIIRS ANUAL 2024 Y 2012 (ZENODO DOI 10.5281/zenodo.17294744)
# + PLANETARY COMPUTER STAC (modis-13Q1-061, modis-09A1-061, io-lulc-annual-v02)
# Salidas: data/interim/satelital_343.csv + outputs/logs/fase1b_satelital.txt
# ==============================================================================
options(timeout = 900, width = 150)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(httr2)
  library(jsonlite)
  library(rstac)
  library(curl)
  library(sf)
  library(terra)
  library(exactextractr)
  library(wbacon)
})

dir.create("data/raw/sat", recursive = TRUE, showWarnings = FALSE)
dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase1b_satelital.txt", split = TRUE)
on.exit(sink(), add = TRUE)

t_ini <- Sys.time()
cat("======================================================================\n")
cat("INICIO EXTRACCIÓN SATELITAL (RESPALDO R):", format(t_ini, "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

mun_sf <- st_read("data/raw/geo/municipios_bolivia_2024.geojson", quiet = TRUE) |>
  mutate(cod_mun = paste0(
    str_pad(idep, 2, pad = "0"),
    str_pad(iprov, 2, pad = "0"),
    str_pad(imun, 2, pad = "0")
  ))
n_mun <- nrow(mun_sf)
cat("Municipios cargados:", n_mun, "\n\n")

# Inicializar vectores en NA (modo cero supuestos: si una fuente falla, queda en NA documentado)
viirs_avg_2024 <- rep(NA_real_, n_mun)
viirs_med_2024 <- rep(NA_real_, n_mun)
viirs_max_2024 <- rep(NA_real_, n_mun)
viirs_sum_2024 <- rep(NA_real_, n_mun)
viirs_avg_2012 <- rep(NA_real_, n_mun)
ndvi_2024      <- rep(NA_real_, n_mun)
mndwi_2024     <- rep(NA_real_, n_mun)
m2_auo_dw      <- rep(NA_real_, n_mun)

# ------------------------------------------------------------------------------
# 1. VIIRS 2024 y 2012 desde Zenodo API (DOI 10.5281/zenodo.17294744)
# ------------------------------------------------------------------------------
cat("=== 1. ZENODO VIIRS ANUAL 500m (2024 y 2012) ===\n")
tryCatch({
  zen_files_cache <- NULL

  descargar_y_extraer_viirs <- function(anio) {
    locales <- list.files(
      "data/raw/sat",
      pattern = paste0("average_viirs.*", anio, "0101_", anio, "1231.*\\.tif$"),
      full.names = TRUE
    )
    if (length(locales) > 0 && file.info(locales[1])$size >= 1e7) {
      dest <- locales[1]
      cat(sprintf("VIIRS %d encontrado localmente: %s\n", anio, basename(dest)))
    } else {
      if (is.null(zen_files_cache)) {
        zen <- request("https://zenodo.org/api/records/17294744") |>
          req_timeout(30) |>
          req_retry(max_tries = 3) |>
          req_perform() |>
          resp_body_json()
        zen_files_cache <<- bind_rows(lapply(zen$files, function(f) {
          u_dl <- if (!is.null(f$links$content)) f$links$content else f$links$self
          tibble::tibble(key = f$key, size_mb = round(as.numeric(f$size) / 1e6, 2), url = u_dl)
        }))
      }
      hit <- zen_files_cache |>
        filter(str_detect(key, paste0("average_viirs.*", anio, "0101_", anio, "1231")) & str_detect(key, "\\.tif$"))
      if (nrow(hit) == 0) {
        hit <- zen_files_cache |> filter(str_detect(key, paste0(anio, "0101_", anio, "1231")) & str_detect(key, "\\.tif$"))
      }
      if (nrow(hit) == 0) stop(paste("No se encontró archivo GeoTIFF en Zenodo para el año", anio))
      dest <- file.path("data/raw/sat", hit$key[1])
      if (!file.exists(dest) || file.info(dest)$size < 1e7) {
        cat(sprintf("Descargando VIIRS %d: %s (%.2f MB)...\n", anio, hit$key[1], hit$size_mb[1]))
        h_z <- new_handle(timeout = 900, followlocation = TRUE)
        curl_download(hit$url[1], dest, quiet = TRUE, handle = h_z)
      }
    }

    r_full <- rast(dest)
    cat(sprintf("VIIRS %d listo | CRS: %s | scoff: %s\n",
                anio, crs(r_full, describe = TRUE)$name, paste(scoff(r_full), collapse = ",")))
    r_bol <- crop(r_full, ext(vect(mun_sf)) + 0.2)
    # Limpiar valores negativos espurios y escalar de décimas OpenLandMap (0-2000) a radiancia física NOAA VNL V2 (nW*cm^-2*sr^-1)
    r_bol <- clamp(r_bol, lower = 0, values = TRUE) * 0.1
    list(
      mean = as.numeric(exact_extract(r_bol, mun_sf, "mean", progress = FALSE)),
      med  = as.numeric(exact_extract(r_bol, mun_sf, function(v, c) {
        ok <- !is.na(v)
        if (!any(ok)) return(NA_real_)
        wbacon::median_w(v[ok], c[ok])
      }, progress = FALSE)),
      max  = as.numeric(exact_extract(r_bol, mun_sf, "max", progress = FALSE)),
      sum  = as.numeric(exact_extract(r_bol, mun_sf, "sum", progress = FALSE))
    )
  }

  v24 <- descargar_y_extraer_viirs(2024)
  viirs_avg_2024 <- v24$mean
  viirs_med_2024 <- v24$med
  viirs_max_2024 <- v24$max
  viirs_sum_2024 <- v24$sum

  v12 <- descargar_y_extraer_viirs(2012)
  viirs_avg_2012 <- v12$mean
  cat("VIIRS 2024 y 2012 extraídos con éxito para los 343 municipios.\n\n")
}, error = function(e) {
  cat("ERROR EN ZENODO VIIRS:", conditionMessage(e), "\n\n")
})

# ------------------------------------------------------------------------------
# 2. GUARDIA DE CACHÉ PARA CAPAS STAC YA EXTRAÍDAS (EVITA RE-CONSULTAR STAC)
# ------------------------------------------------------------------------------
usar_stac_cache <- FALSE
if (file.exists("data/interim/satelital_343.csv")) {
  sat_prev <- tryCatch(
    read_csv("data/interim/satelital_343.csv", col_types = cols(cod_mun = col_character()), show_col_types = FALSE),
    error = function(e) NULL
  )
  if (!is.null(sat_prev) &&
      nrow(sat_prev) == n_mun &&
      all(c("cod_mun", "m2_auo_dw", "ndvi_2024", "mndwi_2024") %in% names(sat_prev))) {
    sat_aligned <- mun_sf |>
      st_drop_geometry() |>
      select(cod_mun) |>
      left_join(sat_prev, by = "cod_mun")
    if (sum(!is.na(sat_aligned$m2_auo_dw)) == n_mun &&
        sum(!is.na(sat_aligned$ndvi_2024)) == n_mun &&
        sum(!is.na(sat_aligned$mndwi_2024)) == n_mun) {
      m2_auo_dw  <- sat_aligned$m2_auo_dw
      ndvi_2024  <- sat_aligned$ndvi_2024
      mndwi_2024 <- sat_aligned$mndwi_2024
      usar_stac_cache <- TRUE
      cat("Reutilizando capas STAC ya extraídas localmente (m2_auo_dw, ndvi_2024, mndwi_2024) sin re-consultar Planetary Computer.\n\n")
    }
  }
}

if (!usar_stac_cache) {
# Helper STAC con firma de colección (1 sola petición SAS por colección; evita HTTP 429)
bbox_bol <- c(-69.65, -22.90, -57.45, -9.67)
stac_pc  <- stac("https://planetarycomputer.microsoft.com/api/stac/v1")

firmar_coleccion_pc <- function(items_obj) {
  for (intento in 1:4) {
    res <- tryCatch(items_sign_planetary_computer(items_obj), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    cat("Aviso SAS Planetary Computer (intento", intento, "):", conditionMessage(res), "- esperando 20 s...\n")
    Sys.sleep(20)
  }
  stop("No se pudo obtener firma SAS de Planetary Computer tras 4 intentos.")
}

# ------------------------------------------------------------------------------
# 2A. ÁREA URBANA OCUPADA 10m (io-lulc-annual-v02, año 2023, clase 7 = Built Area)
# ------------------------------------------------------------------------------
cat("=== 2A. STAC io-lulc-annual-v02 (2023, 10m, Clase 7 = Built Area) ===\n")
tryCatch({
  q_lulc <- stac_pc |>
    stac_search(collections = "io-lulc-annual-v02", bbox = bbox_bol, datetime = "2023-01-01/2023-12-31", limit = 50) |>
    post_request() |>
    firmar_coleccion_pc()

  # Filtrar estrictamente los tiles del año 2023 en las zonas UTM reales de Bolivia (19S, 20S, 21S)
  # excluyendo tiles 2022 (cuyo end_datetime toca 2023-01-01) y tiles antimeridianos (60K / 01K)
  feats_2023 <- Filter(function(f) {
    grepl("-2023$", f$id) && (f$properties[["proj:epsg"]] %in% c(32719L, 32720L, 32721L))
  }, q_lulc$features)

  cat("Tiles 2023 válidos para Bolivia (", length(feats_2023), "):",
      paste(sapply(feats_2023, function(f) f$id), collapse = ", "), "\n")

  m2_acc <- numeric(n_mun)
  tocar_mun <- logical(n_mun)

  for (k in seq_along(feats_2023)) {
    f <- feats_2023[[k]]
    t_tile <- Sys.time()
    tmp_tif <- tempfile(pattern = paste0("lulc_", f$id, "_"), fileext = ".tif")
    h_t <- new_handle(timeout = 600, followlocation = TRUE)
    curl_download(f$assets$data$href, tmp_tif, quiet = TRUE, handle = h_t)

    r_tile <- rast(tmp_tif)
    mun_proj <- st_transform(mun_sf, crs(r_tile))
    tile_poly <- st_as_sfc(st_bbox(c(
      xmin = xmin(r_tile), ymin = ymin(r_tile), xmax = xmax(r_tile), ymax = ymax(r_tile)
    ), crs = st_crs(mun_proj)))
    idx <- which(lengths(st_intersects(mun_proj, tile_poly)) > 0)

    if (length(idx) > 0) {
      # Extracción C++ en una sola pasada con memoria acotada: count_valid * frac_7 * área_píxel (100 m2)
      ext_df <- exact_extract(r_tile, mun_proj[idx, ], c("count", "frac"), max_cells_in_memory = 3e7, progress = FALSE)
      built_pix <- if ("frac_7" %in% names(ext_df)) ext_df$count * coalesce(ext_df$frac_7, 0) else rep(0, length(idx))
      pix_area_m2 <- prod(res(r_tile))
      m2_acc[idx] <- m2_acc[idx] + built_pix * pix_area_m2
      tocar_mun[idx] <- TRUE
    }
    rm(r_tile); unlink(tmp_tif)
    cat(sprintf("  Tile %d/%d (%s): %d municipios intersectados (%.1f s)\n",
                k, length(feats_2023), f$id, length(idx),
                as.numeric(difftime(Sys.time(), t_tile, units = "secs"))))
  }

  m2_auo_dw <- ifelse(tocar_mun, m2_acc, NA_real_)
  cat("Área urbana io-lulc 2023 completada. Municipios cubiertos:", sum(tocar_mun), "/ 343\n\n")
}, error = function(e) {
  cat("ERROR EN STAC io-lulc-annual-v02:", conditionMessage(e), "\n\n")
})

# ------------------------------------------------------------------------------
# 2B. STAC MODIS NDVI (modis-13Q1-061, época seca Jul-Ago 2024)
# ------------------------------------------------------------------------------
cat("=== 2B. STAC modis-13Q1-061 (NDVI 250m, Jul-Ago 2024) ===\n")
tryCatch({
  q_m13 <- stac_pc |>
    stac_search(collections = "modis-13Q1-061", bbox = bbox_bol, datetime = "2024-07-01/2024-08-31", limit = 100) |>
    post_request() |>
    firmar_coleccion_pc()

  fechas_m13 <- sapply(q_m13$features, function(f) substr(f$properties$start_datetime, 1, 10))
  fechas_u13 <- sort(unique(fechas_m13))
  cat("Compuestos 16-días detectados:", length(fechas_u13), "->", paste(fechas_u13, collapse = ", "), "\n")

  mat_ndvi <- matrix(NA_real_, nrow = n_mun, ncol = length(fechas_u13))
  mun_sinu <- NULL

  for (d_i in seq_along(fechas_u13)) {
    f_sub <- q_m13$features[fechas_m13 == fechas_u13[d_i]]
    tmp_files <- character(length(f_sub))
    for (k in seq_along(f_sub)) {
      tmp_files[k] <- tempfile(pattern = "m13_", fileext = ".tif")
      curl_download(f_sub[[k]]$assets[["250m_16_days_NDVI"]]$href, tmp_files[k], quiet = TRUE)
    }
    # Construir mosaico sin costuras por fecha y corregir scoff invertido de MOD13Q1 (raw * 1e-4 -> [-0.2, 1.0])
    r_list <- lapply(tmp_files, function(tf) {
      r <- rast(tf)
      scoff(r) <- cbind(1, 0)
      r
    })
    r_mos <- do.call(mosaic, c(r_list, list(fun = "mean")))
    if (is.null(mun_sinu)) mun_sinu <- st_transform(mun_sf, crs(r_mos))
    r_bol <- crop(r_mos, ext(vect(mun_sinu)) + 5000)
    # Filtrar rango válido MOD13Q1 [-2000, 10000] y escalar por 0.0001
    r_bol <- clamp(r_bol, lower = -2000, upper = 10000, values = FALSE) * 0.0001
    mat_ndvi[, d_i] <- as.numeric(exact_extract(r_bol, mun_sinu, "mean", progress = FALSE))
    rm(r_list, r_mos, r_bol); unlink(tmp_files)
    cat(sprintf("  Fecha %s (%d tiles) -> NDVI mediano municipal = %.4f\n",
                fechas_u13[d_i], length(f_sub), median(mat_ndvi[, d_i], na.rm = TRUE)))
  }

  ndvi_2024 <- rowMeans(mat_ndvi, na.rm = TRUE)
  ndvi_2024[is.nan(ndvi_2024)] <- NA_real_
  cat("MODIS NDVI 2024 completado. Rango:", round(min(ndvi_2024, na.rm = TRUE), 4),
      "a", round(max(ndvi_2024, na.rm = TRUE), 4), "\n\n")
}, error = function(e) {
  cat("ERROR EN STAC modis-13Q1-061:", conditionMessage(e), "\n\n")
})

# ------------------------------------------------------------------------------
# 2C. STAC MODIS MNDWI (modis-09A1-061, sur_refl_b04 Green y sur_refl_b06 SWIR1, Jul-Ago 2024)
# ------------------------------------------------------------------------------
cat("=== 2C. STAC modis-09A1-061 (MNDWI 500m, Jul-Ago 2024) ===\n")
tryCatch({
  q_m09 <- stac_pc |>
    stac_search(collections = "modis-09A1-061", bbox = bbox_bol, datetime = "2024-07-01/2024-08-31", limit = 100) |>
    post_request() |>
    firmar_coleccion_pc()

  fechas_m09 <- sapply(q_m09$features, function(f) substr(f$properties$start_datetime, 1, 10))
  fechas_u09 <- sort(unique(fechas_m09))
  cat("Compuestos 8-días detectados:", length(fechas_u09), "->", paste(fechas_u09, collapse = ", "), "\n")

  mat_mndwi <- matrix(NA_real_, nrow = n_mun, ncol = length(fechas_u09))
  mun_sinu09 <- NULL

  for (d_i in seq_along(fechas_u09)) {
    f_sub <- q_m09$features[fechas_m09 == fechas_u09[d_i]]
    tmp_b4 <- character(length(f_sub))
    tmp_b6 <- character(length(f_sub))
    for (k in seq_along(f_sub)) {
      tmp_b4[k] <- tempfile(pattern = "m09_b4_", fileext = ".tif")
      tmp_b6[k] <- tempfile(pattern = "m09_b6_", fileext = ".tif")
      curl_download(f_sub[[k]]$assets[["sur_refl_b04"]]$href, tmp_b4[k], quiet = TRUE)
      curl_download(f_sub[[k]]$assets[["sur_refl_b06"]]$href, tmp_b6[k], quiet = TRUE)
    }
    # En modis-09A1-061, scoff ya viene como (1e-4, 0) -> reflectancia [0, 1.6]
    r4_mos <- do.call(mosaic, c(lapply(tmp_b4, rast), list(fun = "mean")))
    r6_mos <- do.call(mosaic, c(lapply(tmp_b6, rast), list(fun = "mean")))
    if (is.null(mun_sinu09)) mun_sinu09 <- st_transform(mun_sf, crs(r4_mos))
    ext_b <- ext(vect(mun_sinu09)) + 5000
    r4 <- clamp(crop(r4_mos, ext_b), lower = 0.0001, upper = 1.6, values = FALSE)
    r6 <- clamp(crop(r6_mos, ext_b), lower = 0.0001, upper = 1.6, values = FALSE)
    r_mndwi <- (r4 - r6) / (r4 + r6)
    mat_mndwi[, d_i] <- as.numeric(exact_extract(r_mndwi, mun_sinu09, "mean", progress = FALSE))
    rm(r4_mos, r6_mos, r4, r6, r_mndwi); unlink(c(tmp_b4, tmp_b6))
    cat(sprintf("  Fecha %s (%d tiles) -> MNDWI mediano municipal = %.4f\n",
                fechas_u09[d_i], length(f_sub), median(mat_mndwi[, d_i], na.rm = TRUE)))
  }

  mndwi_2024 <- rowMeans(mat_mndwi, na.rm = TRUE)
  mndwi_2024[is.nan(mndwi_2024)] <- NA_real_
  cat("MODIS MNDWI 2024 completado. Rango:", round(min(mndwi_2024, na.rm = TRUE), 4),
      "a", round(max(mndwi_2024, na.rm = TRUE), 4), "\n\n")
}, error = function(e) {
  cat("ERROR EN STAC modis-09A1-061:", conditionMessage(e), "\n\n")
})
}

# ------------------------------------------------------------------------------
# 3. CONSOLIDAR Y EXPORTAR data/interim/satelital_343.csv
# ------------------------------------------------------------------------------
df_sat <- tibble::tibble(
  cod_mun           = mun_sf$cod_mun,
  fuente_satelital  = "FALLBACK_ZENODO_STAC_MODIS_IOLULC",
  viirs_avg_2024    = viirs_avg_2024,
  viirs_med_2024    = viirs_med_2024,
  viirs_max_2024    = viirs_max_2024,
  viirs_sum_2024    = viirs_sum_2024,
  viirs_cf_cvg_2024 = NA_real_,
  viirs_avg_2012    = viirs_avg_2012,
  ndvi_2024         = ndvi_2024,
  mndwi_2024        = mndwi_2024,
  m2_auo_dw         = m2_auo_dw,
  m2_auo_modis      = NA_real_,
  modis_year        = 2023L
) |> arrange(cod_mun)

write_csv(df_sat, "data/interim/satelital_343.csv")

t_tot <- round(as.numeric(difftime(Sys.time(), t_ini, units = "secs")), 1)
cat("======================================================================\n")
cat("Respaldo satelital guardado en data/interim/satelital_343.csv\n")
cat("Filas:", nrow(df_sat), "| Columnas:", ncol(df_sat), "| Tiempo total:", t_tot, "segundos\n")
num_sat <- df_sat |> select(where(is.numeric))
res_sat <- tibble::tibble(
  variable = names(num_sat),
  n_obs    = sapply(num_sat, function(x) sum(!is.na(x))),
  n_na     = sapply(num_sat, function(x) sum(is.na(x))),
  n_cero   = sapply(num_sat, function(x) sum(x == 0, na.rm = TRUE)),
  min      = round(sapply(num_sat, function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)), 4),
  mediana  = round(sapply(num_sat, function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)), 4),
  max      = round(sapply(num_sat, function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)), 4)
)
print(as.data.frame(res_sat))
cat("======================================================================\n")
