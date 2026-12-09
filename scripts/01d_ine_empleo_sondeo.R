# ==============================================================================
# FASE 1B (PASO 3): SONDEO DE VELOCIDAD Y ESTRUCTURA DE EMPLEO CPV-2024 (INE)
# Compara velocidad real:
#   1) CARACTERÍSTICAS ECONÓMICAS.xlsx (61.91 MB en nube.ine.gob.bo)
#   2) Base de datos CSV.zip (430.27 MB en nimbus.ine.gob.bo)
# Si el Excel ya existe o descarga rápido (>= 300 KB/s), lo descarga e inspecciona.
# Salida log: outputs/logs/fase1b_empleo_sondeo.txt
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readxl)
  library(stringr)
  library(httr2)
  library(curl)
})

dir.create("data/raw/ine", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase1b_empleo_sondeo.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("SONDEO DE VELOCIDAD Y EMPLEO INE CPV-2024:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

url_excel_econ <- "https://nube.ine.gob.bo/index.php/s/kp4IEAoiKeTKgAG/download"
url_zip_csv    <- "https://nimbus.ine.gob.bo/index.php/s/qEmK9gnkGCZ3K7D/download"
dest_excel     <- "data/raw/ine/CARACTERISTICAS_ECONOMICAS.xlsx"

medir_velocidad_endpoint <- function(nombre, url, seg_prueba = 15) {
  # 1. HEAD para tamaño exacto y soporte de Range
  info_head <- tryCatch({
    r_h <- request(url) |> req_method("HEAD") |> req_timeout(15) |> req_perform()
    list(
      status = resp_status(r_h),
      bytes  = as.numeric(resp_header(r_h, "content-length") %||% NA_character_),
      ranges = resp_header(r_h, "accept-ranges") %||% "none"
    )
  }, error = function(e) list(status = -1L, bytes = NA_real_, ranges = "error"))

  # 2. Prueba cronometrada de descarga por streaming real durante `seg_prueba` segundos (cuenta bytes aunque corte por timeout)
  h <- new_handle(timeout = seg_prueba, connecttimeout = 10, followlocation = TRUE)
  bytes_dl <- 0
  t0 <- Sys.time()
  tryCatch({
    curl_fetch_stream(url, fun = function(chunk) {
      bytes_dl <<- bytes_dl + length(chunk)
    }, handle = h)
  }, error = function(e) NULL)
  dt_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

  kbps <- if (dt_sec > 0) round((bytes_dl / 1024) / dt_sec, 2) else 0
  size_mb <- round(info_head$bytes / 1e6, 2)
  est_min <- if (kbps > 0 && !is.na(info_head$bytes)) round(((info_head$bytes / 1024) / kbps) / 60, 1) else NA_real_

  tibble::tibble(
    fuente        = nombre,
    http_head     = info_head$status,
    accept_ranges = info_head$ranges,
    tamano_mb     = size_mb,
    seg_muestra   = round(dt_sec, 2),
    kb_descargados = round(bytes_dl / 1024, 1),
    velocidad_kbs = kbps,
    tiempo_est_min = est_min
  )
}

# Verificar si el Excel ya fue colocado manualmente en data/raw/ine/
rutas_candidatas <- c(
  dest_excel,
  "data/raw/ine/CARACTERÍSTICAS ECONÓMICAS.xlsx"
)
existente <- rutas_candidatas[file.exists(rutas_candidatas) & file.info(rutas_candidatas)$size > 5e7]

cat("=== 1. MEDICIÓN EMPÍRICA DE VELOCIDAD (VENTANA 15 SEGUNDOS POR SERVIDOR) ===\n")
bench_nube   <- medir_velocidad_endpoint("nube.ine.gob.bo (CARACTERISTICAS_ECONOMICAS.xlsx)", url_excel_econ, seg_prueba = 15)
bench_nimbus <- medir_velocidad_endpoint("nimbus.ine.gob.bo (Base de datos CSV.zip)", url_zip_csv, seg_prueba = 15)
df_bench <- bind_rows(bench_nube, bench_nimbus)
print(as.data.frame(df_bench))
cat("\n")

# Si el archivo aún no existe y la velocidad de nube.ine.gob.bo es rápida (>= 300 KB/s, <= 3.5 min), descargarlo ahora
if (length(existente) == 0 && bench_nube$velocidad_kbs >= 300) {
  cat("Velocidad rápida detectada en nube.ine.gob.bo (>=", 300, "KB/s). Descargando CARACTERISTICAS_ECONOMICAS.xlsx completo...\n")
  h_full <- new_handle(timeout = 600, followlocation = TRUE)
  tryCatch({
    curl_download(url_excel_econ, destfile = dest_excel, quiet = TRUE, handle = h_full)
    if (file.exists(dest_excel) && file.info(dest_excel)$size > 5e7) {
      existente <- dest_excel
    }
  }, error = function(e) cat("Error descargando Excel completo:", conditionMessage(e), "\n"))
}

cat("=== 2. INSPECCIÓN DE ESTRUCTURA O RECOMENDACIÓN OPERATIVA ===\n")
if (length(existente) >= 1) {
  ruta_ok <- existente[1]
  cat("Archivo Excel disponible localmente:", ruta_ok, "| Bytes:", file.info(ruta_ok)$size, "\n")
  hojas <- excel_sheets(ruta_ok)
  cat("Total hojas (", length(hojas), "):", paste(hojas, collapse = " | "), "\n\n")
  if ("Índice" %in% hojas || "Indice" %in% hojas) {
    h_idx <- hojas[str_detect(tolower(hojas), "ndice")][1]
    cat("--- Contenido completo de la hoja Índice ---\n")
    idx_df <- read_excel(ruta_ok, sheet = h_idx)
    print(as.data.frame(idx_df))
  }
  # Inspeccionar encabezados de las primeras 3 hojas de datos
  hojas_datos <- setdiff(hojas, c("Índice", "Indice", "Glosario", "Ficha técnica", "Ficha Tecnica"))
  for (sh in head(hojas_datos, 3)) {
    cat(sprintf("\n--- Encabezados hoja '%s' (primeras 8 filas) ---\n", sh))
    sh_raw <- read_excel(ruta_ok, sheet = sh, n_max = 8, col_names = FALSE)
    for (j in seq_len(ncol(sh_raw))) {
      vals <- na.omit(as.character(sh_raw[1:7, j][[1]]))
      cat(sprintf("  Col %2d: %s\n", j, paste(str_squish(vals), collapse = " | ")))
    }
  }
  if ("3" %in% hojas) {
    cat("\n--- Verificación de filas municipales en Hoja '3' (Indicadores de Empleo 2001/2012/2024) ---\n")
    h3_full <- read_excel(ruta_ok, sheet = "3", col_names = FALSE)
    cat("Dimensiones completas Hoja '3':", nrow(h3_full), "x", ncol(h3_full), "\n")
    cat("Valores de NIVEL (Col 3):\n")
    print(table(as.character(h3_full[[3]]), useNA = "no"))
    m3 <- h3_full |> filter(as.character(...3) == "Municipio/TIOC")
    cat("Valores de ÁREA Y GRUPO DE EDAD (Col 7) dentro de NIVEL == 'Municipio/TIOC' (primeros 21):\n")
    print(head(unique(as.character(m3[[7]])), 21))
    m3_tot <- m3 |> filter(as.character(...6) == as.character(...7))
    cat("Filas donde Col 6 (MUNICIPIO/TIOC) == Col 7 (Total municipal):", nrow(m3_tot), "\n")
    print(head(m3_tot[, c(3, 4, 5, 6, 7, 35, 38, 41, 47, 50)], 6))
  }
} else {
  cat("CARACTERISTICAS_ECONOMICAS.xlsx aún no está en disco local.\n")
  cat(sprintf("- Velocidad medida en nube.ine.gob.bo (Excel 61.91 MB): %.2f KB/s (~%.1f min estimados por conexión simple).\n",
              bench_nube$velocidad_kbs, bench_nube$tiempo_est_min))
  cat(sprintf("- Velocidad medida en nimbus.ine.gob.bo (ZIP CSV 430.27 MB): %.2f KB/s (~%.1f min estimados por conexión simple).\n",
              bench_nimbus$velocidad_kbs, bench_nimbus$tiempo_est_min))

  if (bench_nimbus$velocidad_kbs > bench_nube$velocidad_kbs * 10 && bench_nimbus$tiempo_est_min < bench_nube$tiempo_est_min) {
    cat("RECOMENDACIÓN BASADA EN MEDICIÓN: nimbus.ine.gob.bo es sustancialmente más rápido que nube.ine.gob.bo.\n")
    cat("Conviene usar el ZIP de microdatos (nimbus.ine.gob.bo) o descargar CARACTERISTICAS_ECONOMICAS.xlsx desde navegador/gestor multihilo y guardarlo en data/raw/ine/CARACTERISTICAS_ECONOMICAS.xlsx.\n")
  } else {
    cat("RECOMENDACIÓN BASADA EN MEDICIÓN: nube.ine.gob.bo limita ancho de banda por conexión TCP (~10-50 KB/s).\n")
    cat("Para obtener la tasa de empleo municipal (er) sin esperar >60 min en R:\n")
    cat("  Opción A (más liviana, 61.91 MB): Descargar CARACTERISTICAS_ECONOMICAS.xlsx desde navegador o gestor multihilo (Accept-Ranges:", bench_nube$accept_ranges, ")\n")
    cat("    URL directa: ", url_excel_econ, "\n", sep = "")
    cat("    Guardar en : data/raw/ine/CARACTERISTICAS_ECONOMICAS.xlsx\n")
    cat("  Opción B (microdatos completos, 430.27 MB): Descargar Base de datos CSV.zip desde ", url_zip_csv, "\n", sep = "")
  }
}

cat("\n======================================================================\n")
cat("FIN SONDEO EMPLEO:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
