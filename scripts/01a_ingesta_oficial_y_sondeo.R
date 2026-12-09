# ==============================================================================
# FASE 1A: INGESTA OFICIAL (GEO, INE CPV-2024, WORLDPOP) + SONDEO SATELITAL/OHSOME
# Proyecto: Pobreza NBI y Datos Geoespaciales en Bolivia (343 municipios)
# ==============================================================================

options(timeout = 600, width = 160, tibble.width = Inf)

# 0. Verificar/instalar paquetes adicionales de Fase 1
repos_actual <- getOption("repos")
if (is.null(repos_actual) || identical(unname(repos_actual["CRAN"]), "@CRAN@") || is.na(repos_actual["CRAN"])) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}
extras <- c("rvest", "igraph")
faltan_extras <- setdiff(extras, rownames(installed.packages()))
if (length(faltan_extras) > 0) {
  install.packages(faltan_extras, dependencies = NA)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(readxl)
  library(httr2)
  library(jsonlite)
  library(rvest)
  library(sf)
  library(terra)
  library(rstac)
})

# Crear subcarpetas de datos crudos (rutas relativas desde la raíz del proyecto)
dirs <- c("data/raw/geo", "data/raw/ine", "data/raw/worldpop", "outputs/logs", "outputs/tables")
invisible(lapply(dirs, dir.create, recursive = TRUE, showWarnings = FALSE))

# Redirigir log completo a archivo y consola
log_file <- "outputs/logs/fase1a_sondeo.txt"
sink(log_file, split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("INICIO FASE 1A:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARTOGRAFÍA OFICIAL: 343 UNIDADES MUNICIPALES CPV-2024 (Lab TecnoSocial)
# ------------------------------------------------------------------------------
cat("=== 1. CARTOGRAFÍA OFICIAL (343 UNIDADES) ===\n")
base_geo <- "https://lab-tecnosocial.github.io/municipios-bolivia-2024/"
archivos_geo <- c(
  "municipios_bolivia_2024.geojson",
  "municipios_bolivia_2024.csv",
  "departamentos_bolivia.geojson"
)

for (f in archivos_geo) {
  dest <- file.path("data/raw/geo", f)
  if (!file.exists(dest)) {
    download.file(paste0(base_geo, f), destfile = dest, mode = "wb", quiet = TRUE)
  }
  cat("Archivo:", dest, "| Bytes:", file.info(dest)$size, "\n")
}

mun_sf <- st_read("data/raw/geo/municipios_bolivia_2024.geojson", quiet = TRUE)
cat("Filas (unidades territoriales):", nrow(mun_sf), "\n")
cat("CRS:", st_crs(mun_sf)$input, "\n")
cat("Geometrías válidas:", sum(st_is_valid(mun_sf)), "/", nrow(mun_sf), "\n")
cat("Columnas:", paste(names(mun_sf), collapse = ", "), "\n")
print(head(st_drop_geometry(mun_sf), 5))
cat("Área total calculada (km2):", round(sum(as.numeric(st_area(mun_sf))) / 1e6, 2), "\n\n")

# ------------------------------------------------------------------------------
# 2. DESCUBRIMIENTO E INGESTA INE CPV-2024 (rvest + HEAD Nextcloud — Tema 3)
# ------------------------------------------------------------------------------
cat("=== 2. SONDEO Y DESCARGA INE CPV-2024 ===\n")
extraer_enlaces_archivos <- function(url_pag) {
  tryCatch({
    pag <- read_html(url_pag)
    enlaces <- pag |> html_elements("a")
    tibble::tibble(
      texto = str_squish(html_text2(enlaces)),
      href  = html_attr(enlaces, "href")
    ) |>
      filter(!is.na(href)) |>
      filter(
        str_detect(tolower(href), "\\.(xlsx|xls|csv|zip|pdf|rar)$") |
          str_detect(tolower(href), "nube\\.ine\\.gob\\.bo|nimbus\\.ine\\.gob\\.bo") |
          str_detect(tolower(texto), "nbi|pobreza|empleo|econ|csv|descarga|redatam")
      ) |>
      distinct()
  }, error = function(e) {
    tibble::tibble(texto = "ERROR", href = conditionMessage(e))
  })
}

inspeccionar_nextcloud <- function(urls_vec) {
  res_nc <- lapply(urls_vec, function(u) {
    tryCatch({
      r <- request(u) |>
        req_method("HEAD") |>
        req_timeout(15) |>
        req_error(is_error = function(x) FALSE) |>
        req_perform()
      cd <- resp_header(r, "content-disposition")
      if (is.null(cd)) cd <- ""
      fn_raw <- str_match(cd, "filename\\*=UTF-8''([^;]+)")[, 2]
      if (is.na(fn_raw)) fn_raw <- str_match(cd, 'filename="([^"]+)"')[, 2]
      fn_dec <- if (!is.na(fn_raw)) utils::URLdecode(fn_raw) else NA_character_
      sz_mb  <- round(as.numeric(resp_header(r, "content-length") %||% NA_character_) / 1e6, 2)
      tibble::tibble(status = resp_status(r), archivo = fn_dec, size_mb = sz_mb, url = u)
    }, error = function(e) {
      tibble::tibble(status = -1L, archivo = paste("ERROR:", conditionMessage(e)), size_mb = NA_real_, url = u)
    })
  })
  bind_rows(res_nc)
}

url_pobreza   <- "https://cpv2024.ine.gob.bo/index.php/tabulados-sobre-la-tematica-pobreza/"
url_descargas <- "https://cpv2024.ine.gob.bo/index.php/principal/descargas/"
url_economia  <- "https://cpv2024.ine.gob.bo/index.php/resultados/sociales-y-economicas/resultados-caracteristicas-soc-eco-condicion-de-actividad/"

cat("\n--- Enlaces detectados en Tabulados (página central de cuadros Excel INE) ---\n")
links_pob <- extraer_enlaces_archivos(url_pobreza)
print(as.data.frame(links_pob))

urls_nube_pob <- links_pob |>
  filter(str_detect(href, "nube\\.ine\\.gob\\.bo|nimbus\\.ine\\.gob\\.bo")) |>
  pull(href)
cat("\n--- Resolución HEAD (Content-Disposition) de archivos Nextcloud en Tabulados ---\n")
catalogo_tabulados <- inspeccionar_nextcloud(urls_nube_pob)
print(as.data.frame(catalogo_tabulados))

cat("\n--- Enlaces detectados en Descargas Generales (Microdatos CSV / REDATAM) ---\n")
links_desc <- extraer_enlaces_archivos(url_descargas)
urls_nimbus_desc <- links_desc |>
  filter(str_detect(href, "nube\\.ine\\.gob\\.bo|nimbus\\.ine\\.gob\\.bo")) |>
  pull(href)
print(as.data.frame(links_desc))
if (length(urls_nimbus_desc) > 0) {
  cat("\n--- Resolución HEAD de paquetes de microdatos en Descargas ---\n")
  print(as.data.frame(inspeccionar_nextcloud(urls_nimbus_desc)))
}

cat("\n--- Enlaces detectados en página Resultados Características Económicas ---\n")
links_econ <- extraer_enlaces_archivos(url_economia)
print(as.data.frame(links_econ))

# Descargar automáticamente el tabulado oficial de POBREZA (NBI, ~1.0 MB) vía libcurl
# (CARACTERÍSTICAS ECONÓMICAS.xlsx de 61.91 MB queda verificado en el catálogo para Sub-fase 1B)
objetivos_ine <- catalogo_tabulados |>
  filter(!is.na(archivo)) |>
  filter(str_detect(toupper(archivo), "^POBREZA"))

if (nrow(objetivos_ine) > 0) {
  for (i in seq_len(nrow(objetivos_ine))) {
    u <- objetivos_ine$url[i]
    fname_orig <- objetivos_ine$archivo[i]
    fname_safe <- iconv(fname_orig, from = "UTF-8", to = "ASCII//TRANSLIT") |>
      str_replace_all("[^A-Za-z0-9_\\.\\-]+", "_")
    dest <- file.path("data/raw/ine", fname_safe)
    if (!file.exists(dest) || file.info(dest)$size == 0) {
      cat("\nDescargando", fname_orig, "->", dest, "...\n")
      try(curl::curl_download(u, destfile = dest, quiet = TRUE), silent = TRUE)
    }
    if (file.exists(dest) && file.info(dest)$size > 0) {
      cat("\nArchivo disponible:", dest, "(original:", fname_orig, ") | Bytes:", file.info(dest)$size, "\n")
      hojas <- tryCatch(excel_sheets(dest), error = function(e) character(0))
      cat("Total hojas (", length(hojas), "):", paste(hojas, collapse = " | "), "\n")
      if ("2" %in% hojas) {
        s2_full <- read_excel(dest, sheet = "2", col_names = FALSE)
        hdr_s2  <- apply(s2_full[4:6, ], 2, function(cl) paste(na.omit(as.character(cl)), collapse = " > "))
        cat("Esquema completo Hoja '2' (", nrow(s2_full), "filas x", ncol(s2_full), "cols ):\n")
        for (j in seq_along(hdr_s2)) cat(sprintf("  Col %2d: %s\n", j, hdr_s2[j]))
        n_mun_rows <- sum(s2_full[[3]] == "Municipio", na.rm = TRUE)
        n_mun_tot  <- sum(s2_full[[3]] == "Municipio" & !(s2_full[[7]] %in% c("Urbana", "Rural")), na.rm = TRUE)
        cat("Filas NIVEL=='Municipio':", n_mun_rows, "| Filas Total Municipal/TIOC (excl. Urbana/Rural):", n_mun_tot, "\n")
      }
      for (h_idx in seq_len(min(3, length(hojas)))) {
        cat(sprintf("\nVista previa hoja %d ['%s'] (primeras 15 filas, hasta 10 cols):\n", h_idx, hojas[h_idx]))
        prev <- tryCatch(read_excel(dest, sheet = hojas[h_idx], n_max = 15), error = function(e) NULL)
        if (!is.null(prev)) print(prev[, seq_len(min(10, ncol(prev)))])
      }
    }
  }
} else {
  cat("AVISO: No se detectó tabulado Excel de Pobreza en el catálogo Nextcloud.\n")
}
cat("\n")

# ------------------------------------------------------------------------------
# 3. WORLDPOP BOLIVIA 2020 (CONSTRAINED 100m)
# ------------------------------------------------------------------------------
cat("=== 3. WORLDPOP BOLIVIA 2020 ===\n")
url_wp_dir <- "https://data.worldpop.org/GIS/Population/Global_2000_2020_Constrained/2020/BSGM/BOL/"
wp_links <- tryCatch({
  read_html(url_wp_dir) |>
    html_elements("a") |>
    html_attr("href") |>
    (\(x) x[str_detect(x, "\\.tif$")])()
}, error = function(e) paste("ERROR:", conditionMessage(e)))

cat("Archivos .tif en WorldPop BSGM/BOL:\n")
print(wp_links)

tif_objetivo <- wp_links[str_detect(wp_links, "UNadj_constrained\\.tif$")][1]
if (!is.na(tif_objetivo) && length(tif_objetivo) == 1) {
  dest_wp <- file.path("data/raw/worldpop", tif_objetivo)
  if (!file.exists(dest_wp)) {
    download.file(paste0(url_wp_dir, tif_objetivo), destfile = dest_wp, mode = "wb", quiet = TRUE)
  }
  r_wp <- rast(dest_wp)
  cat("WorldPop descargado:", dest_wp, "| Bytes:", file.info(dest_wp)$size, "\n")
  cat("CRS:", crs(r_wp, describe = TRUE)$name, "| Res:", paste(res(r_wp), collapse = " x "), "\n")
  cat("Suma total poblacional WorldPop 2020:", round(global(r_wp, "sum", na.rm = TRUE)[[1]], 0), "\n\n")
} else {
  cat("AVISO: Revisar estructura alternativa de WorldPop.\n\n")
}

# ------------------------------------------------------------------------------
# 4. SONDEO SATELITAL SIN CUENTA: EOG VIIRS 2024 + PLANETARY COMPUTER STAC
# ------------------------------------------------------------------------------
cat("=== 4A. SONDEO EOG VIIRS ANNUAL V2.2 (2024) ===\n")
viirs_urls <- c(
  v22_2024 = "https://eogdata.mines.edu/nighttime_light/annual/v22/2024/",
  v22_2023 = "https://eogdata.mines.edu/nighttime_light/annual/v22/2023/"
)
for (nm in names(viirs_urls)) {
  res <- tryCatch({
    resp <- request(viirs_urls[[nm]]) |>
      req_timeout(20) |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    body_txt <- resp_body_string(resp)
    tifs <- str_extract_all(body_txt, "[A-Za-z0-9_\\.\\-]+\\.tif(\\.gz)?")[[1]] |> unique()
    es_login <- str_detect(resp$url, "eogauth\\.mines\\.edu|openid-connect")
    list(status = resp_status(resp), redirected_to_login = es_login, final_url = resp$url, n_tifs = length(tifs), sample_tifs = head(tifs, 6))
  }, error = function(e) list(status = "ERROR", msg = conditionMessage(e)))
  cat(nm, "-> Status:", res$status, "| Redirigido a OAuth Login:", res$redirected_to_login,
      "| Final URL:", substr(res$final_url, 1, 110), "| TIFs detectados:", res$n_tifs, "\n")
  if (!is.null(res$sample_tifs) && length(res$sample_tifs) > 0) {
    cat("   Ejemplos:", paste(res$sample_tifs, collapse = ", "), "\n")
  }
}

cat("\n=== 4B. SONDEO PLANETARY COMPUTER STAC (BOLIVIA BBOX) ===\n")
bbox_bol <- c(-69.65, -22.90, -57.45, -9.67)
stac_pc <- stac("https://planetarycomputer.microsoft.com/api/stac/v1")

colecciones <- list(
  list(id = "modis-13Q1-061",     dt = "2024-01-01/2024-12-31"),
  list(id = "modis-09A1-061",     dt = "2024-01-01/2024-12-31"),
  list(id = "io-lulc-annual-v02", dt = "2023-01-01/2024-12-31"),
  list(id = "esa-worldcover",     dt = "2020-01-01/2024-12-31"),
  list(id = "sentinel-2-l2a",     dt = "2024-07-01/2024-07-31")
)

extraer_fecha_stac <- function(feat) {
  p <- feat$properties
  val <- p$datetime
  if (is.null(val) || !nzchar(as.character(val))) val <- p$start_datetime
  if (is.null(val) || !nzchar(as.character(val))) val <- p$end_datetime
  if (is.null(val) || !nzchar(as.character(val))) return(NA_character_)
  substr(as.character(val), 1, 10)
}

for (col in colecciones) {
  out <- tryCatch({
    q <- stac_pc |>
      stac_search(collections = col$id, bbox = bbox_bol, datetime = col$dt, limit = 100) |>
      post_request()
    n_ret <- length(q$features)
    matched <- if (!is.null(q$context$matched)) q$context$matched else NA
    fechas <- if (n_ret > 0) vapply(q$features, extraer_fecha_stac, character(1)) else character(0)
    fechas_val <- fechas[!is.na(fechas)]
    assets <- if (n_ret > 0) paste(names(q$features[[1]]$assets), collapse = ", ") else "N/A"
    list(
      ok = TRUE,
      n_ret = n_ret,
      matched = matched,
      rango = if (length(fechas_val) > 0) paste(min(fechas_val), "a", max(fechas_val)) else "Sin fechas",
      assets = assets
    )
  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))

  if (isTRUE(out$ok)) {
    cat(sprintf("%-20s | Ítems devueltos (limit=100) / matched: %d / %s | Rango fechas: %s\n   Assets: %s\n",
                col$id, out$n_ret, as.character(out$matched), out$rango, out$assets))
  } else {
    cat(sprintf("%-20s | ERROR: %s\n", col$id, out$msg))
  }
}
cat("\n")

# ------------------------------------------------------------------------------
# 5. PILOTO OHSOME API (10 MUNICIPIOS ESTRATIFICADOS — CORTE 2024-12-31)
#    + SONDEO RESPALDO ABIERTO GEOFABRIK OSM HISTÓRICO (2025-01-01)
# ------------------------------------------------------------------------------
cat("=== 5. PILOTO OHSOME API (10 MUNICIPIOS, CORTE 2024-12-31) ===\n")

# Construir código municipal INE de 6 dígitos (idep + iprov + imun) y usar nombre_mun
mun_sf$area_km2 <- as.numeric(st_area(mun_sf)) / 1e6
mun_sf$cod_mun  <- paste0(mun_sf$idep, mun_sf$iprov, mun_sf$imun)
col_nombre <- "nombre_mun"
col_cod    <- "cod_mun"
cat("Columna nombre municipal:", col_nombre, "| Columna código 6 dígitos:", col_cod, "\n")

# Verificar estado real de OHsome v1 vs v2
r_v1_probe <- tryCatch({
  resp <- request("https://api.ohsome.org/v1/metadata") |> req_timeout(15) |> req_perform()
  paste0("HTTP ", resp_status(resp), " -> Redirigido a: ", resp$url, " (", resp_content_type(resp), ")")
}, error = function(e) paste("ERROR:", conditionMessage(e)))
cat("Sondeo OHsome v1 (/v1/metadata):", r_v1_probe, "\n")

r_v2_probe <- tryCatch({
  resp <- request("https://api.heigit.org/ohsome-api/v2/metadata") |> req_timeout(15) |> req_perform()
  paste0("HTTP ", resp_status(resp), " -> ", substr(resp_body_string(resp), 1, 220))
}, error = function(e) paste("ERROR:", conditionMessage(e)))
cat("Sondeo OHsome v2 (/v2/metadata):", r_v2_probe, "\n")

ohsome_key <- Sys.getenv("OHSOME_API_KEY", unset = "")
cat("Variable de entorno OHSOME_API_KEY presente:", nzchar(ohsome_key), "\n")

# Seleccionar 10 municipios estratificados: 3 eje troncal + 2 muy pequeños + 3 medianos + 2 muy extensos
nombres_norm <- tolower(iconv(mun_sf[[col_nombre]], from = "UTF-8", to = "ASCII//TRANSLIT"))
idx_urb <- which(nombres_norm %in% c("la paz", "nuestra senora de la paz", "el alto", "santa cruz de la sierra"))
set.seed(2026)
resto_idx <- setdiff(seq_len(nrow(mun_sf)), idx_urb)
ord_area  <- resto_idx[order(mun_sf$area_km2[resto_idx])]
idx_piloto <- unique(c(
  idx_urb,
  head(ord_area, 2),
  ord_area[round(length(ord_area) * c(0.45, 0.50, 0.55))],
  tail(ord_area, 2)
))
idx_piloto <- head(idx_piloto, 10)
piloto_sf  <- mun_sf[idx_piloto, ]

consultar_ohsome_v2_count <- function(geom_sf_1row, filtro, fecha_iso = "2024-12-31T23:59:59Z", api_key = "") {
  s2_prev <- sf_use_s2()
  suppressMessages(sf_use_s2(FALSE))
  g_simp <- suppressWarnings(
    st_make_valid(geom_sf_1row) |>
      st_simplify(dTolerance = 0.001, preserveTopology = TRUE) |>
      st_cast("MULTIPOLYGON")
  )
  suppressMessages(sf_use_s2(s2_prev))

  tmp_gj <- tempfile(fileext = ".geojson")
  st_write(st_geometry(g_simp), tmp_gj, driver = "GeoJSON", quiet = TRUE)
  gj_obj <- fromJSON(tmp_gj, simplifyVector = FALSE)
  unlink(tmp_gj)
  geom_json <- gj_obj$features[[1]]$geometry

  payload <- list(
    aoi = geom_json,
    filter = filtro,
    time = list(start = fecha_iso, end = fecha_iso)
  )

  t0 <- Sys.time()
  res <- tryCatch({
    req <- request("https://api.heigit.org/ohsome-api/v2/stats/features/count.json") |>
      req_body_json(payload, auto_unbox = TRUE) |>
      req_timeout(45) |>
      req_error(is_error = function(r) FALSE)
    if (nzchar(api_key)) {
      req <- req |> req_headers(authorization = api_key)
    }
    resp <- req_perform(req)
    dt_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    st_code <- resp_status(resp)
    if (st_code == 200) {
      js <- resp_body_json(resp)
      val <- if (!is.null(js$value) && length(js$value) > 0) as.numeric(js$value[[1]]) else NA_real_
      list(status = st_code, val = val, sec = round(dt_sec, 2), msg = "OK")
    } else {
      err_txt <- tryCatch(resp_body_string(resp), error = function(e) "")
      list(status = st_code, val = NA_real_, sec = round(dt_sec, 2), msg = str_squish(substr(err_txt, 1, 80)))
    }
  }, error = function(e) list(status = -1L, val = NA_real_, sec = NA_real_, msg = conditionMessage(e)))
  res
}

res_piloto <- vector("list", nrow(piloto_sf))
for (i in seq_len(nrow(piloto_sf))) {
  m_nom  <- piloto_sf[[col_nombre]][i]
  m_dep  <- piloto_sf[["nombre_dep"]][i]
  m_cod  <- piloto_sf[[col_cod]][i]
  r_crts <- consultar_ohsome_v2_count(piloto_sf[i, ], "highway=* and geometry:line", api_key = ohsome_key)
  r_edi  <- consultar_ohsome_v2_count(piloto_sf[i, ], "building=*", api_key = ohsome_key)
  r_edu  <- consultar_ohsome_v2_count(piloto_sf[i, ], "amenity=school", api_key = ohsome_key)
  r_serv <- consultar_ohsome_v2_count(piloto_sf[i, ], "amenity=* or shop=* or healthcare=*", api_key = ohsome_key)

  res_piloto[[i]] <- tibble::tibble(
    codigo      = as.character(m_cod),
    departamento = as.character(m_dep),
    municipio   = as.character(m_nom),
    area_km2    = round(piloto_sf$area_km2[i], 1),
    crts_vias   = r_crts$val,
    edi_edif    = r_edi$val,
    edu_escuel  = r_edu$val,
    serv_total  = r_serv$val,
    http_codes  = paste(c(r_crts$status, r_edi$status, r_edu$status, r_serv$status), collapse = "/"),
    http_ok     = all(c(r_crts$status, r_edi$status, r_edu$status, r_serv$status) == 200),
    seg_total   = round(sum(c(r_crts$sec, r_edi$sec, r_edu$sec, r_serv$sec), na.rm = TRUE), 2),
    detalle_api = r_edi$msg
  )
}

df_piloto <- bind_rows(res_piloto)
print(df_piloto, n = 15, width = 160)
write_csv(df_piloto, "outputs/tables/fase1a_piloto_ohsome.csv")

cat("\n--- Sondeo de respaldo abierto sin API Key: Geofabrik OSM histórico Bolivia (corte 2025-01-01) ---\n")
url_geofabrik_250101 <- "https://download.geofabrik.de/south-america/bolivia-250101.osm.pbf"
gf_head <- tryCatch({
  r <- request(url_geofabrik_250101) |> req_method("HEAD") |> req_timeout(15) |> req_perform()
  paste0("HTTP ", resp_status(r), " | Bytes: ", resp_header(r, "content-length"),
         " (", round(as.numeric(resp_header(r, "content-length")) / 1e6, 2), " MB)")
}, error = function(e) paste("ERROR:", conditionMessage(e)))
cat("Geofabrik bolivia-250101.osm.pbf ->", gf_head, "\n")
cat("Driver GDAL OSM disponible en sf:", "OSM" %in% st_drivers()$name, "\n")

cat("\n======================================================================\n")
cat("FIN FASE 1A:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
