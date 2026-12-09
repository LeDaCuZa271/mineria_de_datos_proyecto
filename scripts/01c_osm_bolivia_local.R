# ==============================================================================
# FASE 1B (PASO 2): EXTRACCIÓN LOCAL OSM BOLIVIA (CORTE 2024-12-31) + GRAFOS
# Fuente: Geofabrik bolivia-250101.osm.pbf (cero API Key, corte 2025-01-01)
# Salidas: data/interim/osm_343.csv + outputs/logs/fase1b_osm_local.txt
# ==============================================================================
options(timeout = 900, width = 150)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(data.table)
  library(sf)
  library(igraph)
  library(curl)
})

dir.create("data/raw/osm", recursive = TRUE, showWarnings = FALSE)
dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase1b_osm_local.txt", split = TRUE)
on.exit(sink(), add = TRUE)

t_inicio <- Sys.time()
cat("======================================================================\n")
cat("INICIO EXTRACCIÓN OSM LOCAL BOLIVIA:", format(t_inicio, "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

pbf_url  <- "https://download.geofabrik.de/south-america/bolivia-250101.osm.pbf"
pbf_path <- "data/raw/osm/bolivia-250101.osm.pbf"

if (!file.exists(pbf_path) || file.info(pbf_path)$size < 1e8) {
  cat("Descargando bolivia-250101.osm.pbf (~155.1 MB) desde Geofabrik...\n")
  t_dl0 <- Sys.time()
  h_dl <- new_handle(timeout = 900, followlocation = TRUE)
  curl_download(pbf_url, pbf_path, quiet = TRUE, handle = h_dl)
  cat("Descarga completada en", round(as.numeric(difftime(Sys.time(), t_dl0, units = "secs")), 1), "s\n")
}
cat("PBF listo:", pbf_path, "| MB:", round(file.info(pbf_path)$size / 1e6, 2), "\n\n")

# Cargar 343 municipios en CRS métrico de Bolivia (EPSG:32720 UTM 20S)
mun_wgs <- st_read("data/raw/geo/municipios_bolivia_2024.geojson", quiet = TRUE) |>
  mutate(cod_mun = paste0(
    str_pad(idep, 2, pad = "0"),
    str_pad(iprov, 2, pad = "0"),
    str_pad(imun, 2, pad = "0")
  )) |>
  select(cod_mun, nombre_dep, nombre_mun)

mun_utm <- st_transform(mun_wgs, 32720) |> st_make_valid()

# --- 1. RED VIAL (crts, km_vias, ct, dt) ---
t1 <- Sys.time()
cat("--- 1. Leyendo capa 'lines' (highway IS NOT NULL) ---\n")
vias <- st_read(
  pbf_path,
  query = "SELECT osm_id, highway FROM lines WHERE highway IS NOT NULL",
  quiet = TRUE
)
vias <- vias[!st_is_empty(vias), ] |> st_transform(32720)
cat("Segmentos viales no vacíos en Bolivia:", nrow(vias),
    sprintf("(%.1f s)\n", as.numeric(difftime(Sys.time(), t1, units = "secs"))))

# Asignar cada vía a su municipio usando punto interior sobre la geometría (1 a 1 garantizado)
vias$len_km  <- as.numeric(st_length(vias)) / 1000
vias_pt      <- suppressWarnings(st_point_on_surface(vias))
idx_mun_v    <- st_intersects(vias_pt, mun_utm)
vias$cod_mun <- vapply(
  idx_mun_v,
  function(x) if (length(x) >= 1L) mun_utm$cod_mun[x[1L]] else NA_character_,
  character(1)
)
rm(vias_pt, idx_mun_v); gc()

# Extraer nodos inicial y final de cada segmento (snapping a grilla de 10 m en UTM 20S)
get_endpoints_utm <- function(sf_lines) {
  coords <- st_coordinates(sf_lines)
  id_col <- ncol(coords)
  dt_c <- as.data.table(coords)
  data.table::setnames(dt_c, c("X", "Y", paste0("L", seq_len(id_col - 2L))))
  grp_col <- names(dt_c)[id_col]
  ep <- dt_c[, .(
    from = paste0(round(X[1L], -1), "_", round(Y[1L], -1)),
    to   = paste0(round(X[.N], -1), "_", round(Y[.N], -1))
  ), by = c(grp_col)]
  data.table::setnames(ep, grp_col, "row_id")
  ep$row_id <- as.integer(ep$row_id)
  ep
}

cat("Calculando endpoints y métricas de grafo vial (ct, dt) por municipio...\n")
ep_vias <- get_endpoints_utm(vias)
vias_df <- tibble::tibble(
  row_id  = seq_len(nrow(vias)),
  cod_mun = vias$cod_mun,
  len_km  = vias$len_km
) |>
  left_join(as_tibble(ep_vias), by = "row_id") |>
  filter(!is.na(cod_mun), !is.na(from), !is.na(to))

rm(vias, ep_vias); gc()

calc_grafo_vial <- function(df_m) {
  edges <- df_m |> filter(from != to) |> select(from, to) |> distinct()
  if (nrow(edges) == 0L) {
    return(tibble::tibble(ct = 0L, dt = 0, vias_n_nodos = 0L, vias_n_aristas = 0L))
  }
  g <- graph_from_data_frame(edges, directed = FALSE)
  g <- simplify(g, remove.multiple = TRUE, remove.loops = TRUE)
  ed <- suppressWarnings(as.numeric(edge_density(g)))
  if (is.na(ed) || is.nan(ed)) ed <- 0
  tibble::tibble(
    ct             = as.integer(components(g)$no),
    dt             = ed,
    vias_n_nodos   = as.integer(vcount(g)),
    vias_n_aristas = as.integer(ecount(g))
  )
}

res_vias <- vias_df |>
  group_by(cod_mun) |>
  summarise(
    crts    = n(),
    km_vias = sum(len_km, na.rm = TRUE),
    .groups = "drop"
  )

res_grafos_v <- vias_df |>
  group_split(cod_mun) |>
  lapply(function(d) bind_cols(tibble::tibble(cod_mun = d$cod_mun[1L]), calc_grafo_vial(d))) |>
  bind_rows()

rm(vias_df); gc()
cat("Sección 1 (red vial) lista en", round(as.numeric(difftime(Sys.time(), t1, units = "secs")), 1), "s\n\n")

# --- 2. EDIFICACIONES (edi) ---
t2 <- Sys.time()
cat("--- 2. Leyendo capa 'multipolygons' (building IS NOT NULL) ---\n")
edi_poly <- st_read(
  pbf_path,
  query = "SELECT osm_id, building FROM multipolygons WHERE building IS NOT NULL",
  quiet = TRUE
)
edi_poly <- edi_poly[!st_is_empty(edi_poly), ]
edi_pts  <- suppressWarnings(st_point_on_surface(edi_poly)) |> st_transform(32720)
rm(edi_poly); gc()
cat("Edificaciones (polígonos) en Bolivia:", nrow(edi_pts), "\n")

idx_mun_e <- st_intersects(edi_pts, mun_utm)
res_edi <- tibble::tibble(
  cod_mun = vapply(
    idx_mun_e,
    function(x) if (length(x) >= 1L) mun_utm$cod_mun[x[1L]] else NA_character_,
    character(1)
  )
) |>
  filter(!is.na(cod_mun)) |>
  count(cod_mun, name = "edi")

rm(edi_pts, idx_mun_e); gc()
cat("Sección 2 (edificaciones) lista en", round(as.numeric(difftime(Sys.time(), t2, units = "secs")), 1), "s\n\n")

# --- 3. ESCUELAS (edu) Y SERVICIOS (serv, cs, ds) ---
t3 <- Sys.time()
cat("--- 3. Leyendo escuelas y servicios en 'points' y 'multipolygons' ---\n")
pts_srv <- st_read(
  pbf_path,
  query = "SELECT osm_id, other_tags FROM points WHERE other_tags LIKE '%\"amenity\"=>%' OR other_tags LIKE '%\"shop\"=>%' OR other_tags LIKE '%\"healthcare\"=>%'",
  quiet = TRUE
)
pts_srv <- pts_srv[!st_is_empty(pts_srv), ] |> st_transform(32720)

poly_srv <- st_read(
  pbf_path,
  query = "SELECT osm_id, amenity, shop, other_tags FROM multipolygons WHERE amenity IS NOT NULL OR shop IS NOT NULL OR other_tags LIKE '%\"healthcare\"=>%'",
  quiet = TRUE
)
poly_srv <- poly_srv[!st_is_empty(poly_srv), ]
poly_srv <- suppressWarnings(st_point_on_surface(poly_srv)) |> st_transform(32720)

pts_srv <- pts_srv |>
  mutate(es_school = str_detect(coalesce(other_tags, ""), '"amenity"=>"school"')) |>
  select(osm_id, es_school)

poly_srv <- poly_srv |>
  mutate(es_school = coalesce(amenity == "school", FALSE)) |>
  select(osm_id, es_school)

all_srv <- bind_rows(pts_srv, poly_srv)
cat("Total puntos/polígonos de servicios en Bolivia:", nrow(all_srv), "\n")

idx_mun_s <- st_intersects(all_srv, mun_utm)
all_srv$cod_mun <- vapply(
  idx_mun_s,
  function(x) if (length(x) >= 1L) mun_utm$cod_mun[x[1L]] else NA_character_,
  character(1)
)
all_srv <- all_srv |> filter(!is.na(cod_mun))
rm(pts_srv, poly_srv, idx_mun_s); gc()

res_edu_srv <- st_drop_geometry(all_srv) |>
  group_by(cod_mun) |>
  summarise(
    edu  = as.integer(sum(es_school, na.rm = TRUE)),
    serv = as.integer(n()),
    .groups = "drop"
  )

# Grafo de proximidad de servicios (umbral <= 1,000 metros dentro de cada municipio -> cs, ds)
cat("Calculando grafo de proximidad de servicios (<= 1 km: cs, ds)...\n")
calc_grafo_serv <- function(sf_m) {
  n_pts <- nrow(sf_m)
  if (n_pts == 0L) return(tibble::tibble(cs = 0L, ds = 0))
  if (n_pts == 1L) return(tibble::tibble(cs = 1L, ds = 0))
  if (n_pts > 3000L) {
    xy <- st_coordinates(sf_m)
    sf_m <- tibble::tibble(x = round(xy[, 1], -2), y = round(xy[, 2], -2)) |>
      distinct() |>
      st_as_sf(coords = c("x", "y"), crs = 32720)
    n_pts <- nrow(sf_m)
    if (n_pts <= 1L) return(tibble::tibble(cs = as.integer(n_pts), ds = 0))
  }
  nb <- st_is_within_distance(sf_m, sf_m, dist = 1000)
  el <- do.call(rbind, lapply(seq_len(n_pts), function(i) {
    js <- nb[[i]][nb[[i]] > i]
    if (length(js) == 0L) return(NULL)
    cbind(i, js)
  }))
  g <- make_empty_graph(n = n_pts, directed = FALSE)
  if (!is.null(el) && nrow(el) > 0L) g <- add_edges(g, as.vector(t(el)))
  ed <- suppressWarnings(as.numeric(edge_density(g)))
  if (is.na(ed) || is.nan(ed)) ed <- 0
  tibble::tibble(
    cs = as.integer(components(g)$no),
    ds = ed
  )
}

res_grafos_s <- all_srv |>
  group_split(cod_mun) |>
  lapply(function(d) bind_cols(tibble::tibble(cod_mun = d$cod_mun[1L]), calc_grafo_serv(d))) |>
  bind_rows()

cat("Sección 3 (escuelas y servicios) lista en", round(as.numeric(difftime(Sys.time(), t3, units = "secs")), 1), "s\n\n")

# --- 4. CONSOLIDACIÓN SOBRE LOS 343 MUNICIPIOS ---
osm_343 <- st_drop_geometry(mun_wgs) |>
  select(cod_mun) |>
  left_join(res_vias, by = "cod_mun") |>
  left_join(res_grafos_v, by = "cod_mun") |>
  left_join(res_edi, by = "cod_mun") |>
  left_join(res_edu_srv, by = "cod_mun") |>
  left_join(res_grafos_s, by = "cod_mun") |>
  mutate(across(-cod_mun, ~ coalesce(.x, 0))) |>
  arrange(cod_mun)

write_csv(osm_343, "data/interim/osm_343.csv")

t_total_sec <- round(as.numeric(difftime(Sys.time(), t_inicio, units = "secs")), 2)
cat("======================================================================\n")
cat("OSM 343 municipios guardado en data/interim/osm_343.csv\n")
cat("Filas:", nrow(osm_343), "| Columnas:", ncol(osm_343), "| Tiempo total:", t_total_sec, "segundos\n")
cat("Resumen de NAs y ceros estructurales por variable:\n")
res_osm <- tibble::tibble(
  variable = names(osm_343)[-1],
  n_na     = sapply(osm_343[, -1], function(x) sum(is.na(x))),
  n_cero   = sapply(osm_343[, -1], function(x) sum(x == 0, na.rm = TRUE)),
  min      = round(sapply(osm_343[, -1], min, na.rm = TRUE), 4),
  mediana  = round(sapply(osm_343[, -1], median, na.rm = TRUE), 4),
  max      = round(sapply(osm_343[, -1], max, na.rm = TRUE), 4)
)
print(as.data.frame(res_osm))
cat("======================================================================\n")
