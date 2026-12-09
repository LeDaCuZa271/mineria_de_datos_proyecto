# ==============================================================================
# FASE 1B (PASO 4): INTEGRACIÓN MAESTRA (343 MUNICIPIOS) — RECORD LINKAGE + AUDITORÍA
# Salidas: data/interim/bolivia_343_integrado.rds / .csv + outputs/logs/fase1b_integracion.txt
# ==============================================================================
options(width = 160, tibble.width = Inf)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(readxl)
  library(stringr)
  library(sf)
  library(terra)
  library(exactextractr)
})

dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase1b_integracion.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 1B — INTEGRACIÓN MAESTRA BOLIVIA (343 MUNICIPIOS):", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n\n")

norm_txt <- function(x) {
  x |>
    as.character() |>
    iconv(from = "UTF-8", to = "ASCII//TRANSLIT") |>
    str_to_lower() |>
    str_replace_all("\\(.*?\\)", " ") |>
    str_replace_all("[^a-z0-9 ]", " ") |>
    str_squish()
}

# 1. Cartografía base (343 unidades)
mun_sf <- st_read("data/raw/geo/municipios_bolivia_2024.geojson", quiet = TRUE) |>
  mutate(
    cod_mun    = paste0(
      str_pad(idep, 2, pad = "0"),
      str_pad(iprov, 2, pad = "0"),
      str_pad(imun, 2, pad = "0")
    ),
    area_km2   = as.numeric(st_area(geometry)) / 1e6,
    dep_norm   = norm_txt(nombre_dep),
    prov_norm  = norm_txt(nombre_prov),
    mun_norm   = norm_txt(nombre_mun)
  )
cat("1. Cartografía cargada:", nrow(mun_sf), "unidades municipales | códigos únicos:", n_distinct(mun_sf$cod_mun), "\n")

# 2. WorldPop 2020 (control poblacional)
r_wp <- rast("data/raw/worldpop/bol_ppp_2020_UNadj_constrained.tif")
mun_sf$pop_wp2020 <- as.numeric(exact_extract(r_wp, mun_sf, "sum", progress = FALSE))
cat("2. WorldPop 2020 extraído: suma nacional municipal =", round(sum(mun_sf$pop_wp2020, na.rm = TRUE), 0), "\n\n")

# 3. INE POBREZA.xlsx — Hoja '2' (NBI 2012 y 2024) y Hoja '4' (6 componentes NBI 2024)
h2_raw <- read_excel("data/raw/ine/POBREZA.xlsx", sheet = "2", col_names = FALSE)
nbi_h2 <- h2_raw |>
  filter(as.character(...3) == "Municipio") |>
  filter(!str_to_lower(str_squish(as.character(...7))) %in% c("urbana", "rural")) |>
  transmute(
    dep_ine          = as.character(...4),
    prov_ine         = as.character(...5),
    mun_ine          = as.character(...6),
    pob_nbi_2012     = suppressWarnings(as.numeric(...8)),
    nbi_2012         = suppressWarnings(as.numeric(...12)) / 100,  # proporción [0,1]
    pob_nbi_2024     = suppressWarnings(as.numeric(...16)),
    nbs_2024         = suppressWarnings(as.numeric(...18)) / 100,
    umbral_2024      = suppressWarnings(as.numeric(...19)) / 100,
    nbi_2024         = suppressWarnings(as.numeric(...20)) / 100,  # variable objetivo principal [0,1]
    pobre_mod_2024   = suppressWarnings(as.numeric(...21)) / 100,
    pobre_indig_2024 = suppressWarnings(as.numeric(...22)) / 100,
    pobre_marg_2024  = suppressWarnings(as.numeric(...23)) / 100,
    delta_nbi_12_24  = nbi_2024 - nbi_2012,
    dep_norm         = norm_txt(dep_ine),
    prov_norm        = norm_txt(prov_ine),
    mun_norm_raw     = norm_txt(mun_ine)
  )
cat("3A. Filas municipales extraídas Hoja '2' POBREZA.xlsx:", nrow(nbi_h2), "\n")

# Inspeccionar encabezados completos de Hoja '4' (19 columnas: 6 componentes 2012 + 6 componentes 2024)
h4_raw <- read_excel("data/raw/ine/POBREZA.xlsx", sheet = "4", col_names = FALSE)
cat("\n--- Encabezados completos por columna en Hoja '4' POBREZA.xlsx (filas 3 a 6) ---\n")
for (j in seq_len(ncol(h4_raw))) {
  vals_h <- na.omit(as.character(h4_raw[3:6, j][[1]]))
  cat(sprintf("  Col %2d (%s): %s\n", j, names(h4_raw)[j], paste(str_squish(vals_h), collapse = " | ")))
}

nbi_h4 <- h4_raw |>
  filter(as.character(...3) == "Municipio") |>
  filter(!str_to_lower(str_squish(as.character(...7))) %in% c("urbana", "rural"))
cat("\n3B. Filas municipales extraídas Hoja '4':", nrow(nbi_h4), "| Columnas totales:", ncol(nbi_h4), "\n")

# Mapeo verificado explícitamente contra columnas 14..19 de Hoja '4' (componentes CPV-2024 en porcentaje -> proporción [0,1])
# Nota: En Hoja '4' Col 6 tiene dos erratas tipográficas del INE ('TIOCaRaqaypampa' y 'TIOCaJatun Ayllu Yura') mientras Col 7 trae el guion correcto.
nbi_comp <- nbi_h4 |>
  transmute(
    dep_norm      = norm_txt(...4),
    prov_norm     = norm_txt(...5),
    mun_norm_raw  = norm_txt(...6),
    mun_norm_h4   = case_when(
      dep_norm == "cochabamba" & prov_norm == "mizque" & mun_norm_raw == "tiocaraqaypampa" ~ "tioc raqaypampa",
      dep_norm == "potosi" & prov_norm == "antonio quijarro" & mun_norm_raw == "tiocajatun ayllu yura" ~ "tioc jatun ayllu yura",
      TRUE ~ mun_norm_raw
    ),
    comp_mat_viv  = suppressWarnings(as.numeric(...14)) / 100,
    comp_esp_viv  = suppressWarnings(as.numeric(...15)) / 100,
    comp_agua_san = suppressWarnings(as.numeric(...16)) / 100,
    comp_energia  = suppressWarnings(as.numeric(...17)) / 100,
    comp_educ     = suppressWarnings(as.numeric(...18)) / 100,
    comp_salud    = suppressWarnings(as.numeric(...19)) / 100
  ) |>
  select(-mun_norm_raw)

nbi_h2 <- nbi_h2 |>
  mutate(
    mun_norm_h2 = case_when(
      dep_norm == "cochabamba" & prov_norm == "mizque" & mun_norm_raw == "tiocaraqaypampa" ~ "tioc raqaypampa",
      dep_norm == "potosi" & prov_norm == "antonio quijarro" & mun_norm_raw == "tiocajatun ayllu yura" ~ "tioc jatun ayllu yura",
      TRUE ~ mun_norm_raw
    )
  )

nbi_all <- left_join(nbi_h2, nbi_comp, by = c("dep_norm", "prov_norm", "mun_norm_h2" = "mun_norm_h4")) |>
  select(-mun_norm_h2)

# 4. Record Linkage estricto Geo (343) <-> INE (343)
cat("\n=== 4. AUDITORÍA DE RECORD LINKAGE (GEO 343 <-> INE 343) ===\n")
cruce_bruto <- mun_sf |>
  st_drop_geometry() |>
  select(cod_mun, nombre_dep, nombre_prov, nombre_mun, dep_norm, prov_norm, mun_norm) |>
  left_join(nbi_all, by = c("dep_norm", "prov_norm", "mun_norm" = "mun_norm_raw"))

cat("Paso 4a — Cruce directo tras normalización ASCII:", sum(!is.na(cruce_bruto$nbi_2024)), "/ 343\n")
disc_geo <- cruce_bruto |> filter(is.na(nbi_2024))
disc_ine <- anti_join(nbi_all, st_drop_geometry(mun_sf), by = c("dep_norm", "prov_norm", "mun_norm_raw" = "mun_norm"))
if (nrow(disc_geo) > 0) {
  cat("Discrepancia detectada antes de diccionario explícito (", nrow(disc_geo), "caso ):\n")
  cat("  GeoJSON ->", paste(disc_geo$cod_mun, disc_geo$nombre_dep, disc_geo$nombre_prov, disc_geo$nombre_mun,
                              paste0("[mun_norm='", disc_geo$mun_norm, "']"), sep = " | "), "\n")
  cat("  INE     ->", paste(disc_ine$dep_ine, disc_ine$prov_ine, disc_ine$mun_ine,
                              paste0("[mun_norm_raw='", disc_ine$mun_norm_raw, "']"), sep = " | "), "\n")
}

# Paso 4b — Diccionario explícito verificado 1 a 1 (en INE el guion UTF-8 de TIOC–Raqaypampa fue codificado como 'TIOCaRaqaypampa')
nbi_all <- nbi_all |>
  mutate(
    mun_norm = case_when(
      dep_norm == "cochabamba" & prov_norm == "mizque" & mun_norm_raw == "tiocaraqaypampa" ~ "tioc raqaypampa",
      dep_norm == "potosi" & prov_norm == "antonio quijarro" & mun_norm_raw == "tiocajatun ayllu yura" ~ "tioc jatun ayllu yura",
      TRUE ~ mun_norm_raw
    )
  )

cruce_final <- mun_sf |>
  st_drop_geometry() |>
  select(cod_mun, nombre_dep, nombre_prov, nombre_mun, dep_norm, prov_norm, mun_norm) |>
  left_join(nbi_all, by = c("dep_norm", "prov_norm", "mun_norm"))

sin_match_geo <- cruce_final |> filter(is.na(nbi_2024))
sin_match_ine <- anti_join(nbi_all, st_drop_geometry(mun_sf), by = c("dep_norm", "prov_norm", "mun_norm"))

cat("Paso 4b — Emparejados finales verificados:", sum(!is.na(cruce_final$nbi_2024)), "/ 343\n")
cat("Filas totales tras join (control 1:1 sin duplicados):", nrow(cruce_final), "\n")
cat("Sin emparejar en Geo:", nrow(sin_match_geo), "| Sin emparejar en INE:", nrow(sin_match_ine), "\n")
stopifnot(nrow(cruce_final) == 343L, sum(!is.na(cruce_final$nbi_2024)) == 343L, nrow(sin_match_ine) == 0L)

# 5. Unir empleo CPV-2024 (si CARACTERISTICAS_ECONOMICAS.xlsx está disponible), capa satelital y capa OSM
df_base <- mun_sf |>
  left_join(nbi_all |> select(-mun_norm_raw), by = c("dep_norm", "prov_norm", "mun_norm"))

ruta_econ <- "data/raw/ine/CARACTERISTICAS_ECONOMICAS.xlsx"
if (file.exists(ruta_econ) && file.info(ruta_econ)$size > 5e7) {
  h3_econ <- read_excel(ruta_econ, sheet = "3", col_names = FALSE)
  emp_343 <- h3_econ |>
    filter(as.character(...3) == "Municipio/TIOC") |>
    filter(as.character(...6) == as.character(...7)) |>
    transmute(
      dep_norm     = norm_txt(...4),
      prov_norm    = norm_txt(...5),
      mun_norm_raw = norm_txt(...6),
      mun_norm     = case_when(
        dep_norm == "cochabamba" & prov_norm == "mizque" & mun_norm_raw == "tiocaraqaypampa" ~ "tioc raqaypampa",
        TRUE ~ mun_norm_raw
      ),
      er_2012      = suppressWarnings(as.numeric(...35)) / 100,  # Tasa de ocupación 2012 [0,1]
      tbp_2024     = suppressWarnings(as.numeric(...38)) / 100,  # Tasa bruta de participación 2024 [0,1]
      tgp_2024     = suppressWarnings(as.numeric(...41)) / 100,  # Tasa global de participación 2024 [0,1]
      ice_2024     = suppressWarnings(as.numeric(...47)),        # Índice de carga económica 2024
      er_2024      = suppressWarnings(as.numeric(...50)) / 100   # Tasa de ocupación 2024 (er) [0,1]
    ) |>
    select(-mun_norm_raw)
  df_base <- df_base |> left_join(emp_343, by = c("dep_norm", "prov_norm", "mun_norm"))
  cat("\n5. Empleo CPV-2024 unido (Hoja '3' CARACTERISTICAS_ECONOMICAS.xlsx):",
      sum(!is.na(df_base$er_2024)), "/ 343 municipios con er_2024 válido.\n")
} else {
  cat("\nAVISO: data/raw/ine/CARACTERISTICAS_ECONOMICAS.xlsx no encontrado; empleo pendiente.\n")
}

if (file.exists("data/interim/satelital_343.csv")) {
  sat <- read_csv("data/interim/satelital_343.csv", col_types = cols(cod_mun = col_character()), show_col_types = FALSE)
  df_base <- df_base |> left_join(sat, by = "cod_mun")
  cat("\n5A. Capa satelital unida:", nrow(sat), "filas | Fuente:", paste(unique(sat$fuente_satelital), collapse = ", "), "\n")
} else {
  cat("\nAVISO: data/interim/satelital_343.csv aún no existe.\n")
}

if (file.exists("data/interim/osm_343.csv")) {
  osm <- read_csv("data/interim/osm_343.csv", col_types = cols(cod_mun = col_character()), show_col_types = FALSE)
  df_base <- df_base |> left_join(osm, by = "cod_mun")
  cat("5B. Capa OSM unida:", nrow(osm), "filas.\n")
} else {
  cat("AVISO: data/interim/osm_343.csv aún no existe.\n")
}

df_base <- df_base |> arrange(cod_mun)
stopifnot(nrow(df_base) == 343L, n_distinct(df_base$cod_mun) == 343L)

saveRDS(df_base, "data/interim/bolivia_343_integrado.rds")
write_csv(st_drop_geometry(df_base), "data/interim/bolivia_343_integrado.csv")
cat("\nDatasets maestros guardados:\n")
cat("  - data/interim/bolivia_343_integrado.rds (", file.info("data/interim/bolivia_343_integrado.rds")$size, "bytes )\n")
cat("  - data/interim/bolivia_343_integrado.csv (", file.info("data/interim/bolivia_343_integrado.csv")$size, "bytes )\n")

cat("\n=== 6. TABLA DE COMPLETITUD Y RANGOS (343 MUNICIPIOS) ===\n")
num_df <- st_drop_geometry(df_base) |> select(where(is.numeric))
resumen_cal <- tibble::tibble(
  variable = names(num_df),
  n_obs    = sapply(num_df, function(x) sum(!is.na(x))),
  n_na     = sapply(num_df, function(x) sum(is.na(x))),
  n_cero   = sapply(num_df, function(x) sum(x == 0, na.rm = TRUE)),
  min      = round(sapply(num_df, function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)), 4),
  mediana  = round(sapply(num_df, function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)), 4),
  media    = round(sapply(num_df, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), 4),
  max      = round(sapply(num_df, function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)), 4)
)
print(as.data.frame(resumen_cal))

cat("\n======================================================================\n")
cat("FIN INTEGRACIÓN FASE 1B:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
