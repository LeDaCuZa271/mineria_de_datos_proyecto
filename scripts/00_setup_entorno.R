# ==============================================================================
# FASE 0: VERIFICACIÓN DE ENTORNO, PAQUETES Y CONECTIVIDAD
# Proyecto: Pobreza NBI y Datos Geoespaciales en Bolivia (343 municipios)
# ==============================================================================

cat("=== 1. INFORMACIÓN DE SISTEMA Y R ===\n")
cat("R:", R.version.string, "\n")
cat("OS:", Sys.info()[["sysname"]], Sys.info()[["release"]], "\n")
cat("Directorio:", getwd(), "\n\n")

# Configurar espejo CRAN si se ejecuta desde Rscript no interactivo
repos_actual <- getOption("repos")
if (is.null(repos_actual) || identical(unname(repos_actual["CRAN"]), "@CRAN@") || is.na(repos_actual["CRAN"])) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

# Lista maestra de paquetes requeridos (Fases 1 a 5)
paquetes_requeridos <- c(
  # Núcleo y manipulación
  "dplyr", "tidyr", "readr", "stringr", "forcats", "ggplot2", "purrr", "tibble",
  "data.table", "janitor", "readxl", "here", "fs", "scales",
  # Web / APIs / STAC
  "httr2", "jsonlite", "curl", "rstac",
  # Espacial y econometría espacial
  "sf", "terra", "exactextractr", "spdep", "spatialreg",
  # Calidad, faltantes y anomalías (Temas 4 y 5)
  "mice", "naniar", "VIM", "robustbase", "wbacon", "outliers",
  # Ingeniería, muestreo, selección y diagnósticos (Temas 7, 8 y paper)
  "recipes", "rsample", "glmnet", "Boruta", "randomForest", "car", "lmtest",
  "tseries", "sandwich",
  # PCA y Clustering (Temas 9 y 10)
  "factoextra", "cluster", "mclust",
  # Visualización, dashboard y artículo (Tema 6 y paper)
  "leaflet", "plotly", "DT", "patchwork", "knitr", "kableExtra",
  "modelsummary", "tinytex"
)

instalados <- rownames(installed.packages())
faltantes  <- setdiff(paquetes_requeridos, instalados)

cat("=== 2. AUDITORÍA DE PAQUETES R ===\n")
cat("Total requeridos:", length(paquetes_requeridos), "\n")
cat("Instalados:", length(paquetes_requeridos) - length(faltantes), "\n")
cat("Faltantes:", length(faltantes), "\n")
if (length(faltantes) > 0) {
  cat("Lista faltantes:", paste(faltantes, collapse = ", "), "\n")
  cat("Instalando faltantes (Depends, Imports, LinkingTo)...\n")
  install.packages(faltantes, dependencies = NA)
}

# Re-verificación post-instalación
instalados_post <- rownames(installed.packages())
aun_faltantes   <- setdiff(paquetes_requeridos, instalados_post)
cat(
  "Faltantes tras instalación:",
  ifelse(length(aun_faltantes) == 0, "NINGUNO (OK)", paste(aun_faltantes, collapse = ", ")),
  "\n\n"
)

cat("=== 3. QUARTO Y LATEX (TINYTEX) ===\n")
quarto_bin <- Sys.which("quarto")
quarto_ver <- if (nzchar(quarto_bin)) {
  tryCatch(system2(quarto_bin, "--version", stdout = TRUE, stderr = TRUE), error = function(e) "NO ENCONTRADO")
} else {
  "NO ENCONTRADO EN PATH"
}
cat("Quarto CLI:", paste(quarto_ver, collapse = " "), "\n")
cat("TinyTeX instalado:", tryCatch(tinytex::is_tinytex(), error = function(e) FALSE), "\n")
pdflatex_path <- Sys.which("pdflatex")
xelatex_path  <- Sys.which("xelatex")
cat("pdflatex:", ifelse(pdflatex_path == "", "NO (compilación PDF prevista en Overleaf)", pdflatex_path), "\n")
cat("xelatex:", ifelse(xelatex_path == "", "NO (compilación PDF prevista en Overleaf)", xelatex_path), "\n\n")

cat("=== 4. PRUEBA DE CONECTIVIDAD A FUENTES DE FASE 1 ===\n")
endpoints <- c(
  ine_cpv2024        = "https://cpv2024.ine.gob.bo/index.php/principal/descargas/",
  udape_nbi2024      = "https://www.udape.gob.bo/wp-content/uploads/2026/02/Mapa-de-Necesidades-Basicas-Insatisfechas_Censo_2024.pdf",
  ohsome_api         = "https://api.ohsome.org/v1/metadata",
  planetary_stac     = "https://planetarycomputer.microsoft.com/api/stac/v1",
  eog_viirs          = "https://eogdata.mines.edu/products/vnl/",
  worldpop           = "https://data.worldpop.org",
  github_tecnosocial = "https://api.github.com/repos/lab-tecnosocial/municipios-bolivia-2024"
)

check_url <- function(u) {
  tryCatch({
    req <- httr2::request(u) |>
      httr2::req_timeout(15) |>
      httr2::req_error(is_error = function(resp) FALSE)
    resp <- httr2::req_perform(req)
    paste0("HTTP ", httr2::resp_status(resp))
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
}

for (nm in names(endpoints)) {
  cat(sprintf("%-20s -> %s\n", nm, check_url(endpoints[[nm]])))
}

# Guardar log de sesión con ruta relativa vía here::here()
log_dir  <- here::here("outputs", "logs")
log_path <- here::here("outputs", "logs", "fase0_session_info.txt")
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
writeLines(capture.output(sessionInfo()), log_path)
cat("\nLog guardado en outputs/logs/fase0_session_info.txt\n")
