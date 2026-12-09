# ==============================================================================
# FASE 3 (CAPÍTULOS 9 Y 10): PCA (MATRIZ R) Y CLUSTERING COMPARATIVO
# (HOPKINS, K-MEANS, PAM / K-MEDOIDS Y JERÁRQUICO WARD.D2) — 343 MUNICIPIOS
# Regla estricta: ninguna variable nbi_* ni comp_* entra al ajuste; se usan solo
# para perfilamiento externo de política pública.
# Salidas:
#   - outputs/tables/fase3_pca_varianza.csv
#   - outputs/tables/fase3_pca_cargas.csv
#   - outputs/tables/fase3_clustering_metricas.csv
#   - outputs/tables/fase3_perfil_clusters.csv
#   - data/processed/bolivia_343_con_clusters.rds
#   - paper/figures/fig04_pca_scree_biplot.png (4.3 in, 300 dpi)
#   - paper/figures/fig05_clustering_validacion.png (4.3 in, 300 dpi)
#   - paper/figures/fig06_mapa_tipologias_bolivia.png (4.3 in, 300 dpi)
#   - outputs/logs/fase3_pca_clustering.txt
# ==============================================================================
set.seed(2026)
options(width = 160, scipen = 999, tibble.width = Inf, repos = c(CRAN = "https://cloud.r-project.org"))

# Asegurar disponibilidad de paquetes de adecuación PCA y clustering
for (pkg_req in c("psych", "cluster", "factoextra", "mclust")) {
  if (!requireNamespace(pkg_req, quietly = TRUE)) {
    install.packages(pkg_req, dependencies = TRUE, quiet = TRUE)
  }
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(tibble)
  library(sf)
  library(cluster)
  library(ggplot2)
  library(patchwork)
  library(scales)
})

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
dir.create("paper/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase3_pca_clustering.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 3 — PCA (CAP. 9) Y CLUSTERING TERRITORIAL (CAP. 10)\n")
cat("Ejecución:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| Semilla: 2026\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARGA Y MATRIZ DE TRABAJO (OPCIÓN A: 14 PREDICTORES NO REDUNDANTES)
# ------------------------------------------------------------------------------
stopifnot(file.exists("data/processed/bolivia_343_maestro.rds"))
df_sf <- readRDS("data/processed/bolivia_343_maestro.rds")
df_tab <- st_drop_geometry(df_sf)
stopifnot(nrow(df_sf) == 343L)

vars_14 <- c(
  "log_viirs", "delta_viirs_12_24", "log_auo", "ndvi_2024", "mndwi_2024",
  "icl_adj", "log_dens_vial", "log_dt", "log_edi_x_10k", "log_edu_x_10k",
  "log_serv_x_10k", "log_ds", "er", "log_dens_pob"
)

stopifnot(
  length(vars_14) == 14L,
  all(vars_14 %in% names(df_tab)),
  !any(grepl("nbi|comp_|nbs_|umbral_|pobre_", vars_14, ignore.case = TRUE))
)

X_raw <- as.matrix(df_tab[, vars_14])
stopifnot(sum(!is.finite(X_raw)) == 0L)
X_z <- scale(X_raw, center = TRUE, scale = TRUE)
rownames(X_z) <- df_tab$cod_mun

cat("=== 1. AUDITORÍA DE MATRIZ DE ENTRADA (OPCIÓN A: 14 PREDICTORES) ===\n")
cat("Municipios (n):", nrow(X_z), "| Predictores (p):", ncol(X_z), "\n")
cat("Variables seleccionadas:\n  ", paste(vars_14, collapse = ", "), "\n", sep = "")
cat("Control antifuga (0 variables nbi_*, comp_*, nbs_*, umbral_*, pobre_*): VERIFICADO OK.\n")
cat("Valores no finitos / NA en X_z:", sum(!is.finite(X_z)), "\n\n")

# ------------------------------------------------------------------------------
# 2. ANÁLISIS DE COMPONENTES PRINCIPALES — PCA SOBRE MATRIZ R (CAPÍTULO 9)
# ------------------------------------------------------------------------------
cat("=== 2. PCA SOBRE MATRIZ DE CORRELACIONES R (CAPÍTULO 9) ===\n")
R_mat <- cor(X_z)
kmo_res  <- psych::KMO(R_mat)
bart_res <- psych::cortest.bartlett(R_mat, n = nrow(X_z))

cat(sprintf("Adecuación muestral KMO global (MSA): %.4f\n", kmo_res$MSA))
cat("MSA individual por predictor:\n")
print(round(sort(kmo_res$MSAi), 4))
cat(sprintf("\nTest de Esfericidad de Bartlett: chi2 = %.4f | df = %d | p-value = %.6e\n",
            bart_res$chisq, bart_res$df, bart_res$p.value))

pca_fit <- prcomp(X_raw, center = TRUE, scale. = TRUE)

# Orientar signos para lectura económica directa:
# PC1 positivo = mayor urbanización / luminosidad nocturna (log_viirs > 0)
if (cor(pca_fit$x[, 1], df_tab$log_viirs) < 0) {
  pca_fit$rotation[, 1] <- -pca_fit$rotation[, 1]
  pca_fit$x[, 1]        <- -pca_fit$x[, 1]
}
# PC2 positivo = mayor cobertura vegetal / gradiente amazónico-llanos (ndvi_2024 > 0)
if (cor(pca_fit$x[, 2], df_tab$ndvi_2024) < 0) {
  pca_fit$rotation[, 2] <- -pca_fit$rotation[, 2]
  pca_fit$x[, 2]        <- -pca_fit$x[, 2]
}

eig_vals <- pca_fit$sdev^2
prop_var <- eig_vals / sum(eig_vals)
cum_var  <- cumsum(prop_var)
k_kaiser <- sum(eig_vals > 1)
k_75     <- which(cum_var >= 0.75)[1]

tab_pca_var <- tibble(
  componente      = paste0("PC", seq_along(eig_vals)),
  autovalor       = round(eig_vals, 4),
  desv_est        = round(pca_fit$sdev, 4),
  prop_varianza   = round(prop_var, 4),
  pct_varianza    = round(100 * prop_var, 2),
  pct_acumulado   = round(100 * cum_var, 2),
  cumple_kaiser   = eig_vals > 1
)
write_csv(tab_pca_var, "outputs/tables/fase3_pca_varianza.csv")

cat("\n--- 2.1 Autovalores y varianza explicada ---\n")
print(as.data.frame(tab_pca_var))
cat(sprintf("Componentes con autovalor > 1 (Regla de Kaiser): %d componentes (acumulan %.2f%% de varianza).\n",
            k_kaiser, 100 * cum_var[k_kaiser]))
cat(sprintf("Componentes requeridos para umbral >= 75%% de varianza: %d componentes (acumulan %.2f%%).\n",
            k_75, 100 * cum_var[k_75]))

cargas_mat <- round(pca_fit$rotation, 4)
corr_var_pc <- round(sweep(pca_fit$rotation[, 1:5], 2, pca_fit$sdev[1:5], "*"), 4)
colnames(corr_var_pc) <- paste0("corr_", colnames(corr_var_pc))

tab_pca_cargas <- as_tibble(cargas_mat, rownames = "variable") |>
  mutate(kmo_msai = round(as.numeric(kmo_res$MSAi[variable]), 4), .after = variable) |>
  bind_cols(as_tibble(corr_var_pc))
write_csv(tab_pca_cargas, "outputs/tables/fase3_pca_cargas.csv")

cat("\n--- 2.2 Vectores propios (cargas) y correlaciones variable-componente (PC1 a PC5) ---\n")
print(as.data.frame(tab_pca_cargas |> select(variable, kmo_msai, PC1, PC2, PC3, PC4, PC5, corr_PC1, corr_PC2, corr_PC3, corr_PC4)))

# ------------------------------------------------------------------------------
# 3. CLUSTERING COMPARATIVO: HOPKINS, K-MEANS, PAM Y WARD.D2 (CAPÍTULO 10)
# ------------------------------------------------------------------------------
cat("\n=== 3. TENDENCIA Y COMPARACIÓN DE ALGORITMOS DE AGRUPAMIENTO (CAPÍTULO 10) ===\n")

set.seed(2026)
m_hop <- floor(0.20 * nrow(X_z)) # m = 68 puntos de prueba (~20% de n=343)
hop_res <- factoextra::get_clust_tendency(X_z, n = m_hop, graph = FALSE, seed = 2026)
cat(sprintf("Estadístico de Hopkins (factoextra v%s, m = %d): H = %.4f\n",
            as.character(packageVersion("factoextra")), m_hop, hop_res$hopkins_stat))
cat("  (En factoextra >= 1.0.7, H cercano a 1 indica fuerte estructura no uniforme / alta tendencia al agrupamiento; H = 0.50 equivale a aleatoriedad espacial uniforme).\n")

d_euc <- dist(X_z, method = "euclidean")
tss_tot <- sum(scale(X_z, center = TRUE, scale = FALSE)^2)

# Árboles jerárquicos y correlación cofenética
hc_ward <- hclust(d_euc, method = "ward.D2")
hc_avg  <- hclust(d_euc, method = "average")
hc_comp <- hclust(d_euc, method = "complete")
coph_ward <- cor(d_euc, cophenetic(hc_ward))
coph_avg  <- cor(d_euc, cophenetic(hc_avg))
coph_comp <- cor(d_euc, cophenetic(hc_comp))

cat(sprintf("Correlación cofenética jerárquica: Ward.D2 = %.4f | Complete = %.4f | Average = %.4f\n",
            coph_ward, coph_comp, coph_avg))

calc_wss_euc <- function(mat, cl) {
  sum(sapply(split(seq_len(nrow(mat)), cl), function(idx) {
    sub <- mat[idx, , drop = FALSE]
    sum(sweep(sub, 2, colMeans(sub), "-")^2)
  }))
}

k_grid <- 2:6
lista_met <- list()
modelos_pam <- list()
modelos_km  <- list()
modelos_wd  <- list()

for (k in k_grid) {
  # 1) K-means (nstart = 50)
  set.seed(2026)
  km_fit <- kmeans(X_z, centers = k, nstart = 50, iter.max = 150)
  modelos_km[[as.character(k)]] <- km_fit
  sil_km <- cluster::silhouette(km_fit$cluster, d_euc)
  wss_km <- calc_wss_euc(X_z, km_fit$cluster)
  tab_sz_km <- table(km_fit$cluster)

  # 2) PAM / k-medoids (robusto a outliers metropolitanos)
  set.seed(2026)
  pam_fit <- cluster::pam(X_z, k = k, metric = "euclidean", stand = FALSE)
  modelos_pam[[as.character(k)]] <- pam_fit
  sil_pam <- cluster::silhouette(pam_fit$clustering, d_euc)
  wss_pam <- calc_wss_euc(X_z, pam_fit$clustering)
  tab_sz_pam <- table(pam_fit$clustering)

  # 3) Jerárquico Ward.D2
  cl_wd <- cutree(hc_ward, k = k)
  modelos_wd[[as.character(k)]] <- cl_wd
  sil_wd <- cluster::silhouette(cl_wd, d_euc)
  wss_wd <- calc_wss_euc(X_z, cl_wd)
  tab_sz_wd <- table(cl_wd)

  lista_met[[length(lista_met) + 1]] <- bind_rows(
    tibble(
      algoritmo = "K-means", K = k,
      wss = round(wss_km, 2), bss = round(tss_tot - wss_km, 2),
      r2_bss_tss = round(1 - wss_km / tss_tot, 4),
      silueta_media = round(mean(sil_km[, 3]), 4),
      silueta_min_cl = round(min(tapply(sil_km[, 3], km_fit$cluster, mean)), 4),
      pct_sil_neg = round(100 * mean(sil_km[, 3] < 0), 2),
      n_min = as.integer(min(tab_sz_km)), n_max = as.integer(max(tab_sz_km)),
      coph_corr = NA_real_
    ),
    tibble(
      algoritmo = "PAM (k-medoids)", K = k,
      wss = round(wss_pam, 2), bss = round(tss_tot - wss_pam, 2),
      r2_bss_tss = round(1 - wss_pam / tss_tot, 4),
      silueta_media = round(mean(sil_pam[, 3]), 4),
      silueta_min_cl = round(min(tapply(sil_pam[, 3], pam_fit$clustering, mean)), 4),
      pct_sil_neg = round(100 * mean(sil_pam[, 3] < 0), 2),
      n_min = as.integer(min(tab_sz_pam)), n_max = as.integer(max(tab_sz_pam)),
      coph_corr = NA_real_
    ),
    tibble(
      algoritmo = "Ward.D2", K = k,
      wss = round(wss_wd, 2), bss = round(tss_tot - wss_wd, 2),
      r2_bss_tss = round(1 - wss_wd / tss_tot, 4),
      silueta_media = round(mean(sil_wd[, 3]), 4),
      silueta_min_cl = round(min(tapply(sil_wd[, 3], cl_wd, mean)), 4),
      pct_sil_neg = round(100 * mean(sil_wd[, 3] < 0), 2),
      n_min = as.integer(min(tab_sz_wd)), n_max = as.integer(max(tab_sz_wd)),
      coph_corr = round(coph_ward, 4)
    )
  )
}

tab_clust_met <- bind_rows(lista_met)
write_csv(tab_clust_met, "outputs/tables/fase3_clustering_metricas.csv")

cat("\n--- 3.1 Tabla comparativa de validación interna (K = 2..6) ---\n")
print(as.data.frame(tab_clust_met))

# Comparación de concordancia (ARI) entre algoritmos para K = 3 y K = 4
ari_3_pam_km <- mclust::adjustedRandIndex(modelos_pam[["3"]]$clustering, modelos_km[["3"]]$cluster)
ari_3_pam_wd <- mclust::adjustedRandIndex(modelos_pam[["3"]]$clustering, modelos_wd[["3"]])
ari_4_pam_km <- mclust::adjustedRandIndex(modelos_pam[["4"]]$clustering, modelos_km[["4"]]$cluster)
ari_4_pam_wd <- mclust::adjustedRandIndex(modelos_pam[["4"]]$clustering, modelos_wd[["4"]])
cat(sprintf("\nÍndice de Rand Ajustado (ARI) K=3: PAM vs K-means = %.4f | PAM vs Ward.D2 = %.4f\n",
            ari_3_pam_km, ari_3_pam_wd))
cat(sprintf("Índice de Rand Ajustado (ARI) K=4: PAM vs K-means = %.4f | PAM vs Ward.D2 = %.4f\n",
            ari_4_pam_km, ari_4_pam_wd))

# Diagnóstico de K=2..6 en PAM para selección transparente:
# K=2 captura únicamente la dicotomía primaria urbano-extremo vs resto (o viceversa),
# insuficiente para tipologías territoriales de política pública en Bolivia (Altiplano/Valles/Llanos + eje metropolitano).
# Evaluamos entre K >= 3 en PAM cuál maximiza silueta manteniendo ganancia sustancial de R2 (codo) y tamaños balanceados (n_min >= 15).
cand_pam <- tab_clust_met |>
  filter(algoritmo == "PAM (k-medoids)", K >= 3, n_min >= 12)

# Si K=4 tiene R2 claramente mayor que K=3 (salto >= 0.05) y silueta competitiva (dentro de 0.03 de K=3 o superior),
# permite distinguir 4 regímenes territoriales; de lo contrario seleccionamos el máximo de silueta en K >= 3.
sil_p3 <- tab_clust_met$silueta_media[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == 3]
sil_p4 <- tab_clust_met$silueta_media[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == 4]
r2_p3  <- tab_clust_met$r2_bss_tss[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == 3]
r2_p4  <- tab_clust_met$r2_bss_tss[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == 4]
nmin_p4 <- tab_clust_met$n_min[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == 4]

if (nmin_p4 >= 15 && (sil_p4 >= sil_p3 - 0.025) && ((r2_p4 - r2_p3) >= 0.055)) {
  k_opt <- 4L
} else {
  k_opt <- cand_pam |> arrange(desc(silueta_media)) |> slice(1) |> pull(K)
}

pam_opt <- modelos_pam[[as.character(k_opt)]]
km_opt  <- modelos_km[[as.character(k_opt)]]
wd_opt  <- modelos_wd[[as.character(k_opt)]]

cat(sprintf("\n--- 3.2 Decisión metodológica de agrupamiento: PAM con K = %d ---\n", k_opt))
cat("Justificación técnica:\n")
cat("  1) Robustez ante anomalías: En Fase 2 se identificaron 40 municipios atípicos por consenso MCD+BACON\n")
cat("     (núcleos metropolitanos con distancias cuadráticas D^2 > 1,000). Mientras K-means minimiza distancias\n")
cat("     cuadráticas a centroides muestrales (sensibles a apalancamiento extremo), PAM utiliza medoides reales\n")
cat("     observados (municipios prototipo verificables) y norma L2 no cuadrática.\n")
cat(sprintf("  2) Selección de K = %d: K = 2 reduce el país a una partición binaria gruesa; en K >= 3, PAM con K = %d\n", k_opt, k_opt))
cat(sprintf("     alcanza R^2 (BSS/TSS) = %.4f y Silueta media = %.4f (frente a K-means Sil = %.4f y Ward.D2 Sil = %.4f),\n",
            tab_clust_met$r2_bss_tss[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == k_opt],
            tab_clust_met$silueta_media[tab_clust_met$algoritmo == "PAM (k-medoids)" & tab_clust_met$K == k_opt],
            tab_clust_met$silueta_media[tab_clust_met$algoritmo == "K-means" & tab_clust_met$K == k_opt],
            tab_clust_met$silueta_media[tab_clust_met$algoritmo == "Ward.D2" & tab_clust_met$K == k_opt]))
cat("     evitando clústeres residuales diminutos y ofreciendo medoides municipales interpretables para política pública.\n")

# Reordenar etiquetas de clúster de menor a mayor mediana de NBI 2024 (1 = menor pobreza estructural -> K = mayor pobreza)
raw_cl <- pam_opt$clustering
ord_cl <- tibble(cl_orig = raw_cl, nbi = df_tab$nbi_2024) |>
  group_by(cl_orig) |>
  summarise(med_nbi = median(nbi), .groups = "drop") |>
  arrange(med_nbi) |>
  mutate(cl_nuevo = row_number())

map_cl <- setNames(ord_cl$cl_nuevo, ord_cl$cl_orig)
cl_final <- as.integer(map_cl[as.character(raw_cl)])
sil_opt_vec <- as.numeric(cluster::silhouette(cl_final, d_euc)[, 3])

# Identificar municipio medoide real de cada clúster reordenado
medoid_idx_orig <- pam_opt$id.med
medoid_tbl <- tibble(
  cl_orig = seq_len(k_opt),
  cluster = as.integer(map_cl[as.character(seq_len(k_opt))]),
  cod_medoide = df_tab$cod_mun[medoid_idx_orig],
  mun_medoide = paste0(df_tab$nombre_mun[medoid_idx_orig], " (", df_tab$nombre_dep[medoid_idx_orig], ")")
) |> arrange(cluster)

cat("\nMunicipios medoide (prototipos reales PAM) por clúster ordenado (1 = menor NBI -> ", k_opt, " = mayor NBI):\n", sep = "")
print(as.data.frame(medoid_tbl))

# ------------------------------------------------------------------------------
# 4. PERFILAMIENTO EXTERNO DE POLÍTICA PÚBLICA (FUERA DE AJUSTE)
# ------------------------------------------------------------------------------
cat("\n=== 4. PERFILAMIENTO DE POLÍTICA PÚBLICA POR CLÚSTER (VARIABLES EXTERNAS NBI Y COMPONENTES) ===\n")

df_out <- df_sf |>
  mutate(
    PC1 = as.numeric(pca_fit$x[, 1]),
    PC2 = as.numeric(pca_fit$x[, 2]),
    PC3 = as.numeric(pca_fit$x[, 3]),
    PC4 = as.numeric(pca_fit$x[, 4]),
    PC5 = as.numeric(pca_fit$x[, 5]),
    cluster_pam = factor(cl_final, levels = seq_len(k_opt)),
    cluster_kmeans = as.integer(km_opt$cluster),
    cluster_ward = as.integer(wd_opt),
    sil_pam = sil_opt_vec
  )

# Etiquetas cortas descriptivas basadas en los perfiles reales observados
perfil_base <- df_out |>
  st_drop_geometry() |>
  group_by(cluster_pam) |>
  summarise(
    n_municipios      = n(),
    pct_municipios    = round(100 * n() / 343, 2),
    pob_2024_total    = sum(pop),
    pct_pob_2024      = round(100 * sum(pop) / sum(df_tab$pop), 2),
    n_altiplano       = sum(macroregion == "Altiplano"),
    n_valles          = sum(macroregion == "Valles"),
    n_llanos          = sum(macroregion == "Llanos"),
    n_outliers_bacon  = sum(es_outlier_bacon),
    silueta_media     = round(mean(sil_pam), 4),
    PC1_media         = round(mean(PC1), 3),
    PC2_media         = round(mean(PC2), 3),
    nbi_2024_media    = round(mean(nbi_2024), 4),
    nbi_2024_mediana  = round(median(nbi_2024), 4),
    nbi_2012_media    = round(mean(nbi_2012), 4),
    nbi_2012_mediana  = round(median(nbi_2012), 4),
    delta_nbi_media   = round(mean(delta_nbi_12_24), 4),
    delta_nbi_mediana = round(median(delta_nbi_12_24), 4),
    comp_mat_viv_med  = round(mean(comp_mat_viv), 4),
    comp_mat_viv_p50  = round(median(comp_mat_viv), 4),
    comp_esp_viv_med  = round(mean(comp_esp_viv), 4),
    comp_esp_viv_p50  = round(median(comp_esp_viv), 4),
    comp_agua_san_med = round(mean(comp_agua_san), 4),
    comp_agua_san_p50 = round(median(comp_agua_san), 4),
    comp_energia_med  = round(mean(comp_energia), 4),
    comp_energia_p50  = round(median(comp_energia), 4),
    comp_educ_med     = round(mean(comp_educ), 4),
    comp_educ_p50     = round(median(comp_educ), 4),
    comp_salud_med    = round(mean(comp_salud), 4),
    comp_salud_p50    = round(median(comp_salud), 4),
    viirs_2024_mediana = round(median(viirs_avg_2024), 4),
    er_2024_media     = round(mean(er), 4),
    .groups = "drop"
  ) |>
  mutate(cluster = as.integer(as.character(cluster_pam))) |>
  left_join(medoid_tbl |> select(cluster, cod_medoide, mun_medoide), by = "cluster") |>
  relocate(cluster, cod_medoide, mun_medoide, .before = cluster_pam) |>
  select(-cluster_pam)

write_csv(perfil_base, "outputs/tables/fase3_perfil_clusters.csv")

cat("\n--- 4.1 Resumen general y distribución macroregional por clúster ---\n")
print(as.data.frame(
  perfil_base |>
    select(cluster, mun_medoide, n_municipios, pct_municipios, pct_pob_2024,
           n_altiplano, n_valles, n_llanos, n_outliers_bacon, silueta_media, PC1_media, PC2_media)
))

cat("\n--- 4.2 Perfil externo de pobreza NBI (2012, 2024 y cambio intercensal) ---\n")
print(as.data.frame(
  perfil_base |>
    select(cluster, n_municipios, nbi_2024_media, nbi_2024_mediana,
           nbi_2012_media, nbi_2012_mediana, delta_nbi_media, delta_nbi_mediana,
           viirs_2024_mediana, er_2024_media)
))

cat("\n--- 4.3 Perfil externo por los 6 componentes censales de carencia NBI 2024 (medias y medianas) ---\n")
print(as.data.frame(
  perfil_base |>
    select(cluster, comp_mat_viv_med, comp_mat_viv_p50, comp_esp_viv_med, comp_esp_viv_p50,
           comp_agua_san_med, comp_agua_san_p50, comp_energia_med, comp_energia_p50,
           comp_educ_med, comp_educ_p50, comp_salud_med, comp_salud_p50)
))

# Prueba externa no paramétrica Kruskal-Wallis de separación en NBI 2024 (sin haber usado NBI en el clustering)
kw_nbi <- kruskal.test(nbi_2024 ~ cluster_pam, data = st_drop_geometry(df_out))
cat(sprintf("\nValidación externa Kruskal-Wallis (nbi_2024 ~ cluster_pam): chi2 = %.4f | df = %d | p-value = %.6e\n",
            as.numeric(kw_nbi$statistic), as.integer(kw_nbi$parameter), kw_nbi$p.value))

etiquetas_cl <- paste0("C", perfil_base$cluster, " (NBI med=", sprintf("%.1f%%", 100 * perfil_base$nbi_2024_mediana),
                       ", n=", perfil_base$n_municipios, ")")
names(etiquetas_cl) <- as.character(perfil_base$cluster)
df_out$cluster_etiqueta <- factor(etiquetas_cl[as.character(df_out$cluster_pam)], levels = unname(etiquetas_cl))

saveRDS(df_out, "data/processed/bolivia_343_con_clusters.rds")
cat("Dataset enriquecido guardado -> data/processed/bolivia_343_con_clusters.rds (",
    nrow(df_out), "filas x", ncol(df_out), "columnas).\n\n")

# ------------------------------------------------------------------------------
# 5. FIGURAS DE FASE 3 PARA EL ARTÍCULO REDES (4.3 in = 11 cm, 300 dpi)
# ------------------------------------------------------------------------------
tema_redes <- theme_minimal(base_size = 7.6) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.25),
    plot.title = element_text(face = "bold", size = 8.0, margin = margin(b = 3)),
    axis.title = element_text(size = 7.2),
    axis.text = element_text(size = 6.6),
    legend.title = element_text(size = 6.8, face = "bold"),
    legend.text = element_text(size = 6.5)
  )

# Figura 4: PCA Scree plot + Biplot limpio (PC1 vs PC2)
df_scree <- tab_pca_var |>
  slice(1:8) |>
  mutate(num = row_number())

p4a <- ggplot(df_scree, aes(x = num, y = autovalor)) +
  geom_col(fill = ifelse(df_scree$cumple_kaiser, "#1B4F72", "grey70"), width = 0.62) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#B03A2E", linewidth = 0.45) +
  geom_line(aes(y = pct_acumulado / 20), color = "#D35400", linewidth = 0.5) +
  geom_point(aes(y = pct_acumulado / 20), color = "#D35400", size = 1.1) +
  scale_x_continuous(breaks = 1:8, labels = paste0("PC", 1:8)) +
  scale_y_continuous(
    name = "Autovalor (lambda)",
    sec.axis = sec_axis(~ . * 20, name = "Var. acumulada (%)")
  ) +
  labs(title = "A. Sedimentación (Kaiser y acum.)") +
  tema_redes +
  theme(
    axis.title.x = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 6.1),
    axis.title.y.right = element_text(color = "#D35400", size = 6.8)
  )

etiq_biplot <- c(
  "log_viirs" = "VIIRS", "delta_viirs_12_24" = "dVIIRS", "log_auo" = "AUO",
  "ndvi_2024" = "NDVI", "mndwi_2024" = "MNDWI", "icl_adj" = "ICL",
  "log_dens_vial" = "D.vial", "log_dt" = "dt", "log_edi_x_10k" = "Edi/10k",
  "log_edu_x_10k" = "Edu/10k", "log_serv_x_10k" = "Serv/10k", "log_ds" = "ds",
  "er" = "er", "log_dens_pob" = "D.pob"
)
escala_flecha <- 6.2
df_load <- as_tibble(pca_fit$rotation[, 1:2], rownames = "var") |>
  mutate(
    lbl = etiq_biplot[var],
    xend = PC1 * escala_flecha,
    yend = PC2 * escala_flecha,
    xlbl = PC1 * (escala_flecha + 0.85),
    ylbl = PC2 * (escala_flecha + 0.70)
  )

df_scores <- st_drop_geometry(df_out)
p4b <- ggplot() +
  geom_hline(yintercept = 0, color = "grey80", linewidth = 0.25) +
  geom_vline(xintercept = 0, color = "grey80", linewidth = 0.25) +
  geom_point(data = df_scores, aes(x = PC1, y = PC2, color = macroregion),
             size = 0.65, alpha = 0.45) +
  geom_segment(data = df_load, aes(x = 0, y = 0, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.10, "cm")), color = "#1C2833", linewidth = 0.35) +
  geom_text(data = df_load, aes(x = xlbl, y = ylbl, label = lbl),
            size = 1.95, fontface = "bold", color = "#1C2833") +
  scale_color_manual(values = c("Altiplano" = "#5D6D7E", "Valles" = "#D4AC0D", "Llanos" = "#2E86C1")) +
  labs(
    title = "B. Biplot PC1 vs. PC2",
    x = sprintf("PC1 (%.1f%%)", tab_pca_var$pct_varianza[1]),
    y = sprintf("PC2 (%.1f%%)", tab_pca_var$pct_varianza[2])
  ) +
  tema_redes +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.margin = margin(t = -4),
    legend.key.size = unit(0.25, "cm")
  )

fig04 <- p4a + p4b + plot_layout(widths = c(0.92, 1.08))
ggsave("paper/figures/fig04_pca_scree_biplot.png", fig04,
       width = 4.3, height = 2.95, dpi = 300, bg = "white")

# Figura 5: Validación de clustering (Codo WSS / R2 y Silueta K-means vs PAM vs Ward.D2)
p5a <- ggplot(tab_clust_met, aes(x = K, y = wss, color = algoritmo, shape = algoritmo)) +
  geom_vline(xintercept = k_opt, linetype = "dashed", color = "grey45", linewidth = 0.4) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.6) +
  scale_x_continuous(breaks = k_grid) +
  scale_color_manual(values = c("PAM (k-medoids)" = "#1B4F72", "K-means" = "#D35400", "Ward.D2" = "#7D6608")) +
  labs(title = "A. Codo intra-clúster (WSS)", x = "Número de clústeres (K)", y = "WSS euclidiano") +
  tema_redes

p5b <- ggplot(tab_clust_met, aes(x = K, y = silueta_media, color = algoritmo, shape = algoritmo)) +
  geom_vline(xintercept = k_opt, linetype = "dashed", color = "grey45", linewidth = 0.4) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.6) +
  scale_x_continuous(breaks = k_grid) +
  scale_color_manual(values = c("PAM (k-medoids)" = "#1B4F72", "K-means" = "#D35400", "Ward.D2" = "#7D6608")) +
  labs(title = "B. Ancho medio de silueta", x = "Número de clústeres (K)", y = "Silueta promedio") +
  tema_redes

fig05 <- (p5a + p5b) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.title = element_blank(), legend.margin = margin(t = -3))
ggsave("paper/figures/fig05_clustering_validacion.png", fig05,
       width = 4.3, height = 2.85, dpi = 300, bg = "white")

# Figura 6: Mapa coroplético de tipologías municipales de Bolivia
pal_cl <- c("#1B4F72", "#2E86C1", "#E67E22", "#922B21", "#6C3483", "#117864")[seq_len(k_opt)]
names(pal_cl) <- levels(df_out$cluster_etiqueta)

dep_bordes <- df_out |>
  group_by(idep) |>
  summarise(geometry = st_union(geometry), .groups = "drop")

fig06 <- ggplot() +
  geom_sf(data = df_out, aes(fill = cluster_etiqueta), color = "white", linewidth = 0.06) +
  geom_sf(data = dep_bordes, fill = NA, color = "grey20", linewidth = 0.25) +
  scale_fill_manual(values = pal_cl, name = sprintf("Tipología PAM (K = %d)", k_opt)) +
  theme_void(base_size = 7.5) +
  theme(
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.title = element_text(face = "bold", size = 7.3),
    legend.text = element_text(size = 6.7),
    legend.key.height = unit(0.30, "cm"),
    legend.key.width = unit(0.40, "cm"),
    plot.margin = margin(2, 2, 4, 2)
  ) +
  guides(fill = guide_legend(ncol = 2))

ggsave("paper/figures/fig06_mapa_tipologias_bolivia.png", fig06,
       width = 4.3, height = 4.55, dpi = 300, bg = "white")

cat("Figuras de Fase 3 exportadas (4.3 in = 11 cm, 300 dpi):\n")
cat("  - paper/figures/fig04_pca_scree_biplot.png\n")
cat("  - paper/figures/fig05_clustering_validacion.png\n")
cat("  - paper/figures/fig06_mapa_tipologias_bolivia.png\n")
cat("======================================================================\n")
cat("FIN FASE 3 (PCA Y CLUSTERING):", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
