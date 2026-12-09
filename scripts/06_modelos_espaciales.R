# ==============================================================================
# FASE 3 (CAP. 8): MODELOS A/B/C, MCO ROBUSTO, ECONOMETRÍA ESPACIAL (SEM/SAR)
# Y VALIDACIÓN PREDICTIVA 10-FOLD CV ESTRATIFICADA — 343 MUNICIPIOS
# Salidas:
#   outputs/tables/fase3_modelos_comparativa.csv, fase3_coeficientes_sem.csv, fase3_cv_metricas.csv
#   data/processed/bolivia_343_final_dashboard.rds / .csv
#   paper/figures/fig07_modelo_espacial_residuos.png
#   outputs/logs/fase3_modelos_espaciales.txt
# ==============================================================================
set.seed(2026)
options(width = 170, scipen = 999, tibble.width = Inf)

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(tibble)
  library(sf); library(spdep); library(spatialreg)
  library(sandwich); library(lmtest); library(car)
  library(ggplot2); library(patchwork)
})

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
dir.create("paper/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase3_modelos_espaciales.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 3 — MODELOS ESPACIALES (A, B, C) Y VALIDACIÓN PREDICTIVA\n")
cat("Ejecución:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| Semilla: 2026\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARGA Y DEFINICIÓN DE MODELOS
# ------------------------------------------------------------------------------
stopifnot(file.exists("data/processed/bolivia_343_con_clusters.rds"))
df <- readRDS("data/processed/bolivia_343_con_clusters.rds")
stopifnot(nrow(df) == 343L)
df <- df[order(df$cod_mun), ]
df_proj <- st_transform(df, 32720)
rownames(df) <- df$cod_mun

f_A <- nbi_2024 ~ icl_penafiel + log_auo + ndvi_2024 + mndwi_2024 + log_crts + log_edi +
  log_edu + log_ct + log_dt + log_cs + log_ds + er
f_B <- nbi_2024 ~ icl_adj + log_viirs + delta_viirs_12_24 + log_auo + ndvi_2024 + mndwi_2024 +
  log_dens_vial + log_dt + log_edi_x_10k + log_edu_x_10k + log_serv_x_10k + log_ds + er + log_dens_pob
f_C <- nbi_2024 ~ PC1 + PC2 + PC3 + PC4

idxA <- which(!is.na(df$icl_penafiel))
cat("=== 1. DEFINICIÓN DE MUESTRAS ===\n")
cat(sprintf("Modelo A (réplica Peñafiel): n = %d | Modelo B: n = %d | Modelo C (PCA): n = %d\n\n",
            length(idxA), nrow(df), nrow(df)))
stopifnot(length(idxA) == 333L)

dA <- st_drop_geometry(df)[idxA, ]
dB <- st_drop_geometry(df)
rownames(dA) <- df$cod_mun[idxA]
rownames(dB) <- df$cod_mun

# ------------------------------------------------------------------------------
# 2. MCO ROBUSTO HC1 Y VIF
# ------------------------------------------------------------------------------
ols_A <- lm(f_A, data = dA)
ols_B <- lm(f_B, data = dB)
ols_C <- lm(f_C, data = dB)

mostrar_ols <- function(m, nm) {
  cat(sprintf("--- MCO %s: R2 = %.4f | R2 aj. = %.4f | AIC = %.2f | BIC = %.2f ---\n",
              nm, summary(m)$r.squared, summary(m)$adj.r.squared, AIC(m), BIC(m)))
  print(round(coeftest(m, vcov = vcovHC(m, type = "HC1")), 4))
  if (length(coef(m)) > 2) {
    v <- car::vif(m)
    cat(sprintf("VIF %s: max = %.2f (%s) | media = %.2f | n(VIF>10) = %d | n(VIF>5) = %d\n",
                nm, max(v), names(which.max(v)), mean(v), sum(v > 10), sum(v > 5)))
    print(round(sort(v, decreasing = TRUE), 2))
  }
  bp <- bptest(m)
  cat(sprintf("Breusch-Pagan: BP = %.3f, p = %.4g\n\n", bp$statistic, bp$p.value))
}
cat("=== 2. MCO CON ERRORES ROBUSTOS HC1 Y VIF ===\n")
mostrar_ols(ols_A, "A (n=333)")
mostrar_ols(ols_B, "B (n=343)")
mostrar_ols(ols_C, "C (PCA, n=343)")

# ------------------------------------------------------------------------------
# 3. PESOS ESPACIALES (QUEEN Y kNN=5) Y DIAGNÓSTICOS
# ------------------------------------------------------------------------------
crear_pesos <- function(sf_obj) {
  ids <- sf_obj$cod_mun
  nb_q <- poly2nb(sf_obj, queen = TRUE, row.names = ids)
  cen <- st_coordinates(st_centroid(st_geometry(sf_obj)))
  nb_k <- knn2nb(knearneigh(cen, k = 5), row.names = ids)
  list(
    queen = nb2listw(nb_q, style = "W", zero.policy = TRUE),
    knn5  = nb2listw(nb_k, style = "W", zero.policy = TRUE),
    nb_q = nb_q
  )
}
wB <- crear_pesos(df_proj)
wA <- crear_pesos(df_proj[idxA, ])

cat("=== 3. MATRICES DE PESOS ESPACIALES ===\n")
for (nm in c("A", "B")) {
  w <- if (nm == "A") wA else wB
  cs <- card(w$nb_q)
  cat(sprintf("Queen (%s): n = %d | vecinos medios = %.2f | min = %d | max = %d | islas (0 vecinos) = %d | regiones conectadas = %d\n",
              nm, length(cs), mean(cs), min(cs), max(cs), sum(cs == 0), n.comp.nb(w$nb_q)$nc))
}
cat("kNN (k = 5) sobre centroides EPSG:32720: 5 vecinos por municipio (sin islas).\n\n")

moran_fila <- function(x, lw, etiqueta, tipo) {
  mt <- moran.test(x, lw, zero.policy = TRUE)
  tibble(objeto = etiqueta, pesos = tipo,
         I = unname(mt$estimate[1]), z = unname(mt$statistic), p = mt$p.value)
}

cat("=== 4. I DE MORAN GLOBAL ===\n")
mor <- bind_rows(
  moran_fila(dB$nbi_2024, wB$queen, "nbi_2024 (n=343)", "Queen"),
  moran_fila(dB$nbi_2024, wB$knn5,  "nbi_2024 (n=343)", "kNN5"),
  moran_fila(residuals(ols_A), wA$queen, "Residuos MCO-A", "Queen"),
  moran_fila(residuals(ols_B), wB$queen, "Residuos MCO-B", "Queen"),
  moran_fila(residuals(ols_B), wB$knn5,  "Residuos MCO-B", "kNN5"),
  moran_fila(residuals(ols_C), wB$queen, "Residuos MCO-C", "Queen")
)
print(as.data.frame(mor |> mutate(across(c(I, z), ~ round(., 4)), p = signif(p, 4))))

cat("\n=== 5. MULTIPLICADORES DE LAGRANGE (lm.RStests) ===\n")
lm_tab <- list()
for (nm in c("A", "B")) {
  m <- if (nm == "A") ols_A else ols_B
  w <- if (nm == "A") wA else wB
  for (tp in c("queen", "knn5")) {
    r <- lm.RStests(m, w[[tp]], test = c("RSerr", "RSlag", "adjRSerr", "adjRSlag"), zero.policy = TRUE)
    for (tn in names(r)) {
      lm_tab[[length(lm_tab) + 1]] <- tibble(modelo = nm, pesos = tp, test = tn,
                                             estadistico = unname(r[[tn]]$statistic), p = r[[tn]]$p.value)
    }
  }
}
lm_tab <- bind_rows(lm_tab)
print(as.data.frame(lm_tab |> mutate(estadistico = round(estadistico, 3), p = signif(p, 4))))
cat("Regla de decisión robusta: si adjRSerr es significativo y adjRSlag no, se prefiere SEM; viceversa SAR.\n\n")

# ------------------------------------------------------------------------------
# 4. SEM Y SAR PARA A Y B
# ------------------------------------------------------------------------------
ajustar <- function(f, d, lw, tipo) {
  if (tipo == "SEM") errorsarlm(f, data = d, listw = lw, zero.policy = TRUE)
  else lagsarlm(f, data = d, listw = lw, zero.policy = TRUE)
}
resumir <- function(fit, nm, tipo, d, lw, pesos) {
  s <- summary(fit, Nagelkerke = TRUE)
  par_esp <- if (tipo == "SEM") fit$lambda else fit$rho
  par_p <- tryCatch(as.numeric(unlist(s$LR1$p.value))[1], error = function(e) NA_real_)
  if (is.null(par_p) || length(par_p) == 0) par_p <- NA_real_
  yhat <- as.numeric(predict(fit))  # trend + componente espacial (señal completa)
  mr <- moran.test(residuals(fit), lw, zero.policy = TRUE)
  tibble(modelo = nm, tipo = tipo, pesos = pesos, n = nrow(d),
         parametro = ifelse(tipo == "SEM", "lambda", "rho"),
         valor = unname(par_esp), p_param = unname(par_p),
         R2_cor2 = cor(d$nbi_2024, yhat)^2,
         pseudoR2_Nagelkerke = ifelse(is.null(s$NK), NA_real_, unname(s$NK)),
         logLik = as.numeric(logLik(fit)), AIC = AIC(fit), BIC = BIC(fit),
         moran_resid = unname(mr$estimate[1]), moran_p = mr$p.value)
}

cat("=== 6. SEM Y SAR (MÁXIMA VEROSIMILITUD, W QUEEN) ===\n")
fits <- list(
  A_SEM = ajustar(f_A, dA, wA$queen, "SEM"), A_SAR = ajustar(f_A, dA, wA$queen, "SAR"),
  B_SEM = ajustar(f_B, dB, wB$queen, "SEM"), B_SAR = ajustar(f_B, dB, wB$queen, "SAR")
)
comp <- bind_rows(
  resumir(fits$A_SEM, "A", "SEM", dA, wA$queen, "Queen"),
  resumir(fits$A_SAR, "A", "SAR", dA, wA$queen, "Queen"),
  resumir(fits$B_SEM, "B", "SEM", dB, wB$queen, "Queen"),
  resumir(fits$B_SAR, "B", "SAR", dB, wB$queen, "Queen")
)
ols_row <- function(m, nm, d, lw) {
  mr <- moran.test(residuals(m), lw, zero.policy = TRUE)
  tibble(modelo = nm, tipo = "MCO", pesos = "Queen", n = nrow(d), parametro = NA_character_,
         valor = NA_real_, p_param = NA_real_, R2_cor2 = summary(m)$r.squared,
         pseudoR2_Nagelkerke = NA_real_, logLik = as.numeric(logLik(m)), AIC = AIC(m), BIC = BIC(m),
         moran_resid = unname(mr$estimate[1]), moran_p = mr$p.value)
}
comp <- bind_rows(ols_row(ols_A, "A", dA, wA$queen), ols_row(ols_B, "B", dB, wB$queen),
                  ols_row(ols_C, "C", dB, wB$queen), comp)

# sensibilidad kNN5 para A y B
sens <- bind_rows(
  resumir(ajustar(f_A, dA, wA$knn5, "SEM"), "A", "SEM", dA, wA$knn5, "kNN5"),
  resumir(ajustar(f_A, dA, wA$knn5, "SAR"), "A", "SAR", dA, wA$knn5, "kNN5"),
  resumir(ajustar(f_B, dB, wB$knn5, "SEM"), "B", "SEM", dB, wB$knn5, "kNN5"),
  resumir(ajustar(f_B, dB, wB$knn5, "SAR"), "B", "SAR", dB, wB$knn5, "kNN5")
)
comp_all <- bind_rows(comp, sens)
write_csv(comp_all |> mutate(across(where(is.numeric), ~ round(., 6))), "outputs/tables/fase3_modelos_comparativa.csv")
print(as.data.frame(comp_all |> mutate(across(where(is.numeric), ~ round(., 4)))))

# Ganador: menor AIC entre modelos espaciales de B (misma muestra n = 343) con Queen
cand <- comp |> filter(modelo == "B", tipo %in% c("SEM", "SAR"))
ganador_tipo <- cand$tipo[which.min(cand$AIC)]
fit_g <- fits[[paste0("B_", ganador_tipo)]]
cat(sprintf("\nModelo ganador (menor AIC entre SEM-B y SAR-B, n=343 comparable): %s-B (AIC SEM = %.2f | AIC SAR = %.2f | AIC MCO-B = %.2f)\n",
            ganador_tipo, cand$AIC[cand$tipo == "SEM"], cand$AIC[cand$tipo == "SAR"], AIC(ols_B)))
cat("Sensibilidad kNN5 del ganador:\n")
print(as.data.frame(sens |> filter(modelo == "B", tipo == ganador_tipo) |>
                      select(modelo, tipo, pesos, parametro, valor, p_param, logLik, AIC, BIC, moran_resid, moran_p) |>
                      mutate(across(where(is.numeric), ~ round(., 4)))))
fit_g_k <- ajustar(f_B, dB, wB$knn5, ganador_tipo)
cat("Concordancia de signos de coeficientes Queen vs kNN5 (ganador): ",
    mean(sign(coef(fit_g)[-1][names(coef(fit_g))[-1] != "lambda"]) == sign(coef(fit_g_k)[-1][names(coef(fit_g_k))[-1] != "lambda"])) * 100, "%\n")

cat("\n--- Resumen completo del modelo ganador (Queen) ---\n")
print(summary(fit_g, Nagelkerke = TRUE))

coef_tab <- bind_rows(lapply(c("A_SEM", "B_SEM"), function(k) {
  s <- summary(fits[[k]])
  cm <- as.data.frame(s$Coef)
  tibble(modelo = k, termino = rownames(cm), estimado = cm[, 1], error_est = cm[, 2],
         z = cm[, 3], p = cm[, 4])
}))
write_csv(coef_tab |> mutate(across(where(is.numeric), ~ round(., 6))), "outputs/tables/fase3_coeficientes_sem.csv")
cat("\nCoeficientes SEM exportados -> outputs/tables/fase3_coeficientes_sem.csv\n")
print(as.data.frame(coef_tab |> filter(modelo == "B_SEM") |> mutate(across(where(is.numeric), ~ round(., 4)))))

# ------------------------------------------------------------------------------
# 5. VALIDACIÓN CRUZADA 10-FOLD ESTRATIFICADA POR MACROREGIÓN
# ------------------------------------------------------------------------------
cat("\n=== 7. VALIDACIÓN CRUZADA 10-FOLD (ESTRATIFICADA POR MACROREGIÓN) ===\n")
folds_estrat <- function(strata, K = 10) {
  fold <- integer(length(strata))
  for (s in unique(strata)) {
    ix <- which(strata == s)
    ix <- sample(ix)
    fold[ix] <- rep_len(sample(seq_len(K)), length(ix))
  }
  fold
}
metricas <- function(y, p) c(RMSE = sqrt(mean((y - p)^2)), MAE = mean(abs(y - p)),
                              R2 = 1 - sum((y - p)^2) / sum((y - mean(y))^2))

set.seed(2026)
fold_B <- folds_estrat(as.character(dB$macroregion), 10)
set.seed(2026)
fold_A <- folds_estrat(as.character(dA$macroregion), 10)

predict_sem <- function(fit, d_test, X_names) {
  X <- cbind(`(Intercept)` = 1, as.matrix(d_test[, X_names, drop = FALSE]))
  as.numeric(X %*% fit$coefficients[colnames(X)])
}

xB <- attr(terms(f_B), "term.labels")
pred_ols_A <- rep(NA_real_, nrow(dA)); pred_ols_B <- rep(NA_real_, nrow(dB)); pred_ols_C <- rep(NA_real_, nrow(dB))
pred_sem_trend <- rep(NA_real_, nrow(dB)); pred_sem_signal <- rep(NA_real_, nrow(dB))
n_sig_ok <- 0L; dif_sig <- numeric(0)

for (k in 1:10) {
  trA <- fold_A != k; teA <- !trA
  pred_ols_A[teA] <- predict(lm(f_A, dA[trA, ]), newdata = dA[teA, ])
  tr <- fold_B != k; te <- !tr
  pred_ols_B[te] <- predict(lm(f_B, dB[tr, ]), newdata = dB[te, ])
  pred_ols_C[te] <- predict(lm(f_C, dB[tr, ]), newdata = dB[te, ])

  # SEM-B: ajustar con pesos del subconjunto de entrenamiento
  w_tr <- crear_pesos(df_proj[tr, ])$queen
  fit_k <- errorsarlm(f_B, data = dB[tr, ], listw = w_tr, zero.policy = TRUE)
  pred_sem_trend[te] <- predict_sem(fit_k, dB[te, ], xB)

  # señal (trend + componente espacial) con pesos de toda la muestra
  ps <- tryCatch({
    p <- predict(fit_k, newdata = dB[te, ], listw = wB$queen, pred.type = "TS", all.data = FALSE, zero.policy = TRUE)
    as.numeric(p)
  }, error = function(e) NULL)
  if (!is.null(ps) && length(ps) == sum(te) && all(is.finite(ps))) {
    pred_sem_signal[te] <- ps; n_sig_ok <- n_sig_ok + 1L
    dif_sig <- c(dif_sig, max(abs(ps - pred_sem_trend[te])))
  } else {
    pred_sem_signal[te] <- pred_sem_trend[te]
  }
}
cat(sprintf("Predicción 'signal' fuera de muestra con predict.Sarlm (TS) válida en %d/10 pliegues (si falla, se reemplaza por trend y se declara).\n", n_sig_ok))
cat(sprintf("Máxima diferencia |signal - trend| fuera de muestra por pliegue: %s\n", paste(round(dif_sig, 4), collapse = " ")))
cat("Tamaños de pliegue B:", paste(table(fold_B), collapse = " "), "| A:", paste(table(fold_A), collapse = " "), "\n")

cv_tab <- bind_rows(
  tibble(modelo = "MCO-A (n=333)", n = nrow(dA), !!!as.list(metricas(dA$nbi_2024, pred_ols_A))),
  tibble(modelo = "MCO-B (n=343)", n = nrow(dB), !!!as.list(metricas(dB$nbi_2024, pred_ols_B))),
  tibble(modelo = "MCO-C PCA (n=343)", n = nrow(dB), !!!as.list(metricas(dB$nbi_2024, pred_ols_C))),
  tibble(modelo = "SEM-B trend (n=343)", n = nrow(dB), !!!as.list(metricas(dB$nbi_2024, pred_sem_trend))),
  tibble(modelo = "SEM-B signal (n=343)", n = nrow(dB), !!!as.list(metricas(dB$nbi_2024, pred_sem_signal))),
  tibble(modelo = "MCO-B evaluado en las 333 de A", n = nrow(dA),
         !!!as.list(metricas(dB[rownames(dA), "nbi_2024"], pred_ols_B[match(rownames(dA), rownames(dB))])))
)
write_csv(cv_tab |> mutate(across(where(is.numeric), ~ round(., 5))), "outputs/tables/fase3_cv_metricas.csv")
print(as.data.frame(cv_tab |> mutate(across(c(RMSE, MAE, R2), ~ round(., 4)))))

# ------------------------------------------------------------------------------
# 6. DATASET FINAL PARA DASHBOARD Y FIGURA 7
# ------------------------------------------------------------------------------
p_in <- predict(fit_g)
trend_g <- as.numeric(attr(p_in, "trend"))
signal_g <- as.numeric(p_in)  # fit = trend + componente espacial
cat(sprintf("Control predict(): max|fit - (trend + signal)| = %.2e\n", max(abs(signal_g - (trend_g + as.numeric(attr(p_in, "signal")))))))

df_final <- df |>
  mutate(
    modelo_ganador = paste0(ganador_tipo, "-B"),
    nbi_pred_trend = trend_g,
    nbi_pred_signal = signal_g,
    nbi_resid_signal = nbi_2024 - signal_g,
    nbi_resid_trend = nbi_2024 - trend_g,
    nbi_pred_ols_b = as.numeric(fitted(ols_B)),
    nbi_resid_ols_b = as.numeric(residuals(ols_B))
  )
stopifnot(nrow(df_final) == 343L)
saveRDS(df_final, "data/processed/bolivia_343_final_dashboard.rds")
write_csv(st_drop_geometry(df_final), "data/processed/bolivia_343_final_dashboard.csv")
cat(sprintf("\nDataset final dashboard guardado (343 filas x %d columnas). R2 in-sample signal = %.4f | RMSE signal = %.4f\n",
            ncol(df_final), cor(df_final$nbi_2024, signal_g)^2, sqrt(mean(df_final$nbi_resid_signal^2))))

tema <- theme_minimal(base_size = 7.5) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = 7.8))
p7a <- ggplot(st_drop_geometry(df_final), aes(x = nbi_pred_signal * 100, y = nbi_2024 * 100, color = macroregion)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.4) +
  geom_point(size = 0.8, alpha = 0.6) +
  scale_color_manual(values = c(Altiplano = "#5D6D7E", Valles = "#D4AC0D", Llanos = "#2E86C1")) +
  labs(title = sprintf("A. Observado vs. predicho (%s-B)", ganador_tipo), x = "NBI predicho (%)", y = "NBI observado (%)") +
  tema + theme(legend.position = "bottom", legend.title = element_blank(), legend.key.size = unit(0.25, "cm"))
lim <- max(abs(df_final$nbi_resid_signal)) * 100
p7b <- ggplot(df_final) +
  geom_sf(aes(fill = nbi_resid_signal * 100), color = NA) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0, limits = c(-lim, lim), name = "Resid.\n(pp)") +
  labs(title = "B. Residuos espaciales (pp)") +
  theme_void(base_size = 7.5) +
  theme(plot.title = element_text(face = "bold", size = 7.8), legend.position = "bottom",
        legend.key.width = unit(0.5, "cm"), legend.key.height = unit(0.2, "cm"))
ggsave("paper/figures/fig07_modelo_espacial_residuos.png", p7a + p7b + plot_layout(widths = c(1, 1)),
       width = 4.3, height = 3.3, dpi = 300, bg = "white")
cat("Figura exportada -> paper/figures/fig07_modelo_espacial_residuos.png\n")
cat("======================================================================\n")
cat("FIN FASE 3 (MODELOS ESPACIALES):", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
