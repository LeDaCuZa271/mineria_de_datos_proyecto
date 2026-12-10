# ==============================================================================
# FASE 3B: DIAGNÓSTICOS ECONOMÉTRICOS Y ANÁLISIS DE ROBUSTEZ DEL MODELO SEM-B
# (SIN MODIFICAR DATASETS EXISTENTES)
# Verifica:
#   1. Reestimación exacta MCO-B y SEM-B (W Queen, zero.policy = TRUE, n = 343)
#   2. Heterocedasticidad espacial: bptest.Sarlm + GMM Kelejian-Prucha het (sphet / GMerrorsar)
#   3. Normalidad (Shapiro-Wilk, Jarque-Bera) y forma funcional (RESET, SDEM y SDM + LR.Sarlm)
#   4. Control de rango [0, 1] de predicciones y sensibilidad (+ macroregion; sin 40 outliers BACON n=303)
# Salida: outputs/logs/fase3b_diagnosticos_robustez.txt
# ==============================================================================
set.seed(2026)
options(width = 165, scipen = 999, tibble.width = Inf, repos = c(CRAN = "https://cloud.r-project.org"))

# Intentar instalación binaria rápida (<15s) de sphet si aún no está instalado
t0_pkg <- Sys.time()
if (!requireNamespace("sphet", quietly = TRUE)) {
  tryCatch({
    options(timeout = 14)
    install.packages("sphet", type = "binary", dependencies = FALSE, quiet = TRUE)
  }, error = function(e) NULL)
}
options(timeout = 120)

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(sf)
  library(Matrix)
  library(spdep)
  library(spatialreg)
  library(lmtest)
  library(sandwich)
})

dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)

sink("outputs/logs/fase3b_diagnosticos_robustez.txt", split = TRUE)
on.exit(sink(), add = TRUE)

cat("======================================================================\n")
cat("FASE 3B — DIAGNÓSTICOS Y ROBUSTEZ ECONOMÉTRICA (MCO-B Y SEM-B)\n")
cat("Ejecución:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "| Semilla: 2026\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARGA (SOLO LECTURA) Y REESTIMACIÓN EXACTA DE MCO-B Y SEM-B (n = 343)
# ------------------------------------------------------------------------------
stopifnot(file.exists("data/processed/bolivia_343_final_dashboard.rds"))
df <- readRDS("data/processed/bolivia_343_final_dashboard.rds")
stopifnot(nrow(df) == 343L)
df <- df[order(df$cod_mun), ]
df_proj <- st_transform(df, 32720)
dB <- st_drop_geometry(df)
rownames(dB) <- df$cod_mun

nb_q <- poly2nb(df_proj, queen = TRUE, row.names = df$cod_mun)
lw_q <- nb2listw(nb_q, style = "W", zero.policy = TRUE)

f_B <- nbi_2024 ~ icl_adj + log_viirs + delta_viirs_12_24 + log_auo + ndvi_2024 + mndwi_2024 +
  log_dens_vial + log_dt + log_edi_x_10k + log_edu_x_10k + log_serv_x_10k + log_ds + er + log_dens_pob

mco_b <- lm(f_B, data = dB)
sem_b <- spatialreg::errorsarlm(f_B, data = dB, listw = lw_q, zero.policy = TRUE)
s_sem_b <- summary(sem_b, Nagelkerke = TRUE)

cat("=== 1. VERIFICACIÓN DE REESTIMACIÓN BASE (n = 343, W Queen) ===\n")
cat(sprintf("MCO-B : R2 = %.4f | R2 aj. = %.4f | logLik = %.4f | AIC = %.4f | BIC = %.4f\n",
            summary(mco_b)$r.squared, summary(mco_b)$adj.r.squared,
            as.numeric(logLik(mco_b)), AIC(mco_b), BIC(mco_b)))
cat(sprintf("SEM-B : lambda = %.5f (SE = %.5f, Wald p = %.4e) | Nagelkerke R2 = %.5f | logLik = %.4f | AIC = %.4f | BIC = %.4f\n\n",
            unname(sem_b$lambda), s_sem_b$lambda.se, s_sem_b$Wald1$p.value,
            unname(s_sem_b$NK), as.numeric(logLik(sem_b)), AIC(sem_b), BIC(sem_b)))

# ------------------------------------------------------------------------------
# 2. HETEROCEDASTICIDAD EN EL SEM (bptest.Sarlm + GMM KELEJIAN-PRUCHA HET)
# ------------------------------------------------------------------------------
cat("=== 2. DIAGNÓSTICO Y CORRECCIÓN DE HETEROCEDASTICIDAD EN SEM-B ===\n")
bp_sem_stu <- spatialreg::bptest.Sarlm(sem_b, studentize = TRUE)
bp_sem_raw <- spatialreg::bptest.Sarlm(sem_b, studentize = FALSE)
cat(sprintf("Breusch-Pagan espacial sobre SEM-B (studentize = TRUE) : BP = %.4f | df = %d | p-value = %.6g\n",
            unname(bp_sem_stu$statistic), unname(bp_sem_stu$parameter), bp_sem_stu$p.value))
cat(sprintf("Breusch-Pagan espacial sobre SEM-B (studentize = FALSE): BP = %.4f | df = %d | p-value = %.6g\n",
            unname(bp_sem_raw$statistic), unname(bp_sem_raw$parameter), bp_sem_raw$p.value))

tiene_sphet <- requireNamespace("sphet", quietly = TRUE)
cat("Paquete 'sphet' disponible:", tiene_sphet, "\n")

het_tab <- NULL
metodo_het_usado <- NA_character_

if (tiene_sphet) {
  # Construir matriz dispersa W (343x343) tolerante a islas (fila de ceros en 040902)
  W_sparse <- as(spatialreg::as_dgRMatrix_listw(lw_q), "CsparseMatrix")
  fit_kp <- tryCatch(
    sphet::spreg(formula = f_B, data = dB, listw = W_sparse, model = "error", het = TRUE),
    error = function(e1) {
      cat("Aviso sphet con matriz W dispersa:", conditionMessage(e1), "-> intentando listw directo...\n")
      tryCatch(sphet::spreg(formula = f_B, data = dB, listw = lw_q, model = "error", het = TRUE),
               error = function(e2) { cat("Aviso sphet listw:", conditionMessage(e2), "\n"); NULL })
    }
  )
  if (!is.null(fit_kp)) {
    metodo_het_usado <- "sphet::spreg(model='error', het=TRUE) [Kelejian-Prucha GMM robusto a heterocedasticidad]"
    est_kp <- as.numeric(fit_kp$coefficients)
    nms_kp <- rownames(fit_kp$coefficients)
    if (is.null(nms_kp)) nms_kp <- names(fit_kp$coefficients)
    se_kp  <- sqrt(diag(fit_kp$var))
    z_kp   <- est_kp / se_kp
    p_kp   <- 2 * pnorm(-abs(z_kp))
    het_tab <- tibble(termino = nms_kp, est_het = est_kp, se_het = se_kp, z_het = z_kp, p_het = p_kp)
  }
}

# Estimar también GMerrorsar de spatialreg como referencia adicional / respaldo
fit_gm <- spatialreg::GMerrorsar(f_B, data = dB, listw = lw_q, zero.policy = TRUE)
s_gm   <- summary(fit_gm)
cm_gm  <- as.data.frame(s_gm$Coef)
gm_tab <- tibble(
  termino = rownames(cm_gm),
  est_gm  = cm_gm[, 1],
  se_gm   = cm_gm[, 2],
  z_gm    = cm_gm[, 3],
  p_gm    = cm_gm[, 4]
)

if (is.null(het_tab)) {
  metodo_het_usado <- "spatialreg::GMerrorsar (Kelejian-Prucha GM)"
  het_tab <- gm_tab |>
    rename(est_het = est_gm, se_het = se_gm, z_het = z_gm, p_het = p_gm)
}

cat("Estimador GMM espacial empleado:", metodo_het_usado, "\n")
cat(sprintf("Parámetro espacial GMM: rho/lambda_het = %.5f | GMerrorsar lambda = %.5f (vs ML lambda = %.5f)\n\n",
            ifelse("rho" %in% het_tab$termino, het_tab$est_het[het_tab$termino == "rho"], unname(fit_gm$lambda)),
            unname(fit_gm$lambda), unname(sem_b$lambda)))

cm_ml <- as.data.frame(s_sem_b$Coef)
ml_tab <- tibble(
  termino = rownames(cm_ml),
  est_ml  = cm_ml[, 1],
  se_ml   = cm_ml[, 2],
  z_ml    = cm_ml[, 3],
  p_ml    = cm_ml[, 4]
)

sig_code <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ifelse(p < 0.10, ".", "ns")))))
}

comp_ml_het <- ml_tab |>
  left_join(het_tab |> filter(termino != "rho"), by = "termino") |>
  mutate(
    sig_ml       = sig_code(p_ml),
    sig_het      = sig_code(p_het),
    mismo_signo  = sign(est_ml) == sign(est_het)
  )

cat("--- Comparación coeficiente a coeficiente: SEM-B (ML) vs. GMM Kelejian-Prucha Robusto (het=TRUE) ---\n")
print(as.data.frame(
  comp_ml_het |>
    transmute(
      termino,
      est_ML  = round(est_ml, 4), se_ML  = round(se_ml, 4), p_ML  = round(p_ml, 4), sig_ML = sig_ml,
      est_HET = round(est_het, 4), se_HET = round(se_het, 4), p_HET = round(p_het, 4), sig_HET = sig_het,
      mismo_signo
    )
))
cat(sprintf("Concordancia de signos SEM-B (ML) vs GMM-Het (excluyendo intercepto): %.2f%% (%d/%d predictores)\n\n",
            100 * mean(comp_ml_het$mismo_signo[-1]),
            sum(comp_ml_het$mismo_signo[-1]), nrow(comp_ml_het) - 1L))

# ------------------------------------------------------------------------------
# 3. NORMALIDAD RESIDUAL Y FORMA FUNCIONAL (RESET + SDEM / SDM + LR.Sarlm)
# ------------------------------------------------------------------------------
cat("=== 3. NORMALIDAD DE INNOVACIONES Y FORMA FUNCIONAL ===\n")
res_sem <- as.numeric(residuals(sem_b))
sw_sem  <- shapiro.test(res_sem)

n_obs <- length(res_sem)
rc    <- res_sem - mean(res_sem)
m2    <- mean(rc^2)
sk_r  <- mean(rc^3) / (m2^1.5)
ku_r  <- mean(rc^4) / (m2^2)
jb_st <- (n_obs / 6) * (sk_r^2 + 0.25 * (ku_r - 3)^2)
jb_pv <- pchisq(jb_st, df = 2, lower.tail = FALSE)

cat(sprintf("Innovaciones residuales SEM-B (n = %d): media = %.2e | DE = %.4f | asimetría = %.4f | curtosis = %.4f\n",
            n_obs, mean(res_sem), sd(res_sem), sk_r, ku_r))
cat(sprintf("  - Shapiro-Wilk: W = %.5f | p-value = %.6g\n", unname(sw_sem$statistic), sw_sem$p.value))
cat(sprintf("  - Jarque-Bera : JB = %.4f | df = 2 | p-value = %.6g\n", jb_st, jb_pv))

reset_b <- lmtest::resettest(mco_b, power = 2:3, type = "fitted")
cat(sprintf("\nTest RESET de Ramsey sobre MCO-B (power = 2:3, type = 'fitted'): RESET = %.4f | df1 = %d, df2 = %d | p-value = %.6g\n",
            unname(reset_b$statistic), unname(reset_b$parameter[1]), unname(reset_b$parameter[2]), reset_b$p.value))

# Modelos Durbin espaciales: SDEM (errorsarlm Durbin=TRUE) y SDM (lagsarlm Durbin=TRUE, test de factores comunes)
sdem_b <- spatialreg::errorsarlm(f_B, data = dB, listw = lw_q, Durbin = TRUE, zero.policy = TRUE)
sdm_b  <- spatialreg::lagsarlm(f_B, data = dB, listw = lw_q, Durbin = TRUE, zero.policy = TRUE)

lr_sdem_sem <- spatialreg::LR.Sarlm(sdem_b, sem_b)
lr_sdm_sem  <- spatialreg::LR.Sarlm(sdm_b, sem_b)

cat("\n--- Comparación frente a especificaciones Spatial Durbin (SDEM y SDM) ---\n")
tab_durbin <- tibble(
  especificacion = c("SEM-B (Error Espacial base)", "SDEM-B (Spatial Durbin Error)", "SDM-B (Spatial Durbin Lag)"),
  k_params       = c(attr(logLik(sem_b), "df"), attr(logLik(sdem_b), "df"), attr(logLik(sdm_b), "df")),
  param_esp      = round(c(unname(sem_b$lambda), unname(sdem_b$lambda), unname(sdm_b$rho)), 4),
  logLik         = round(c(as.numeric(logLik(sem_b)), as.numeric(logLik(sdem_b)), as.numeric(logLik(sdm_b))), 4),
  AIC            = round(c(AIC(sem_b), AIC(sdem_b), AIC(sdm_b)), 2),
  BIC            = round(c(BIC(sem_b), BIC(sdem_b), BIC(sdm_b)), 2)
)
print(as.data.frame(tab_durbin))
cat(sprintf("LR.Sarlm (SDEM-B vs SEM-B, rezagos WX): LR = %.4f | df = %d | p-value = %.6g\n",
            unname(lr_sdem_sem$statistic), unname(lr_sdem_sem$parameter), lr_sdem_sem$p.value))
cat(sprintf("LR.Sarlm (SDM-B vs SEM-B, test de factores comunes): LR = %.4f | df = %d | p-value = %.6g\n",
            unname(lr_sdm_sem$statistic), unname(lr_sdm_sem$parameter), lr_sdm_sem$p.value))
cat(sprintf("Criterio de parsimonia BIC: SEM-B (%.2f) vs SDEM-B (%.2f) vs SDM-B (%.2f) -> diferencia ΔBIC(SEM - SDEM) = %.2f\n\n",
            BIC(sem_b), BIC(sdem_b), BIC(sdm_b), BIC(sem_b) - BIC(sdem_b)))

# ------------------------------------------------------------------------------
# 4. CONTROL DE RANGO [0, 1] Y SENSIBILIDAD ESTRUCTURAL (+ MACROREGION; SIN OUTLIERS BACON)
# ------------------------------------------------------------------------------
cat("=== 4. CONTROL DE RANGO DE PREDICCIONES Y SENSIBILIDAD ESTRUCTURAL ===\n")
p_sem_obj   <- predict(sem_b)
pred_signal <- as.numeric(p_sem_obj)
pred_trend  <- as.numeric(attr(p_sem_obj, "trend"))

cat("--- 4.1 Control de acotamiento en [0, 1] (n = 343) ---\n")
cat(sprintf("Observado nbi_2024        : min = %.4f | max = %.4f\n", min(dB$nbi_2024), max(dB$nbi_2024)))
cat(sprintf("SEM-B predicho (full fit) : min = %.4f | max = %.4f | < 0: %d casos | > 1: %d casos | total fuera de [0,1]: %d / 343\n",
            min(pred_signal), max(pred_signal), sum(pred_signal < 0), sum(pred_signal > 1),
            sum(pred_signal < 0 | pred_signal > 1)))
cat(sprintf("SEM-B predicho (trend Xb) : min = %.4f | max = %.4f | < 0: %d casos | > 1: %d casos | total fuera de [0,1]: %d / 343\n",
            min(pred_trend), max(pred_trend), sum(pred_trend < 0), sum(pred_trend > 1),
            sum(pred_trend < 0 | pred_trend > 1)))
if (any(pred_signal < 0 | pred_signal > 1)) {
  cat("Municipios fuera de [0,1] en full fit:\n")
  idx_f <- which(pred_signal < 0 | pred_signal > 1)
  print(data.frame(cod_mun = dB$cod_mun[idx_f], nombre_mun = dB$nombre_mun[idx_f],
                   nbi_obs = round(dB$nbi_2024[idx_f], 4), pred_fit = round(pred_signal[idx_f], 4)))
}
if (any(pred_trend < 0 | pred_trend > 1)) {
  cat("Municipios fuera de [0,1] en trend Xb:\n")
  idx_ft <- which(pred_trend < 0 | pred_trend > 1)
  print(data.frame(cod_mun = dB$cod_mun[idx_ft], nombre_mun = dB$nombre_mun[idx_ft],
                   nbi_obs = round(dB$nbi_2024[idx_ft], 4), pred_trend = round(pred_trend[idx_ft], 4)))
}

# 4.2 Sensibilidad 1: SEM-B + efectos fijos de macroregion (n = 343)
f_B_fe   <- update(f_B, . ~ . + macroregion)
sem_b_fe <- spatialreg::errorsarlm(f_B_fe, data = dB, listw = lw_q, zero.policy = TRUE)
s_sem_fe <- summary(sem_b_fe, Nagelkerke = TRUE)

# 4.3 Sensibilidad 2: SEM-B excluyendo los 40 outliers BACON (!es_outlier_bacon, n = 303)
idx_303 <- which(!dB$es_outlier_bacon)
stopifnot(length(idx_303) == 303L)
df_303_proj <- df_proj[idx_303, ]
dB_303      <- dB[idx_303, ]
nb_303      <- poly2nb(df_303_proj, queen = TRUE, row.names = dB_303$cod_mun)
lw_303      <- nb2listw(nb_303, style = "W", zero.policy = TRUE)
sem_b_303   <- spatialreg::errorsarlm(f_B, data = dB_303, listw = lw_303, zero.policy = TRUE)
s_sem_303   <- summary(sem_b_303, Nagelkerke = TRUE)

cat("\n--- 4.2 Ajuste global de las especificaciones de sensibilidad ---\n")
cat(sprintf("SEM-B base (n=343)              : lambda = %.4f | Nagelkerke R2 = %.4f | AIC = %.2f | BIC = %.2f\n",
            unname(sem_b$lambda), unname(s_sem_b$NK), AIC(sem_b), BIC(sem_b)))
cat(sprintf("SEM-B + FE macroregion (n=343)  : lambda = %.4f | Nagelkerke R2 = %.4f | AIC = %.2f | BIC = %.2f\n",
            unname(sem_b_fe$lambda), unname(s_sem_fe$NK), AIC(sem_b_fe), BIC(sem_b_fe)))
cat(sprintf("SEM-B sin outliers BACON (n=303): lambda = %.4f | Nagelkerke R2 = %.4f | AIC = %.2f | BIC = %.2f (islas W_303 = %d)\n",
            unname(sem_b_303$lambda), unname(s_sem_303$NK), AIC(sem_b_303), BIC(sem_b_303), sum(card(nb_303) == 0)))

cat("\nEfectos fijos regionales en SEM-B + macroregion (base = Altiplano):\n")
cm_fe <- as.data.frame(s_sem_fe$Coef)
print(round(cm_fe[grepl("^macroregion", rownames(cm_fe)), , drop = FALSE], 4))

extraer_coef <- function(s_obj, suf) {
  cm <- as.data.frame(s_obj$Coef)
  tibble(
    termino = rownames(cm),
    !!paste0("est_", suf) := cm[, 1],
    !!paste0("p_", suf)   := cm[, 4],
    !!paste0("sig_", suf) := sig_code(cm[, 4])
  )
}

vars_foco <- c("icl_adj", "log_auo", "ndvi_2024", "log_serv_x_10k", "er")

tab_sens <- extraer_coef(s_sem_b, "base343") |>
  left_join(het_tab |> transmute(termino, est_het343 = est_het, p_het343 = p_het, sig_het343 = sig_code(p_het)), by = "termino") |>
  left_join(extraer_coef(s_sem_fe, "fe343"), by = "termino") |>
  left_join(extraer_coef(s_sem_303, "noBacon303"), by = "termino")

cat("\n--- 4.3 Estabilidad de los 5 predictores clave (icl_adj, log_auo, ndvi_2024, log_serv_x_10k, er) ---\n")
tab_foco <- tab_sens |>
  filter(termino %in% vars_foco) |>
  mutate(
    signo_estable = (sign(est_base343) == sign(est_het343)) &
                    (sign(est_base343) == sign(est_fe343)) &
                    (sign(est_base343) == sign(est_noBacon303))
  ) |>
  transmute(
    termino,
    base_ML     = sprintf("%+.4f (%s, p=%.4f)", est_base343, sig_base343, p_base343),
    GMM_Het     = sprintf("%+.4f (%s, p=%.4f)", est_het343, sig_het343, p_het343),
    FE_Macroreg = sprintf("%+.4f (%s, p=%.4f)", est_fe343, sig_fe343, p_fe343),
    sin_BACON   = sprintf("%+.4f (%s, p=%.4f)", est_noBacon303, sig_noBacon303, p_noBacon303),
    signo_estable
  )
print(as.data.frame(tab_foco))

cat("\n--- 4.4 Tabla completa de sensibilidad (14 predictores + intercepto) ---\n")
print(as.data.frame(
  tab_sens |>
    transmute(
      termino,
      est_base = round(est_base343, 4), sig_b = sig_base343,
      est_het  = round(est_het343, 4),  sig_h = sig_het343,
      est_fe   = round(est_fe343, 4),   sig_fe = sig_fe343,
      est_303  = round(est_noBacon303, 4), sig_303 = sig_noBacon303
    )
))

cat("\n======================================================================\n")
cat("FIN DIAGNÓSTICOS Y ROBUSTEZ FASE 3B:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("======================================================================\n")
