# Del Censo a los Satélites en Bolivia: Medición y Tipologías Territoriales de la Pobreza Estructural (NBI) mediante Datos Geoespaciales, PCA, Agrupamiento y Modelos Espaciales

Proyecto Final Grupal — **Minería de Datos 1** (MSc. Álvaro Limber Chirino Gutiérrez, 2026)  
**Carrera de Economía — Universidad Católica Boliviana "San Pablo" (U.C.B.)**

---

## Autores y contribuciones (CRediT)

- **Leandro David Cusicanqui Zárate** (`leandro.cusicanqui.z@ucb.edu.bo`): *Conceptualization, Data curation, Investigation, Software (ingesta geoespacial, calibración VIIRS, integración censal y auditoría de calidad/anomalías), Validation, Writing – original draft, Writing – review & editing.*
- **Estefanía Emily Benitez Salas** (`estefania.benitez@ucb.edu.bo`): *Conceptualization, Formal analysis, Methodology, Software (ingeniería de características, doble ICL, PCA, agrupamiento PAM, econometría espacial SEM/GMM y dashboard interactivo), Validation, Visualization, Writing – original draft, Writing – review & editing.*

## Enlaces y entregables principales

- **Artículo académico reproducible (formato REDES, máx. 15 páginas):** [`paper/articulo_scee.qmd`](paper/articulo_scee.qmd) → [`paper/articulo_scee.pdf`](paper/articulo_scee.pdf) y [`paper/articulo_scee.tex`](paper/articulo_scee.tex)
- **Revista objetivo y normas para autores:** *Revista Económica de Estudiantes (REDES)* — Sociedad Científica Estudiantil de Economía (SCEE - U.C.B.), estilo APA 7 ([`docs/normas_scee.txt`](docs/normas_scee.txt) y [`paper/plantilla_scee.tex`](paper/plantilla_scee.tex))
- **Dashboard interactivo autocontenido (< 10 MB):** [`dashboard/dashboard_bolivia.qmd`](dashboard/dashboard_bolivia.qmd) → [`dashboard/dashboard_bolivia.html`](dashboard/dashboard_bolivia.html) (URL pública prevista en GitHub Pages: `https://ledacuza271.github.io/mineria_de_datos_proyecto/`)
- **Bitácora de transparencia en uso de IA generativa:** [`docs/ai_usage_log.md`](docs/ai_usage_log.md)

---

## Resumen ejecutivo y hallazgos clave

Este estudio adapta y extiende críticamente el marco de Peñafiel (2026) al universo completo de las **343 unidades territoriales municipales de Bolivia** vigentes en el Censo de Población y Vivienda 2024 (CPV-2024), articulando tabulados oficiales del INE con radiancia nocturna **VIIRS VNL V2.1** (2012 y 2024) físicamente calibrada, cobertura urbana construida **Sentinel-2** (10 m), índices espectrales **MODIS** (NDVI y MNDWI) y grafos viales y de servicios de **OpenStreetMap** bajo la metodología **CRISP-DM**:

1. **Cobertura censal completa (343/343) e $ICL_{\text{adj}}$ sin sesgo de selección:** La fórmula logarítmica original del Índice de Concentración Lumínica ($ICL_{\text{Peñafiel}}$) pierde 10 municipios rurales con luminancia o edificación cero cuyo NBI mediano es significativamente más alto (70.76% vs. 51.00%, Wilcoxon $p = 0.0037$). La versión estabilizada propuesta ($ICL_{\text{adj}}$) preserva las **343 unidades** con correlación $r = 0.9999$ respecto al índice original y reduce la multicolinealidad ($\text{VIF}$ medio de $272.29$ a $4.70$).
2. **Tres tipologías territoriales para política pública (PCA + PAM, $K = 3$):** Sin emplear ninguna variable de pobreza en el ajuste no supervisado, el particionamiento robusto alrededor de medoides (PAM, inmune al apalancamiento de los 40 municipios metropolitanos atípicos detectados por consenso MCD+BACON) identifica tres regímenes validados externamente (Kruskal-Wallis $p = 3.29 \times 10^{-25}$):
   - **Clúster 1 — Urbano-Metropolitano** ($n = 63$, medoide *Sipesipe*, 64.5% de la población nacional, NBI mediano **25.3%**): carencia residual concentrada en espacio habitacional/hacinamiento (63.6%).
   - **Clúster 2 — Rural de Tierras Bajas en Transición** ($n = 121$, medoide *El Puente*, 18.5% de la población, NBI mediano **47.7%**): reducción intercensal más rápida ($-22.1$ pp), con presión aguda en hacinamiento (74.6%) y agua/saneamiento (46.6%).
   - **Clúster 3 — Rural Andino-Valles de Alta Pobreza** ($n = 159$, medoide *Cairoma*, 17.0% de la población, NBI mediano **61.3%**): rezagos estructurales severos en agua y saneamiento (61.5%), energía (54.5%), materiales de vivienda (50.8%) y educación (49.7%).
3. **Econometría espacial (`SEM-B`) y robustez GMM:** El modelo de error espacial (`SEM-B`) domina en ajuste ($R^2 = 0.7904$, pseudo-$R^2$ de Nagelkerke $= 0.7663$, $\text{AIC} = -583.05$, $\hat{\lambda} = 0.6599$), elimina por completo la autocorrelación espacial residual ($I$ de Moran de $0.3052$ en MCO a $-0.0055$, $p = 0.530$) y mantiene **100% de estabilidad de signos y significancia** en sus predictores clave bajo estimación GMM de Kelejian-Prucha robusta a heterocedasticidad, efectos fijos de macroregión, exclusión de outliers BACON ($n = 303$) y validación cruzada estratificada de 10 pliegues ($\text{RMSE}_{\text{CV}} = 0.1208$).

---

## Estructura del repositorio

```text
mineria_de_datos_proyecto/
├── mineria_de_datos_proyecto.Rproj
├── README.md
├── GEMINI.md
├── scripts/
│   ├── 00_setup_entorno.R           # Verificación de R, paquetes, Quarto, TinyTeX y conectividad
│   ├── 01a_ingesta_oficial_y_sondeo.R # Ingesta cartográfica 343, CPV-2024, WorldPop y sondeo STAC/OSM
│   ├── 01b_satelital_fallback_r.R   # Extracción VIIRS 2012/2024 (calibrada x0.1) + STAC MODIS/Sentinel-2
│   ├── 01c_osm_bolivia_local.R      # Procesamiento local Geofabrik OSM y grafos igraph en EPSG:32720
│   ├── 01d_ine_empleo_sondeo.R      # Auditoría de tabulados de empleo CPV-2024 (tasa de ocupación er)
│   ├── 02_integracion_nbi.R         # Record Linkage 343/343 (NBI 2012/2024, 6 componentes, sat y OSM)
│   ├── 02b_auditoria_viirs.R        # Diagnóstico físico de escala VIIRS y mediana discreta ponderada
│   ├── 03_calidad_anomalias.R       # Auditoría 5 dimensiones, ceros estructurales y outliers MCD/BACON
│   ├── 04_ingenieria_eda.R          # Dataset maestro, doble ICL, recipes Z-score y figuras EDA (fig01-03)
│   ├── 05_pca_clustering.R          # PCA (matriz R) + Clustering K-means/PAM/Ward.D2 y figuras (fig04-06)
│   ├── 06_modelos_espaciales.R      # Modelos A/B/C, MCO-HC1, SEM/SAR, 10-fold CV y fig07
│   └── 06b_diagnosticos_robustez.R  # Batería GMM Kelejian-Prucha het, normalidad, Durbin y sensibilidad
├── data/
│   ├── raw/                         # Fuentes crudas locales (ignoradas en Git por tamaño)
│   ├── interim/                     # Tablas intermedias integradas (satelital_343.csv, osm_343.csv)
│   └── processed/                   # Datasets maestros versionados (343 municipios con geometría sf):
│       ├── bolivia_343_maestro.rds / .csv
│       ├── bolivia_343_zscore.rds
│       ├── bolivia_343_con_clusters.rds
│       └── bolivia_343_final_dashboard.rds / .csv
├── outputs/
│   ├── tables/                      # Diccionario, descriptivos, outliers, cargas PCA, clústeres y modelos
│   └── logs/                        # Reportes numéricos completos y gráficos diagnósticos por fase
├── dashboard/
│   ├── dashboard_bolivia.qmd        # Código fuente del Quarto Dashboard de política pública
│   └── dashboard_bolivia.html       # Dashboard interactivo autocontenido (< 10 MB)
├── paper/
│   ├── articulo_scee.qmd            # Manuscrito completo en formato REDES (SCEE - U.C.B.)
│   ├── articulo_scee.pdf / .tex     # Salidas compiladas en PDF (<= 15 páginas) y LaTeX para Overleaf
│   ├── redes_preamble.tex           # Preámbulo tipográfico REDES (14x21 cm, Bitstream Charter)
│   ├── plantilla_scee.tex           # Plantilla institucional original SCEE (intacta)
│   ├── references.bib / apa.csl     # Bibliografía verificada y hoja de estilo APA 7
│   └── figures/                     # Figuras fig01 a fig07 exportadas a 300 dpi (ancho 11 cm)
└── docs/
    ├── normas_scee.txt              # Especificación editorial de la SCEE - U.C.B.
    └── ai_usage_log.md              # Registro auditable de intervenciones con asistencia de IA
```

---

## Guía paso a paso de reproducibilidad

Todos los scripts fijan explícitamente `set.seed(2026)` y emplean rutas relativas desde la raíz del proyecto (`mineria_de_datos_proyecto.Rproj`).

### 1. Verificación del entorno
```bash
Rscript scripts/00_setup_entorno.R
```

### 2. Ingesta e integración geoespacial (Fase 1)
*(Nota: los datasets procesados finales ya se incluyen versionados en `data/processed/` para permitir la reproducción directa desde la Fase 2 o Fase 3 sin redescargar ~350 MB de insumos crudos).*
```bash
Rscript scripts/01a_ingesta_oficial_y_sondeo.R
Rscript scripts/01b_satelital_fallback_r.R
Rscript scripts/01c_osm_bolivia_local.R
Rscript scripts/01d_ine_empleo_sondeo.R
Rscript scripts/02_integracion_nbi.R
```

### 3. Auditoría de calidad, anomalías e ingeniería de características (Fase 2)
```bash
Rscript scripts/02b_auditoria_viirs.R
Rscript scripts/03_calidad_anomalias.R
Rscript scripts/04_ingenieria_eda.R
```

### 4. Modelado multivariante, econometría espacial y robustez (Fase 3)
```bash
Rscript scripts/05_pca_clustering.R
Rscript scripts/06_modelos_espaciales.R
Rscript scripts/06b_diagnosticos_robustez.R
```

### 5. Compilación del Dashboard interactivo y del Artículo REDES (Fases 4 y 5)
```bash
quarto render dashboard/dashboard_bolivia.qmd
quarto render paper/articulo_scee.qmd
```

---

## Transparencia en el uso de Inteligencia Artificial

Conforme a las normas académicas del curso, todas las sesiones de apoyo técnico mediante herramientas de IA generativa (depuración de scripts en R, configuración de plantillas Quarto/LaTeX y validación de reproducibilidad) fueron supervisadas y verificadas línea por línea por ambos autores, quedando documentadas cronológicamente en [`docs/ai_usage_log.md`](docs/ai_usage_log.md) y declaradas en la nota de portada del manuscrito.
