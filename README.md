# Del Censo a los Satélites en Bolivia: Pobreza Estructural (NBI) y Datos Geoespaciales

Proyecto Final de **Minería de Datos 1** (MSc. Álvaro Limber Chirino Gutiérrez, 2026) — Modalidad grupal: Artículo de investigación reproducible + Dashboard interactivo.

## Enlaces clave
- **Repositorio público:** https://github.com/LeDaCuZa271/mineria_de_datos_proyecto.git
- **Dashboard interactivo (público):** [Pendiente de publicación en GitHub Pages — Fase 4] (URL prevista: https://ledacuza271.github.io/mineria_de_datos_proyecto/)
- **Revista objetivo:** Revista Económica de Estudiantes (REDES) — Sociedad Científica Estudiantil de Economía (SCEE - U.C.B.)
- **Normas para autores:** Estilo APA 7 y plantilla LaTeX institucional SCEE-REDES ([`docs/normas_scee.txt`](docs/normas_scee.txt) / [`paper/plantilla_scee.tex`](paper/plantilla_scee.tex))
- **Artículo fuente:** `paper/articulo_scee.qmd` (bibliografía en `paper/references.bib`)

## Autores y contribuciones (CRediT)
- **Leandro David Cusicanqui Zárate:** Conceptualization, Data curation, Investigation, Software (ingesta, integración espacial y auditoría de calidad), Validation, Writing – original draft, Writing – review & editing.
- **Estefanía Emily Benitez Salas:** Conceptualization, Formal analysis, Methodology, Software (ingeniería de características, PCA, clustering, modelos espaciales y dashboard), Validation, Visualization, Writing – original draft, Writing – review & editing.

## Flujo de trabajo (CRISP-DM)
1. **Comprensión del negocio:** Adaptación crítica de Peñafiel (2026) a las 343 unidades municipales de Bolivia (CPV-2024).
2. **Comprensión de los datos:** `scripts/01_descarga_datos.R` y `scripts/02_integracion_nbi.R`.
3. **Preparación de los datos:** `scripts/03_calidad_anomalias.R` y `scripts/04_ingenieria_eda.R`.
4. **Modelado:** `scripts/05_pca_clustering.R` y `scripts/06_modelos_espaciales.R`.
5. **Evaluación:** Validación interna y fuera de muestra (*k-Fold CV*, *Bootstrap*, silueta, correlación cofenética y diagnósticos espaciales).
6. **Despliegue:** `dashboard/index.qmd` → `docs/index.html` y `paper/articulo_scee.qmd`.

## Reproducibilidad
1. Abrir `mineria_de_datos_proyecto.Rproj`.
2. Ejecutar `source("scripts/00_setup_entorno.R")` para verificar dependencias.
3. Ejecutar secuencialmente los scripts `01_` a `07_` en la carpeta `scripts/`.
4. Compilar el dashboard (`quarto render dashboard/index.qmd`) y el artículo (`quarto render paper/articulo_scee.qmd`).

## Declaración de uso de IA generativa
*(Se completará en Fase 5 siguiendo las directrices del docente y las buenas prácticas de transparencia académica; el registro técnico continuo se mantiene en [`docs/ai_usage_log.md`](docs/ai_usage_log.md)).*
