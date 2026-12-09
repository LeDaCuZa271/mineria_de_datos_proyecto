# Reglas del Workspace — Proyecto Final Minería de Datos 1 (Bolivia)

## 1. Contexto y rol de Antigravity
- Este repositorio aloja el proyecto final grupal (2 integrantes: Leandro David Cusicanqui Zárate y Estefanía Emily Benitez Salas) de Minería de Datos 1 (2026), basado en la replicación y adaptación a Bolivia del paper "From the Census to Satellites: New Tools for Measuring Poverty in Ecuador" (Peñafiel).
- El diseño metodológico, la interpretación económica y la revisión conceptual se deciden fuera de este IDE. Tu rol aquí es **implementar, ejecutar, depurar, estructurar y verificar reproducibilidad** siguiendo exactamente el plan aprobado para cada fase.

## 2. Decisiones del proyecto (cerradas en Fase 0)
- **Título de trabajo:** *Del Censo a los Satélites en Bolivia: Medición y Tipologías Territoriales de la Pobreza Estructural (NBI) mediante Datos Geoespaciales, PCA, Agrupamiento y Modelos Espaciales*.
- **Flujo de trabajo:** **CRISP-DM** (Comprensión del Negocio → Comprensión de los Datos → Preparación de los Datos → Modelado → Evaluación → Despliegue).
- **Unidad territorial en Bolivia:** 343 unidades territoriales de nivel municipal (CPV-2024).
- **Formato del artículo:** `.qmd` (Quarto: `paper/articulo_scee.qmd`, `paper/references.bib`, `paper/apa.csl`, `paper/plantilla_scee.tex`; compilación final a PDF en Overleaf).
- **Revista objetivo:** Revista Económica de Estudiantes (REDES) — Sociedad Científica Estudiantil de Economía (SCEE - U.C.B.), estilo APA 7 (`paper/plantilla_scee.tex` y `docs/normas_scee.txt`).
- **Plataforma del dashboard:** Quarto Dashboard (`dashboard/index.qmd` → `docs/index.html` desplegado en GitHub Pages).
- **Métodos de la materia integrados:** Auditoría de calidad (5 dimensiones), faltantes e imputación (`mice`/flux/Little), detección de anomalías (MCD/BACON), ingeniería de características y transformación ICL, PCA (matriz R), Clustering (Hopkins, k-means, PAM, `ward.D2`), selección de variables (`Boruta`/`glmnet`), econometría espacial (MCO, I de Moran, SEM) y validación (*k-Fold CV*, *Bootstrap*).

## 3. Reglas innegociables (cero supuestos y cero penalidades)
1. **No inventes datos, cifras ni citas:** Nunca simules resultados, nunca fabriques métricas en tablas ni agregues entradas a `references.bib` sin verificar la fuente exacta. Si falta un archivo o credencial, detente y pregúntame.
2. **Prohibido romper alcance:** Edita únicamente los archivos indicados para la tarea actual. No borres datos crudos en `data/raw/` ni alteres scripts de fases ya aprobadas sin pedir confirmación.
3. **Reproducibilidad estricta en R:**
   - Usa exclusivamente **rutas relativas** desde la raíz del proyecto (preferiblemente con `here::here()`). Nunca escribas rutas absolutas de Windows (`C:\...`).
   - Fija semillas explícitas (`set.seed(...)`) en todo procedimiento con aleatoriedad (muestreo, k-means, validación cruzada, Boruta/Random Forest).
   - Separa los scripts por etapa numérica en `scripts/` (`00_setup_entorno.R` a `07_exportar_insumos.R`).
4. **Blindaje de entregables y límites de la rúbrica:**
   - El artículo final en modalidad grupal NO puede exceder **15 páginas** (resumen <= 250 palabras) y debe incluir declaración de contribuciones CRediT y archivo `.bib` sin referencias rotas.
   - El `README.md` debe contener: descripción reproducible del flujo, enlace público al dashboard, revista objetivo y enlace a sus normas para autores.
   - Mantén un registro breve en `docs/ai_usage_log.md` cada vez que se use asistencia de IA en scripts o compilación, para redactar la declaración transparente de uso de IA.
5. **Control de Git y trabajo en equipo:**
   - Nunca hagas `git push`, `git reset --hard` ni mezcles commits automáticamente sin mi aprobación explícita.
   - Propón cambios pequeños y ordenados para que ambos integrantes mantengan commits claros y trazables en GitHub.

## 4. Estructura estándar del repositorio
- `data/raw/`: descargas crudas locales (solo lectura; ignoradas en Git).
- `data/interim/`: capas intermedias limpias (rásteres, `.gpkg` y `.rds` pesados ignorados en Git).
- `data/processed/`: dataset maestro final (343 municipios) versionado en Git.
- `scripts/`: scripts numerados y reproducibles en R (`00_` a `07_`).
- `dashboard/`: código fuente del dashboard interactivo (`dashboard/index.qmd`).
- `docs/`: carpeta pública para GitHub Pages (`docs/.nojekyll`, `docs/index.html`) y bitácora `docs/ai_usage_log.md`.
- `paper/`: manuscrito (`articulo_scee.qmd`), `references.bib`, `apa.csl`, `plantilla_scee.tex` y `paper/figures/` (300 dpi).
- `outputs/tables/` y `outputs/logs/`: tablas resumen (`.csv`/`.rds`) y registros de auditoría / `sessionInfo()`.

## 5. Verificación obligatoria antes de dar una tarea por terminada
- **Scripts de R:** Ejecuta el script en terminal desde sesión limpia (`Rscript ...`) y confirma ejecución sin errores ni warnings críticos.
- **Artículo (`.qmd`):** Verifica que todas las citas del `.bib` se resuelvan y respeta el límite máximo de 15 páginas.
- **Dashboard:** Compila el dashboard y verifica su renderizado e interactividad en el navegador antes de reportar la tarea como lista.
