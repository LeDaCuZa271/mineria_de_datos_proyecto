# Reglas del Workspace — Proyecto Final Minería de Datos 1 (Bolivia)

## 1. Contexto y rol de Antigravity
- Este repositorio aloja el proyecto final grupal (2 integrantes) de Minería de Datos 1 (2026), basado en la replicación y adaptación a Bolivia del paper "From the Census to Satellites: New Tools for Measuring Poverty in Ecuador" (Peñafiel).
- El diseño metodológico, la interpretación económica y la revisión conceptual se deciden fuera de este IDE. Tu rol aquí es **implementar, ejecutar, depurar, estructurar y verificar reproducibilidad** siguiendo exactamente el plan aprobado para cada fase.

## 2. Decisiones del proyecto (actualizar tras cerrar Fase 0)
- **Flujo de trabajo:** [POR DEFINIR: CRISP-DM / KDD / OSEMN]
- **Unidad territorial en Bolivia:** [POR DEFINIR: ej. municipios]
- **Formato del artículo:** [POR DEFINIR: .qmd (Quarto) o .rmd (R Markdown / rticles)]
- **Revista objetivo:** [POR DEFINIR]
- **Plataforma del dashboard:** [POR DEFINIR: flexdashboard / otro]
- **Métodos de la materia integrados:** [POR DEFINIR: ej. PCA, Clustering jerárquico/k-means, imputación, validación]

## 3. Reglas innegociables (cero supuestos y cero penalidades)
1. **No inventes datos, cifras ni citas:** Nunca simules resultados, nunca fabriques métricas en tablas ni agregues entradas a `references.bib` sin verificar la fuente exacta. Si falta un archivo o credencial, detente y pregúntame.
2. **Prohibido romper alcance:** Edita únicamente los archivos indicados para la tarea actual. No borres datos crudos en `data/raw/` ni alteres scripts de fases ya aprobadas sin pedir confirmación.
3. **Reproducibilidad estricta en R:**
   - Usa exclusivamente **rutas relativas** desde la raíz del proyecto (preferiblemente con `here::here()`). Nunca escribas rutas absolutas de Windows (`C:\...`).
   - Fija semillas explícitas (`set.seed(...)`) en todo procedimiento con aleatoriedad (muestreo, k-means, validación cruzada, Boruta/Random Forest).
   - Separa los scripts por etapa numérica en `R/` (ej. `01_extraccion.R`, `02_limpieza.R`, `03_eda_features.R`, `04_modelado.R`).
4. **Blindaje de entregables y límites de la rúbrica:**
   - El artículo final en modalidad grupal NO puede exceder **15 páginas** (resumen <= 250 palabras) y debe incluir declaración de contribuciones CRediT y archivo `.bib` sin referencias rotas.
   - El `README.md` debe contener: descripción reproducible del flujo, enlace público al dashboard, revista objetivo y enlace a sus normas para autores.
   - Mantén un registro breve en `docs/ai_usage_log.md` cada vez que se use asistencia de IA en scripts o compilación, para redactar la declaración transparente de uso de IA.
5. **Control de Git y trabajo en equipo:**
   - Nunca hagas `git push`, `git reset --hard` ni mezcles commits automáticamente sin mi aprobación explícita.
   - Propón cambios pequeños y ordenados para que ambos integrantes mantengan commits claros y trazables en GitHub.

## 4. Estructura estándar del repositorio
- `data/raw/`: datos originales descargados (solo lectura; ignorar archivos pesados en `.gitignore` y documentar su descarga).
- `data/processed/`: tablas limpias, capas espaciales integradas y matriz final de modelado.
- `R/`: scripts numerados y reproducibles en R.
- `dashboard/`: código fuente del dashboard interactivo.
- `paper/`: manuscrito (`.qmd` o `.rmd`), `references.bib`, plantilla de revista y figuras exportadas.
- `output/figures/` y `output/tables/`: salidas reproducibles generadas por script.
- `docs/`: bitácora de uso de IA (`ai_usage_log.md`) y notas metodológicas.

## 5. Verificación obligatoria antes de dar una tarea por terminada
- **Scripts de R:** Ejecuta el script en terminal desde sesión limpia (`Rscript ...`) y confirma ejecución sin errores ni warnings críticos.
- **Artículo (`.qmd` / `.rmd`):** Compila el documento completo, verifica que todas las citas del `.bib` se resuelvan y reporta el número exacto de páginas generadas.
- **Dashboard:** Compila el dashboard y verifica su renderizado e interactividad en el navegador antes de reportar la tarea como lista.