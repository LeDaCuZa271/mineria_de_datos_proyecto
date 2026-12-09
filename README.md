# Proyecto Final — Minería de Datos 1 (2026): Medición de Pobreza en Bolivia con Datos Censales y Satelitales

Repositorio reproducible del proyecto final grupal (2 integrantes) de la materia **Minería de Datos 1 (2026)**, basado en la replicación y adaptación para Bolivia del estudio *"From the Census to Satellites: New Tools for Measuring Poverty in Ecuador"* (Peñafiel).

---

## 1. Objetivo del proyecto

- **Objetivo general:** `[POR DEFINIR]`
- **Objetivos específicos:** `[POR DEFINIR]`
- **Unidad territorial de análisis en Bolivia:** `[POR DEFINIR]`

---

## 2. Flujo de trabajo metodológico

- **Marco de trabajo adoptado:** `[POR DEFINIR: CRISP-DM / KDD / OSEMN]`
- **Métodos de la materia integrados:** `[POR DEFINIR]`
- **Descripción resumida de etapas:**
  1. `[POR DEFINIR]`
  2. `[POR DEFINIR]`
  3. `[POR DEFINIR]`

---

## 3. Artículo científico y revista objetivo

- **Revista objetivo:** `[POR DEFINIR]`
- **Enlace a normas para autores:** `[POR DEFINIR]`
- **Formato fuente del manuscrito:** `[POR DEFINIR: .qmd (Quarto) / .rmd (R Markdown - rticles)]`
- **Compilación final a PDF:** `[POR DEFINIR / Overleaf]` (límite máximo grupal: 15 páginas; resumen <= 250 palabras)

---

## 4. Dashboard interactivo

- **Plataforma:** `[POR DEFINIR: flexdashboard / otro]`
- **Enlace público al dashboard desplegado:** `[POR DEFINIR]`

---

## 5. Estructura del repositorio

```text
.
├── data/
│   ├── raw/            # Datos originales descargados (solo lectura; archivos pesados ignorados en Git)
│   └── processed/      # Tablas limpias, capas espaciales integradas y matriz final de modelado
├── R/                  # Scripts de R numerados por etapa y reproducibles
├── dashboard/          # Código fuente del dashboard interactivo
├── paper/              # Manuscrito (.qmd o .rmd), references.bib, plantilla de revista y figuras
├── output/
│   ├── figures/        # Figuras generadas por script
│   └── tables/         # Tablas generadas por script
├── docs/
│   └── ai_usage_log.md # Bitácora transparente de uso de herramientas de IA
├── GEMINI.md           # Reglas operativas y de reproducibilidad del workspace
└── README.md           # Documentación general y guía de reproducción
```

---

## 6. Instrucciones de reproducción

1. **Requisitos de software y paquetes:**
   - R (`>= 4.6.x`) y Quarto / R Markdown: `[POR DEFINIR lista exacta de paquetes o renv.lock]`
   - Todas las rutas del proyecto son relativas a la raíz del repositorio (vía `here::here()`) y los procedimientos estocásticos fijan semilla explícita (`set.seed(...)`).
2. **Descarga y ubicación de datos crudos (`data/raw/`):**
   - `[POR DEFINIR: fuentes oficiales, enlaces de descarga y nombres esperados de archivos]`
3. **Ejecución secuencial de scripts en `R/`:**
   - `[POR DEFINIR: ej. Rscript R/01_extraccion.R, R/02_limpieza.R, R/03_eda_features.R, R/04_modelado.R]`
4. **Generación del dashboard y del manuscrito:**
   - **Dashboard:** `[POR DEFINIR comando de compilación]`
   - **Manuscrito:** `[POR DEFINIR comando de compilación local y exportación a Overleaf]`

---

## 7. Declaración de contribuciones de autoría (Taxonomía CRediT)

| Rol CRediT | Integrante 1: `[POR DEFINIR]` | Integrante 2: `[POR DEFINIR]` |
| :--- | :---: | :---: |
| Conceptualización (*Conceptualization*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Curación de datos (*Data curation*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Análisis formal (*Formal analysis*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Adquisición de fondos (*Funding acquisition*) | `[POR DEFINIR / N/A]` | `[POR DEFINIR / N/A]` |
| Investigación (*Investigation*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Metodología (*Methodology*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Administración del proyecto (*Project administration*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Recursos (*Resources*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Software (*Software*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Supervisión (*Supervision*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Validación (*Validation*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Visualización (*Visualization*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Redacción – borrador original (*Writing – original draft*) | `[POR DEFINIR]` | `[POR DEFINIR]` |
| Redacción – revisión y edición (*Writing – review & editing*) | `[POR DEFINIR]` | `[POR DEFINIR]` |

---

## 8. Declaración y registro de uso de IA

El registro detallado de asistencia de herramientas de inteligencia artificial en código, estructuración o compilación se documenta de forma continua en [`docs/ai_usage_log.md`](docs/ai_usage_log.md) como respaldo verificable para la declaración de transparencia del artículo final.
