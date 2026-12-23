# Manual técnico de la plataforma LEEDUCA

Libro web (Quarto) con las fichas técnicas de las tareas de la plataforma LEEDUCA/PRELEO
(Universidad de Málaga): descripción, muestra, fiabilidad, validez, baremos y variables que influyen.

**Estado:** borrador de trabajo v0.1. Web: https://abarejo.github.io/leeduca-manual/

- Solo contiene **datos agregados** (`datos/agregados/`). Los datos individuales no salen del proyecto.
- Cómo se mantiene: ver el capítulo «Cómo se mantiene este libro» (`colaborar.qmd`).
- Generar en local: `quarto render` (necesita R con `ggplot2`, `knitr` y `rmarkdown`).

Coordinación: Pedro Javier López Pérez (pjlopez@uma.es) · Grupo LEEDUCA.

## Cuando cambian los datos (importante)

1. **Celdas pequeñas:** `python analisis/quitar_celdas_menores_10.py` antes del commit. El repositorio es público.
2. **Resultados guardados:** Quarto guarda en `_freeze/` cada capítulo y solo lo rehace si cambia el `.qmd`, no si cambian `datos/agregados/`, `figuras/` o `R/`. Por eso, del 07/12 al 23/12/2026 la web siguió mostrando cifras de octubre. Después de cambiar datos o código de R, saca de `_freeze` los capítulos afectados (o la carpeta entera), ejecuta `quarto render` y `quarto render --profile en` y sube `_freeze` en el mismo commit.
3. **PDF:** `analisis/manual_a_pdf_v2.py` (instrucciones al principio del archivo).
