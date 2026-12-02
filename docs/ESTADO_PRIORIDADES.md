# Estado de prioridades

- **P1 — Parcial, dataset y validación listos:** resultados 2025 primera y segunda vuelta. La serie histórica electoral completa queda pendiente; métricas de sistema de partidos usan solo primera vuelta y deben evitar comparar contiendas con denominadores distintos.
- **P2 — Parcial, scraper mejorado:** filtra Bolivia, presidencia y periodo; guarda titular/fragmento/URL. Se eliminó la dependencia de muestra manual; ahora se reportan proxies operativos automáticos, no precision/recall/F1 reales.
- **P3 — Parcial, estructura ampliada:** separa tipo de entidad, coalición, periodo, ejes programáticos y desacuerdo; dimensiones temáticas nuevas siguen marcadas por verificar y no se presentan como puntuaciones factuales.
- **P4 — Parcial:** tests de contratos Node y prueba Playwright configurada; no se ejecutó E2E ni API con servidor vivo. Los tests R no se ejecutaron porque R/Rscript no está disponible en este entorno.
- **P5 — Parcial:** hash normalizado añadido al proceso de ingesta y esquema SQLite con migración; `.Renviron` retirado y excluido. No se inspeccionó historial git ni se pudo rotar credenciales externas; el ZIP no contiene `.git`.
- **P6 — Implementado en interfaz:** diccionario con cobertura y cautelas por variable; revisión independiente histórica continúa siendo requisito metodológico, no una validación automatizable.


### Orientación presidencial: alcance de las fichas
Las dimensiones económicas, sociales, institucionales, territoriales y de relaciones exteriores son síntesis cualitativas del periodo de gobierno y no escalas numéricas de ideología. Se enlazan fuentes comparables académicas, institucionales y de análisis país. Cuando una dimensión no cuenta con evidencia suficiente, se indica explícitamente; el periodo 2025–2030 se trata como mandato inicial, sin atribuir resultados de largo plazo. Partido, coalición y periodo de gobierno se mantienen como campos separados.

### Radar: métricas sin etiquetado manual
El scraper calcula tres proxies reproducibles: tasa de filtro (menciones que pasan los filtros sobre menciones RSS recibidas), completitud de evidencia (menciones con titular, URL, fecha, medio y fragmento), y cobertura de consultas (consultas exitosas/total). No se llaman precision, recall o F1 porque esas métricas requieren un conjunto de referencia etiquetado; el radar sigue siendo una herramienta de detección de menciones y no confirma candidaturas.


- **Validación adicional tras esta actualización:** 10/10 pruebas Node aprobadas; `node --check tools/scrape_politica.mjs` aprobado. La ejecución de scraper contra RSS y E2E con navegador no se realizó aquí.

## Correcciones de ingesta y minería (2026-11-29)
- La ingesta filtra carpetas de salidas/reportes/caché y archivos de resultados de minería, SQLite y snapshots.
- Se validan rutas vacías o inexistentes antes de abrir documentos.
- IDs de documento usan hash normalizado con longitud mayor; la minería asigna nombres únicos a cada oración.
- Monte Carlo verifica que existan valores válidos de volatilidad/entrantes y cuotas previas antes de muestrear.
- Atlas añade menú didáctico “Minería de carbón” con flujo, parámetros, TF-IDF, tono, políticas y guía de exposición.
