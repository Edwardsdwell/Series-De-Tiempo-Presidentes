# QA de entrega

## Ejecutado en este entorno
- `node --check tools/scrape_politica.mjs`: OK
- `node --check app/js/vistas.js`: OK
- `node --check tools/build_atlas_snapshot.mjs`: OK
- `node --check app/data/atlas-data.js`: OK
- `npm test`: 8/8 pruebas Node aprobadas
- Validación externa de `data_raw/elecciones.csv`: 10 filas; primera vuelta 8 organizaciones suman 5.356.534 votos válidos y 100%; segunda vuelta 2 filas suman 6.404.195 y 100%; denominadores y shares coinciden.


### Orientación presidencial: alcance de las fichas
Las dimensiones económicas, sociales, institucionales, territoriales y de relaciones exteriores son síntesis cualitativas del periodo de gobierno y no escalas numéricas de ideología. Se enlazan fuentes comparables académicas, institucionales y de análisis país. Cuando una dimensión no cuenta con evidencia suficiente, se indica explícitamente; el periodo 2025–2030 se trata como mandato inicial, sin atribuir resultados de largo plazo. Partido, coalición y periodo de gobierno se mantienen como campos separados.

### Radar: métricas sin etiquetado manual
El scraper calcula tres proxies reproducibles: tasa de filtro (menciones que pasan los filtros sobre menciones RSS recibidas), completitud de evidencia (menciones con titular, URL, fecha, medio y fragmento), y cobertura de consultas (consultas exitosas/total). No se llaman precision, recall o F1 porque esas métricas requieren un conjunto de referencia etiquetado; el radar sigue siendo una herramienta de detección de menciones y no confirma candidaturas.

- Tras la ampliación de las prioridades 2 y 3: 10/10 pruebas Node aprobadas; syntax check del scraper aprobado.
