# Dataset formal BSXXII

## Archivo principal
`bolivia_dataset.sqlite` (SQLite 3). Se abre con cualquier visor SQLite o desde R mediante DBI/RSQLite.

## Tablas
- `source_files`: inventario de archivos en `data_raw` (nombre, ruta, tipo, tamaño, fecha).
- `documents`: seis documentos Word extraídos como texto para consulta, con MD5 del texto y longitud. Al ejecutar paso 01, la tabla se actualiza con el corpus procesado y metadatos.
- `sentences`: estructura preparada para oraciones, año detectado, texto normalizado, tokens y stems; se llena al ejecutar paso 01.
- `annual_panel`: panel anual consolidado 1825–2026 (202 años únicos), combinando las dos series entregadas. Se mantienen indicadores provenientes de sus archivos originales; no se presume que todos los indicadores estén disponibles en todos los años.
- `annual_event_notes`: notas de eventos separadas del panel para facilitar consultas.
- `electoral_events`, `economic_fiscal`, `social_conflicts`, `source_catalog`, `territorial_demographic`, `macro_shocks`: tablas tipadas para los datasets estructurados, actualmente vacías porque sus CSV son plantillas sin registros.
- `structured_records`: copia JSON trazable de registros estructurados cargados.

## Archivos de salida
`outputs/tables/`: panel anual, diccionario de datos, validación, inventario de fuentes y exportaciones CSV de las tablas.


