# Operación y gobernanza de datos BSXXII

## Roles mínimos
- **Responsable del proyecto/dataset:** mantiene esquema, diccionario, releases y decide qué fuentes pasan a curadas.
- **Revisor histórico independiente:** revisa variables de panel, codificación, fuentes y discrepancias antes de inferencia.
- **Responsable de seguridad:** verifica que secretos no se incluyan en commits, ZIPs o logs. En proyecto individual, estos roles pueden ser la misma persona, pero se registran por separado en el checklist.

## Actualización
- Ejecutar actualización de fuentes y anotar fecha, URL, alcance y versión.
- Mantener la copia original en `data_raw/`; cambios de limpieza deben reproducirse desde scripts.
- Las menciones se filtran automáticamente por país/cargo/periodo y presencia de evidencia; no se requiere llenar una muestra. La confirmación de candidatura debe venir de fuentes oficiales, no del scraper.
- No habilitar indicadores electorales si falla el validador de votos/denominadores.

## Respaldo y conservación
- Antes de cada corrida de paso 07, copiar `data_clean/bolivia_dataset.sqlite` y `app/data/atlas-data.js` a un respaldo fechado.
- Mantener al menos tres versiones recientes y una copia fuera del equipo; verificar que el archivo de respaldo pueda abrirse.
- Conservar fuentes originales y su inventario; deduplicar por hash normalizado sin borrar originales de `data_raw/`.
- Los logs se conservan como evidencia operativa, revisando que no contengan tokens, contraseñas ni datos personales innecesarios.

## Retención
- Fuentes públicas originales y evidencia de extracción: conservar mientras sean necesarias para reproducibilidad y revisión académica.
- Snapshots, tablas analíticas y logs: conservar releases etiquetadas y retirar artefactos intermedios antiguos después de confirmar respaldo.
- Credenciales: no almacenar en el ZIP, repositorio ni `.Renviron` compartido. Este proyecto SQLite no requiere credenciales PostgreSQL.

## Checklist previo a inferencia
1. Confirmar diccionario, cobertura por año y fuente.
2. Revisar de forma independiente variables históricas y discrepancias.
3. Separar observación, interpretación y variables proxy.
4. Reportar años sin cobertura como faltantes, no como cero.
5. Revisar que el tamaño del corpus por año no explique por sí solo la señal.
