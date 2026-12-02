# Elecciones presidenciales: evidencia y validación

## Alcance
Dataset curado de Elecciones Generales 2025: primera vuelta (17 de agosto) y segunda vuelta (19 de octubre). No se agregan años históricos hasta que sus cifras y denominadores sean verificadas en fuente primaria.

## Fuentes oficiales
- Acta de cómputo oficial 2025: https://web.oep.org.bo/wp-content/uploads/2025/08/ACTA-DE-COMPUTO-OFICIAL-2025.pdf
- Separata de resultados de primera vuelta: https://web.oep.org.bo/wp-content/uploads/2025/08/30-08-2025-Separata-resultados-EG2025.pdf
- Separata segunda vuelta: https://web.oep.org.bo/wp-content/uploads/2025/11/31-10-2025-separata-Revisado.pdf
- Proclamación institucional: https://web.oep.org.bo/institucional-institucional/tse-proclama-resultados-oficiales-de-la-segunda-vuelta-electoral/

## Denominadores
- Primera vuelta: 8 organizaciones suman exactamente 5.356.534 votos válidos. Los porcentajes se calculan sobre votos válidos (no emitidos ni habilitados).
- Segunda vuelta: los dos registros suman exactamente 6.404.195 votos válidos; 3.519.534 + 2.884.661. Los porcentajes son 54,96% y 45,04%.
- El comunicado institucional presenta PDC como 3.579.534 (dígitos discrepantes); la separata de resultados presenta 3.519.534, valor que coincide con el total de votos válidos al sumar LIBRE. La discrepancia queda registrada y el CSV no la oculta.
- No mezclar filas de primera y segunda vuelta para ENP/Pedersen; contienda y vuelta son claves de agrupación.

## Alianzas y nombres
Las filas de primera vuelta son organizaciones políticas/alianzas, no candidatos individuales. No se asigna un nombre de candidato cuando el documento tabulado usado para esta fila solo sustenta el resultado por organización. La segunda vuelta contiene los binomios confirmados en documentos oficiales.

## Validación
Ejecutar `Rscript tests/validate_elections.R`. Las métricas electorales deben bloquearse si falla cualquier comprobación de denominador, suma de votos, duplicación de contienda/vuelta/organización o porcentaje.
