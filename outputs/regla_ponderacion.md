# Regla de ponderación factual (auditable)

`peso = w_tipo × w_fuente × magnitud × decaimiento × respaldo`

- **w_tipo**: hecho/acto, consecuencia documentada o discurso (el discurso pesa poco y NO entra en `peso_factual`).
- **w_fuente**: confiabilidad documental según `fuente_tipo`.
- **magnitud**: 1 + log10(1 + mayor cifra citada)/2, tope 3 (se excluyen años).
- **decaimiento**: exp(-0.010 × años entre el evento y el documento que lo registra).
- **respaldo**: min(2.5, 1 + ln(n° de documentos distintos para la misma gestión-eje-año)).

El peso mide magnitud documentada, no valor moral. El tono léxico se reporta por separado.

Pesos vigentes:
- hecho_acto: 1
- consecuencia_documentada: 1.2
- discurso: 0.3
- decreto: 1
- acta: 1
- ley: 1
- cronica: 0.7
- analisis_historico: 0.6
- ensayo: 0.5
- programa_gobierno: 0.4
- otro: 0.5
