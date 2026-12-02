from docx import Document
from docx.shared import Inches, Pt, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_TABLE_ALIGNMENT, WD_CELL_VERTICAL_ALIGNMENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.enum.section import WD_SECTION

OUT = r"C:\anvorguesa\BSXXII\reports\Informe_proyecto_BSXXII.docx"
FONT = "Arial"

doc = Document()
section = doc.sections[0]
section.page_width = Inches(8.5)
section.page_height = Inches(11)
section.top_margin = Inches(.72)
section.bottom_margin = Inches(.72)
section.left_margin = Inches(.78)
section.right_margin = Inches(.78)
section.header_distance = Inches(.3)
section.footer_distance = Inches(.35)

def set_font(style, size, bold=False):
    style.font.name = FONT
    style.font.size = Pt(size)
    style.font.bold = bold
    style.font.color.rgb = RGBColor(0, 0, 0)
    style._element.rPr.rFonts.set(qn("w:ascii"), FONT)
    style._element.rPr.rFonts.set(qn("w:hAnsi"), FONT)
    style._element.rPr.rFonts.set(qn("w:eastAsia"), FONT)

set_font(doc.styles["Normal"], 9.6)
doc.styles["Normal"].paragraph_format.space_after = Pt(5)
doc.styles["Normal"].paragraph_format.line_spacing = 1.06
set_font(doc.styles["Title"], 25, True)
doc.styles["Title"].paragraph_format.space_after = Pt(6)
title_style_ppr = doc.styles["Title"]._element.pPr
if title_style_ppr is not None and title_style_ppr.pBdr is not None:
    title_style_ppr.remove(title_style_ppr.pBdr)
set_font(doc.styles["Subtitle"], 11)
set_font(doc.styles["Heading 1"], 15, True)
doc.styles["Heading 1"].paragraph_format.space_before = Pt(13)
doc.styles["Heading 1"].paragraph_format.space_after = Pt(5)
doc.styles["Heading 1"].paragraph_format.keep_with_next = True
set_font(doc.styles["Heading 2"], 11, True)
doc.styles["Heading 2"].paragraph_format.space_before = Pt(7)
doc.styles["Heading 2"].paragraph_format.space_after = Pt(3)
doc.styles["Heading 2"].paragraph_format.keep_with_next = True

def force_run_font(run, size=None, bold=None):
    run.font.name = FONT
    run._element.get_or_add_rPr().rFonts.set(qn("w:ascii"), FONT)
    run._element.get_or_add_rPr().rFonts.set(qn("w:hAnsi"), FONT)
    if size is not None:
        run.font.size = Pt(size)
    run.font.color.rgb = RGBColor(0, 0, 0)
    if bold is not None:
        run.bold = bold

def p(text="", style=None, keep=False):
    par = doc.add_paragraph(style=style)
    par.add_run(text)
    for run in par.runs:
        force_run_font(run)
    if keep:
        par.paragraph_format.keep_together = True
    return par

def heading(level, text):
    h = doc.add_heading(text, level=level)
    for run in h.runs:
        force_run_font(run, bold=True)
    return h

def set_cell_borders(cell):
    tc_pr = cell._tc.get_or_add_tcPr()
    borders = tc_pr.first_child_found_in("w:tcBorders")
    if borders is None:
        borders = OxmlElement("w:tcBorders")
        tc_pr.append(borders)
    for edge in ("top", "left", "bottom", "right", "insideH", "insideV"):
        tag = "w:" + edge
        element = borders.find(qn(tag))
        if element is None:
            element = OxmlElement(tag)
            borders.append(element)
        element.set(qn("w:val"), "single")
        element.set(qn("w:sz"), "5")
        element.set(qn("w:space"), "0")
        element.set(qn("w:color"), "000000")

def table(headers, rows, widths=None, font_size=8.4):
    t = doc.add_table(rows=1, cols=len(headers))
    t.alignment = WD_TABLE_ALIGNMENT.CENTER
    t.autofit = False
    t.style = "Table Grid"
    header_cells = t.rows[0].cells
    for i, label in enumerate(headers):
        header_cells[i].text = label
    for row in rows:
        cells = t.add_row().cells
        for i, value in enumerate(row):
            cells[i].text = str(value)
    for row_i, row in enumerate(t.rows):
        if row_i == 0:
            tr_pr = row._tr.get_or_add_trPr()
            repeat = OxmlElement("w:tblHeader")
            repeat.set(qn("w:val"), "true")
            tr_pr.append(repeat)
        for i, cell in enumerate(row.cells):
            cell.vertical_alignment = WD_CELL_VERTICAL_ALIGNMENT.CENTER
            set_cell_borders(cell)
            if widths:
                cell.width = Inches(widths[i])
            for par in cell.paragraphs:
                par.paragraph_format.space_after = Pt(2)
                par.paragraph_format.space_before = Pt(2)
                par.paragraph_format.line_spacing = 1.0
                for run in par.runs:
                    force_run_font(run, font_size, bold=(row_i == 0))
    doc.add_paragraph().paragraph_format.space_after = Pt(1)
    return t

def bullet(text):
    par = doc.add_paragraph(style="List Bullet")
    par.paragraph_format.left_indent = Inches(.22)
    par.paragraph_format.first_line_indent = Inches(-.12)
    par.paragraph_format.space_after = Pt(2)
    par.add_run(text)
    for run in par.runs:
        force_run_font(run)
    return par

# Cover and executive summary
title = doc.add_paragraph(style="Title")
title.alignment = WD_ALIGN_PARAGRAPH.CENTER
title.add_run("Atlas político de Bolivia BSXXII")
for run in title.runs:
    force_run_font(run, 25, True)
subtitle = doc.add_paragraph(style="Subtitle")
subtitle.alignment = WD_ALIGN_PARAGRAPH.CENTER
subtitle.add_run("Informe integral del proyecto · 29 de noviembre de 2026")
for run in subtitle.runs:
    force_run_font(run, 11)

heading(1, "1. Portada y Resumen Ejecutivo")
heading(2, "1.1 Identificación y contexto")
p("Proyecto: BSXXII, Atlas político de Bolivia. Ubicación: C:\\anvorguesa\\BSXXII. El sistema integra un corpus documental, cronologías anuales, procesamiento en R, persistencia SQLite y una interfaz web local. Este informe describe el estado observado en la carpeta y los registros de ejecución al 29 de noviembre de 2026. La carpeta no identifica patrocinador, autor institucional ni responsables nominales.")
heading(2, "1.2 Propósito, alcance y propuesta de valor")
p("El proyecto organiza fuentes sobre la historia política boliviana desde 1825 y facilita su consulta longitudinal. La interfaz reúne series, temas, anomalías, escenarios, una tabla anual procedente del dataset formal y una tendencia histórica de partido e ideología. El modo operativo permite ejecutar el pipeline, actualizar SQLite, reconstruir el snapshot, cargar documentos y consultar un radar de titulares de prensa.")
p("Su valor principal es hacer reproducible y visible un conjunto de datos históricos local sin depender de PostgreSQL ni de servicios de pago registrados. El sistema no produce una probabilidad calibrada del próximo presidente ni identifica automáticamente candidaturas confirmadas.")
heading(2, "1.3 Síntesis de objetivos, resultados y recursos")
table(["Dimensión", "Resultado observado"], [
    ("Cobertura", "Panel anual con 202 años únicos, de 1825 a 2026."),
    ("Corpus", "8 documentos deduplicados y 10.187 oraciones en SQLite."),
    ("Política electoral", "11 registros curados de presidencias electas entre 1982 y 2025, con fuentes y notas."),
    ("Ejecución", "Los siete pasos finalizaron en la última corrida registrada; faltan votos para análisis de cuotas y ganadores."),
    ("Radar", "60 titulares guardados desde Google News RSS; la muestra contiene ruido geográfico y temático."),
    ("Recursos", "R, Node.js, SQLite, paquetes de R, equipo de cómputo e internet. No hay presupuesto ni horas documentados.")
], [1.35, 5.55])

# Problem and justification
heading(1, "2. Planteamiento del Problema y Justificación")
heading(2, "2.1 Diagnóstico y brechas")
p("La ejecución del 27 de noviembre de 2026 se detenía en el paso 03 porque no existía data_raw/elecciones.csv con cuotas de voto. Los pasos 04–06 fallaban después al depender de tablas que el paso 03 no alcanzaba a crear. Otra corrida reveló que los dos CSV cronológicos no compartían la columna source_file que el código exigía. La falta de esa columna bloqueaba la generación del panel y hacía que el dataset final pareciera ausente.")
p("La carpeta incluye seis plantillas estructuradas sin registros utilizables para resultados electorales, además de dos cronologías anuales y documentos repetidos. El radar RSS devuelve menciones sobre política y elecciones de varios países; no separa de forma fiable las candidaturas bolivianas. La clasificación ideológica requiere juicio documentado y no puede derivarse solo de titulares.")
heading(2, "2.2 Necesidad o problemática central")
p("La necesidad central es convertir fuentes heterogéneas en una base única, trazable y consultable, manteniendo separados los hechos electorales, las interpretaciones ideológicas y las señales de prensa. Sin esa separación, una ausencia de datos puede parecer un resultado, una noticia puede parecer candidatura y una etiqueta puede confundirse con evidencia objetiva.")
heading(2, "2.3 Justificación técnica, operativa o estratégica")
p("SQLite permite ejecutar el producto en una computadora local; el pipeline encadena extracción, normalización, análisis y exportación. La interfaz única reduce rutas duplicadas de uso. Los enlaces de fuentes y las notas de certeza hacen revisable la clasificación política. El sistema es útil como instrumento de exploración y priorización de investigación, siempre que sus gráficos se lean con la cobertura y los límites de cada fuente.")
heading(2, "2.4 Público objetivo, actores y beneficiarios")
p("Los usuarios previstos son investigadores de historia y ciencia política, periodistas, estudiantes, analistas de datos y operadores del repositorio. La carpeta no documenta usuarios institucionales ni asigna responsables personales. Los beneficiarios directos son quienes necesitan consultar la cronología y revisar los datos sin reconstruir manualmente el corpus.")

# Objectives
heading(1, "3. Objetivos y Alcance del Proyecto")
heading(2, "3.1 Objetivo general")
p("Construir un atlas local y reproducible que consolide fuentes sobre Bolivia desde 1825, permita analizar su evolución política y exponga con trazabilidad los datos, las estimaciones y sus límites.")
heading(2, "3.2 Objetivos específicos")
for s in [
    "Ingerir documentos y conservar texto, metadatos, deduplicación y calidad de extracción.",
    "Consolidar las cronologías anuales en un panel formal SQLite y exportable.",
    "Ejecutar análisis de series, anomalías y escenarios sin sustituir datos electorales ausentes por valores sintéticos.",
    "Exponer una serie curada de partido e ideología con fuentes, incertidumbre y contexto de régimen separado.",
    "Integrar en una vista operativa el pipeline, el dataset, la carga de fuentes y un radar de prensa para revisión humana."
]: bullet(s)
heading(2, "3.3 Alcance, entregables y límites")
table(["Entregable", "Alcance actual"], [
    ("Pipeline R", "Pasos 01–07: ingesta, pesos, panel anual, validación electoral condicional, anomalías, escenarios y formalización SQLite."),
    ("Dataset", "Base data_clean/bolivia_dataset.sqlite, CSV exportables, inventario, diccionario y validación."),
    ("Atlas", "app/index.html con vistas de historia, series, temas, anomalías, predicciones, método y operación."),
    ("Tendencia política", "Frecuencia ponderada por recencia de partido e ideología a partir de 11 presidencias electas; no es un modelo de victoria."),
    ("Radar", "Captura de titulares RSS con medio, fecha, enlace y advertencia de revisión. No confirma candidaturas ni infiere ideología.")
], [1.5, 5.4])
p("El alcance no incluye una base completa de resultados por partido y elección, encuestas, un registro exhaustivo de candidatos, una taxonomía ideológica consensuada, identificación automática de personas, publicación en internet ni una validación histórica independiente de todas las fuentes.")
heading(2, "3.4 Supuestos, restricciones y exclusiones")
p("Se asume que las fuentes locales son las versiones a procesar y que las URLs se pueden consultar. Los datos de cuota electoral no se generan si falta la tabla verificada. Los CSV de plantilla no se interpretan como observaciones. La clasificación ideológica es una interpretación atribuida a fuentes, no un hecho de medición directa. La salida del scraper depende de Google News RSS y de conectividad. Se excluyen estimaciones de causalidad y pronósticos electorales calibrados.")

# Methodology
heading(1, "4. Marco Metodológico y Enfoque de Solución")
heading(2, "4.1 Metodología")
p("El flujo parte de archivos en data_raw. El paso 01 extrae y limpia documentos, conserva procedencia y elimina duplicados; el 02 pondera hechos y gestiones; el 03 construye el panel anual y señales temporales; el 04 valida ganadores solo si hay votos; el 05 calcula anomalías; el 06 genera escenarios y una tendencia política histórica; el 07 formaliza tablas y exportaciones SQLite. El constructor Node lee SQLite y actualiza app/data/atlas-data.js. El scraper consulta tres búsquedas RSS, deduplica URLs y guarda un snapshot JSON.")
p("La comparación temporal se apoya en dos CSV cronológicos con frontera común en 1925. La tabla de orientación presidencial proviene de un CSV curado con fuentes, notas y certeza. La ponderación ideológica del navegador usa vida media de 12 años: expresa recencia relativa de precedentes presidenciales, no probabilidad estadística de ganar.")
heading(2, "4.2 Arquitectura o estructura")
table(["Capa", "Componentes y función"], [
    ("Fuentes", "PDF, DOC/DOCX, JSON, cronologías anuales, plantillas estructuradas, tabla de orientación y RSS público."),
    ("Procesamiento", "Scripts R 00–08; Plumber expone API local y callr ejecuta el pipeline en segundo plano."),
    ("Persistencia", "SQLite: documentos, oraciones, panel anual, notas, registros estructurados, orientación y catálogo."),
    ("Publicación local", "Node construye el snapshot JavaScript; HTML, CSS y JavaScript muestran el Atlas y llaman a la API."),
    ("Actualización de prensa", "tools/scrape_politica.mjs guarda menciones en app/data/candidatos-potenciales.json.")
], [1.35, 5.55])
heading(2, "4.3 Herramientas, tecnologías, datos y recursos")
p("El proyecto utiliza R 4.6.12 en el entorno observado, Node.js 22.16.0, SQLite, Plumber, callr y JavaScript sin paquetes adicionales para el scraper. El pipeline usa, entre otros, DBI/RSQLite, readr, dplyr, tidyr, purrr, ggplot2, pdftools, officer, readtext y quanteda. Las rutas son locales; la actualización de noticias requiere internet. No hay infraestructura PostgreSQL ni Docker en la ruta principal.")
heading(2, "4.4 Criterios de calidad, validación y evaluación")
p("Los criterios verificables son: rango y unicidad anual, conteos de documentos y oraciones, ejecución de pasos sin excepciones, persistencia en SQLite, reconstrucción del snapshot y conservación de URL y fecha para cada mención. La validación de calidad del panel registra 202 filas, cero años duplicados, 8 documentos y 10.187 oraciones. La ausencia de errores de pipeline no equivale a verificación histórica independiente. No se encontró una suite automatizada ni métricas formales de precisión del scraper.")

# Results
heading(1, "5. Desarrollo y Resultados")
heading(2, "5.1 Fases y avances")
table(["Fecha registrada", "Hito y evidencia"], [
    ("27 nov 2026", "Ejecución inicial: el paso 03 falló por ausencia de elecciones.csv; los pasos 04–06 fallaron por dependencias faltantes."),
    ("29 nov 2026, 02:14", "La corrida reprodujo un fallo por source_file ausente en la unión de cronologías."),
    ("29 nov 2026, 02:15", "La corrida de los siete pasos finalizó. El paso 03 conservó el panel sin cuotas de voto; 04 omitió validación de ganadores; 05 y 06 finalizaron con advertencias de cobertura."),
    ("29 nov 2026, 02:16", "Snapshot reconstruido desde SQLite: 202 años, 8 documentos y 11 clasificaciones políticas.")
], [1.55, 5.35])
p("El código actual reúne Operación en app/index.html y convierte app/clasico.html en redirección. Al seleccionar también el paso 07, la interfaz espera el cierre del pipeline y solicita reconstruir el snapshot. La última corrida registrada se ejecutó desde Rscript; no consta una prueba de extremo a extremo de los controles desde un navegador.")
heading(2, "5.2 Resultados, análisis y hallazgos")
p("La base final contiene 13 tablas, entre ellas annual_panel, documents, sentences, electoral_events y presidential_orientation. El panel cubre 1825–2026 sin años duplicados. Se guardaron 8 documentos y 10.187 oraciones. El análisis anual detectó seis anomalías con la configuración registrada; el informe del pipeline indicó varianza PCA de 0,69 y ningún caso coincidente entre los dos métodos. Con ocho documentos, el modelo de anomalías documental se omitió por tamaño insuficiente.")
p("La serie política incluye 11 resultados electorales desde 1982 hasta 2025. La fila 2025 identifica a Rodrigo Paz y al PDC; la clasificación de centroderecha tiene certeza media y una nota que advierte que otras fuentes describen una posición centrista. El TSE proclamó oficialmente la victoria del binomio del PDC en la segunda vuelta de 2025 [R1]; CRS clasifica al PDC de Paz como de centroderecha [R3]. El resultado de 2025 es un hecho electoral ya observado, no una predicción del modelo.")
p("La salida RSS tiene 60 menciones y cero consultas fallidas en la captura revisada. La muestra incluye resultados no pertinentes a candidaturas bolivianas, por ejemplo noticias de elecciones de Colombia y Brasil y una noticia municipal de Lima. Por tanto, el radar sirve para revisión inicial, pero su precisión geográfica no está validada.")
heading(2, "5.3 Demostración o casos de uso")
for s in [
    "Actualizar el corpus: abrir Operación, cargar archivos admitidos, seleccionar los pasos 01–07, revisar el registro y consultar el panel anual en Método.",
    "Explorar precedentes políticos: abrir Predicciones, revisar las frecuencias ponderadas, desplegar la tabla de presidentes y seguir los enlaces de elección y clasificación.",
    "Buscar señales de candidaturas: ejecutar Actualizar radar, abrir cada noticia y verificar nombre, país, partido y candidatura con fuentes primarias antes de incorporarlos como datos.",
    "Actualizar SQLite o reconstruir el snapshot por separado desde los controles operativos cuando ya existen los resultados del pipeline."
]: bullet(s)
heading(2, "5.4 Comparativa frente a expectativas o línea base")
table(["Expectativa o línea base", "Estado actual"], [
    ("Pipeline completo", "De fallar por tablas faltantes pasó a completar los siete pasos; los análisis electorales siguen condicionados a datos de voto."),
    ("Mostrar dataset definitivo", "El snapshot se genera desde annual_panel de SQLite y muestra 202 registros; la interfaz lo refresca tras una ejecución que incluye paso 07."),
    ("Ver tendencias políticas", "Disponible como frecuencia histórica ponderada y trazable; no estima quién ganará la próxima elección."),
    ("Web scraping de candidatos", "Disponible como radar RSS de titulares; aún tiene falsos positivos geográficos y no extrae ni verifica candidaturas."),
    ("Una sola aplicación", "Disponible en una vista integrada; el archivo clásico redirige al modo Operación.")
], [2.15, 4.75])

# Planning
heading(1, "6. Planificación, Cronograma y Recursos")
heading(2, "6.1 Cronograma e hitos")
p("Los archivos y logs acreditan el diagnóstico y la corrección durante el 27–29 de noviembre de 2026. No existe un plan previo con fechas comprometidas; por ello, la tabla refleja hitos observados, no duración contractual ni cumplimiento de fechas objetivo.")
table(["Hito", "Fecha acreditada", "Estado"], [
    ("Diagnóstico de fallos del pipeline", "27 nov 2026", "Concluido"),
    ("Corrección de ausencia de source_file y modo sin votos", "29 nov 2026", "Concluido en código"),
    ("Corrida secuencial de pasos 01–07", "29 nov 2026", "Concluida con advertencias"),
    ("Reconstrucción del snapshot desde SQLite", "29 nov 2026", "Concluida"),
    ("Validación de precisión del scraper y prueba integral de UI", "Pendiente", "No acreditada")
], [3.25, 1.5, 2.15])
heading(2, "6.2 Roles, responsabilidades y equipo")
table(["Función", "Responsabilidad", "Asignación en carpeta"], [
    ("Propietario del proyecto", "Priorizar alcance, custodiar cambios y aprobar uso público.", "No identificado"),
    ("Curación histórica y electoral", "Validar fuentes, hechos electorales, partidos y etiquetas ideológicas.", "No identificado; datos en CSV"),
    ("Desarrollo y operación", "Mantener R/Node/interfaz, ejecutar pipeline, revisar logs y copias de seguridad.", "No identificado nominalmente"),
    ("Revisión independiente", "Auditar cifras, enlaces, sesgos y calidad del scraper.", "No identificado")
], [1.55, 3.8, 1.55])
heading(2, "6.3 Presupuesto o estimación de recursos")
p("No hay presupuesto, tarifas ni horas de trabajo en el repositorio; no es posible calcular costo total ni esfuerzo con rigor. La ejecución observada usa software local y componentes de código abierto; no se registra un servicio de pago. Deben contabilizarse aparte tiempo de curación, equipo, almacenamiento, electricidad, conectividad y mantenimiento. Google News RSS depende de disponibilidad externa y no tiene SLA documentado para este uso.")

# Risks
heading(1, "7. Gestión de Riesgos y Limitaciones")
heading(2, "7.1 Riesgos")
table(["Riesgo", "Efecto posible"], [
    ("Cuotas electorales ausentes", "No se pueden calcular cuotas, ganadores, fragmentación ni simulación partidaria."),
    ("Etiquetas ideológicas discutibles", "Una clasificación puede simplificar partidos heterogéneos o coaliciones; confundirla con certeza objetiva."),
    ("Ruido y cambio en RSS", "Noticias de otros países, cargos no presidenciales, duplicados o cambios del proveedor degradan el radar."),
    ("Corpus pequeño y duplicado", "Ocho documentos únicos no sostienen inferencia documental amplia; rutas con caracteres especiales pueden fallar."),
    ("Cobertura desigual de cronologías", "Las fuentes cubren columnas y periodos de manera diferente; los valores ausentes no significan cero."),
    ("Pérdida o desactualización", "SQLite, CSV y snapshot pueden divergir si no se ejecuta el flujo completo o no hay respaldos.")
], [2.1, 4.8])
heading(2, "7.2 Mitigación y contingencia")
for s in [
    "Mantener cuotas y ganadores deshabilitados mientras no exista un registro electoral con fuente por elección; importar el cómputo oficial OEP y validar suma de votos, denominador, vuelta y alianzas.",
    "Conservar fuente, nota y certeza en cada clasificación; distinguir ideología, partido, régimen de acceso y comportamiento de coalición.",
    "Filtrar el RSS por país, elección, cargo y periodo; extraer candidatos como propuestas no confirmadas y medir precisión sobre una muestra revisada manualmente.",
    "Normalizar nombres de archivo, deduplicar por hash antes de ingesta y conservar un inventario de fuentes en SQLite.",
    "Respaldar SQLite y snapshots antes de actualizaciones; reconstruir snapshot solo después del paso 07 y verificar conteos.",
    "Registrar pruebas del API y del flujo en navegador además de la ejecución por consola."
]: bullet(s)
heading(2, "7.3 Limitaciones actuales")
p("El panel anual es descriptivo y sus fuentes no tienen cobertura homogénea. La clasificación presidencial tiene 11 filas, no una historia completa de todos los mandatos o coaliciones. No hay data_raw/elecciones.csv con cuotas verificadas; aunque el resultado de 2025 se registra en orientación presidencial, el análisis de votos sigue vacío. El estimador de ideología es un resumen ponderado de precedentes, sin encuestas, calibración ni validación fuera de muestra. El scraper registra titulares, no personas ni candidaturas confirmadas; se observó ruido internacional. La corrida completa se verificó por consola, pero no se documentó una prueba de navegador de inicio a fin.")

# Conclusions
heading(1, "8. Conclusiones y Líneas Futuras")
heading(2, "8.1 Conclusiones generales")
p("BSXXII ya integra ingestión, análisis histórico, SQLite y una interfaz local con herramientas de operación. El error que impedía mostrar el panel definitivo se corrigió y el snapshot actual contiene los 202 años del dataset formal. La parte política ofrece una lectura histórica atribuida a fuentes, no una predicción automática de futuros presidentes. El radar RSS está implementado, pero debe tratarse como señal exploratoria por su ruido actual.")
heading(2, "8.2 Cumplimiento de objetivos e impacto")
p("Se cumplen los objetivos técnicos de ejecutar los siete pasos, conservar el panel anual en SQLite, reconstruir el snapshot y reunir la operación en una sola vista. Se cumple parcialmente el objetivo de estudiar tendencias de partido e ideología: hay 11 antecedentes curados y una ponderación por recencia, pero no un modelo de candidatura/resultado electoral. El scraping funciona como captura de titulares, no como censo fiable de candidatos. El impacto inmediato es mejorar acceso y trazabilidad; el impacto analítico depende de completar las fuentes y validar resultados.")
heading(2, "8.3 Recomendaciones y trabajo futuro")
for s in [
    "Prioridad 1: construir elecciones.csv desde resultados oficiales OEP por contienda, candidato/partido, votos válidos, porcentaje, vuelta y enlaces; validar denominadores y casos de elección congresal.",
    "Prioridad 2: corregir el scraper para Bolivia y elecciones presidenciales futuras; resolver enlaces, extraer nombres con evidencia y medir precisión/recall con revisión humana.",
    "Prioridad 3: ampliar la ficha ideológica con más fuentes comparables, dimensiones y desacuerdos; separar periodos de gobierno del partido y la coalición.",
    "Prioridad 4: elaborar pruebas automatizadas para 01–07, endpoints API, actualización snapshot y cargas de archivos; probar la UI en un navegador.",
    "Prioridad 5: normalizar nombres y hashes del corpus, documentar propietarios, calendario de actualización, respaldo y política de conservación.",
    "Prioridad 6: publicar un diccionario de calidad, cobertura por año y notas de fuente en el Atlas; revisar de forma independiente las variables históricas antes de inferencias."
]: bullet(s)

# References and annexes
heading(1, "9. Referencias y Anexos")
heading(2, "9.1 Referencias")
references = [
    "[R1] Órgano Electoral Plurinacional. TSE proclama resultados oficiales de la segunda vuelta electoral. 27 de octubre de 2025. https://web.oep.org.bo/institucional-institucional/tse-proclama-resultados-oficiales-de-la-segunda-vuelta-electoral/",
    "[R2] International IDEA. La política por dentro: cambios y continuidades en las organizaciones políticas de los países andinos. https://www.idea.int/publications/catalogue/la-politica-por-dentro-cambios-y-continuidades-en-las-organizaciones?lang=es",
    "[R3] Congressional Research Service. Bolivia: Current Issues, U.S. Relations, and Options for the 119th Congress. R48767, 17 de diciembre de 2025. https://www.everycrsreport.com/reports/R48767.html",
    "[R4] Órgano Electoral Plurinacional. Atlas Electoral de Bolivia, tomo I, capítulos I–II. https://web.oep.org.bo/wp-content/uploads/2017/03/Atlas_Electoral_tomo-I_Cap_I-II.pdf",
    "[R5] BSXXII. data_raw/07_orientacion_presidencial.csv: clasificación de partido, ideología, régimen electoral, certeza, nota y fuentes consultadas.",
    "[R6] BSXXII. data_raw/serie_anual_Bolivia_1825_1925.csv y data_raw/serie_anual_Bolivia_1925_2026.csv: fuentes del panel anual.",
    "[R7] BSXXII. outputs/logs/pipeline.log y outputs/tables/validacion_dataset.csv: evidencia de corridas y controles de cobertura del 29 de noviembre de 2026.",
    "[R8] BSXXII. README.md; R/03_series_tiempo_partidos.R; R/06_predicciones.R; R/08_dataset_formal.R; tools/scrape_politica.mjs; tools/build_atlas_snapshot.mjs; app/index.html.",
    "[R9] Google News RSS. Proveedor consultado por tools/scrape_politica.mjs; los resultados almacenados son referencias de prensa y deben abrirse y verificarse individualmente. https://news.google.com/"
]
for ref in references:
    par = doc.add_paragraph()
    par.paragraph_format.left_indent = Inches(.18)
    par.paragraph_format.first_line_indent = Inches(-.18)
    par.paragraph_format.space_after = Pt(4)
    par.add_run(ref)
    for run in par.runs:
        force_run_font(run, 8.8)
heading(2, "9.2 Anexos: tablas, diagramas, código, fichas o evidencias")
p("Anexo A. Esquema de flujo. Las flechas indican dependencia y no una equivalencia entre fuente e interpretación.")
table(["Origen", "Transformación", "Salida consultable"], [
    ("Documentos y cronologías en data_raw", "R pasos 01–03; normalización y panel", "outputs/tables; series y notas"),
    ("Tabla curada de orientación y resultados oficiales", "R pasos 06–07; ponderación histórica y persistencia", "SQLite presidential_orientation; Atlas Predicciones"),
    ("SQLite y tablas analíticas", "tools/build_atlas_snapshot.mjs", "app/data/atlas-data.js"),
    ("Google News RSS", "tools/scrape_politica.mjs; deduplicación URL", "app/data/candidatos-potenciales.json; revisión manual")
], [2.0, 2.8, 2.1])
p("Anexo B. Evidencias cuantitativas del snapshot y del dataset formal.")
table(["Control", "Valor", "Lectura"], [
    ("Panel anual", "202 filas; 1825–2026", "Cobertura del snapshot"),
    ("Años duplicados", "0", "Control correcto en CSV de validación"),
    ("Documentos / oraciones", "8 / 10.187", "Corpus tras deduplicación"),
    ("Orientación presidencial", "11 registros", "1982–2025; varias filas son reelecciones"),
    ("Radar RSS", "60 menciones; 0 consultas fallidas", "Captura revisada; precisión insuficiente"),
    ("Cuotas de voto por elección", "No disponibles", "No correr métricas electorales ni Monte Carlo")
], [2.15, 1.7, 3.05])
p("Anexo C. Operación: source(\"iniciar_interfaz.R\"); pipeline: Rscript run_pipeline.R --pasos=1,2,3,4,5,6,7; radar: node tools/scrape_politica.mjs; snapshot: node tools/build_atlas_snapshot.mjs. La lectura ideológica conserva fuente y certeza; dictadura/de facto queda separada como régimen. La ficha PDC 2025 señala la incertidumbre de su etiqueta.")

# Footer with centered page number field.
footer = section.footer.paragraphs[0]
footer.alignment = WD_ALIGN_PARAGRAPH.CENTER
run = footer.add_run("BSXXII · Informe de proyecto · ")
force_run_font(run, 8)
field = OxmlElement("w:fldSimple")
field.set(qn("w:instr"), "PAGE")
footer._p.append(field)

doc.core_properties.title = "Atlas político de Bolivia BSXXII Informe de proyecto"
doc.core_properties.subject = "Estado, resultados, metodología y líneas futuras del proyecto BSXXII"
doc.core_properties.author = ""
doc.core_properties.keywords = "Bolivia, atlas político, SQLite, pipeline, análisis histórico"
doc.save(OUT)
print(OUT)
