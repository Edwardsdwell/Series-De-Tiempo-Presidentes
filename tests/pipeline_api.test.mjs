import test from 'node:test';import assert from 'node:assert/strict';import fs from 'node:fs';import path from 'node:path';const root=path.resolve(import.meta.dirname,'..');
test('pipeline steps 01–08 and text mining module exist',()=>{for(let i=1;i<=9;i++){const f=path.join(root,'R',String(i).padStart(2,'0')+(i===9?'_mineria_textual.R':i===8?'_dataset_formal.R':i===7?'_api.R':i===6?'_predicciones.R':i===5?'_anomalias_gmm_lof.R':i===4?'_ganadores_esperados_vs_reales.R':i===3?'_series_tiempo_partidos.R':i===2?'_extraccion_gestiones_pesos.R':'_ingesta_preprocesamiento.R'));assert.ok(fs.existsSync(f),`missing ${f}`)}const run=fs.readFileSync(path.join(root,'run_pipeline.R'),'utf8');assert.match(run,/`8` = function\(s\) paso_08\(\)/);assert.match(run,/08 minería de texto/)});
test('API defines expected endpoint routes',()=>{const s=fs.readFileSync(path.join(root,'R/07_api.R'),'utf8');for(const route of ['/api/estado','/api/ejecutar','/api/logs','/api/subir','/api/tabla','/api/dataset/construir','/api/politica/actualizar','/api/atlas/reconstruir'])assert.ok(s.includes(route),route)});
test('snapshot parses and contains years',()=>{const s=fs.readFileSync(path.join(root,'app/data/atlas-data.js'),'utf8').replace(/^window\.ATLAS\s*=\s*/,'').replace(/;\s*$/,'');const a=JSON.parse(s);assert.ok(Array.isArray(a.anios)&&a.anios.length>0)});
test('upload handler sanitizes path names',()=>{const s=fs.readFileSync(path.join(root,'R/07_api.R'),'utf8');assert.match(s,/basename\(gsub/);assert.match(s,/writeBin/)});
test('atlas snapshot builder uses temp file and atomic rename',()=>{const s=fs.readFileSync(path.join(root,'tools/build_atlas_snapshot.mjs'),'utf8');assert.match(s,/\.tmp/);assert.match(s,/renameSync/)});
test('electoral file has data and denominator fields',()=>{const p=path.join(root,'data_raw/elecciones.csv');assert.ok(fs.existsSync(p));const s=fs.readFileSync(p,'utf8');for(const h of ['contienda','votos','votos_validos','porcentaje','vuelta','fuente'])assert.ok(s.includes(h))});
test('scraper includes country, office and period filters',()=>{const s=fs.readFileSync(path.join(root,'tools/scrape_politica.mjs'),'utf8');assert.match(s,/isBolivia/);assert.match(s,/isPresidential/);assert.match(s,/inPeriod/);assert.match(s,/evidencia/)});

test('atlas method view includes a variable dictionary',()=>{const h=fs.readFileSync(path.join(root,'app/index.html'),'utf8');const j=fs.readFileSync(path.join(root,'app/js/vistas.js'),'utf8');assert.ok(h.includes('atlasDiccionario'));assert.ok(j.includes('diccionario = ['));});

test('scraper validation is automated and does not require manual-review CSV',()=>{const s=fs.readFileSync(path.join(root,'tools/scrape_politica.mjs'),'utf8');assert.match(s,/validacion_automatica_por_reglas/);assert.match(s,/requiere_revision_manual: false/);assert.match(s,/completitud_evidencia_proxy/);assert.match(s,/NO son precision, recall ni F1/);assert.ok(!fs.existsSync(path.join(root,'tests/scraper_manual_review.csv')))});
test('presidential orientation has comparative dimensions and disagreement notes',()=>{const rows=JSON.parse(fs.readFileSync(path.join(root,'app/data/orientacion-presidencial.json'),'utf8'));assert.ok(rows.length>=10);for(const r of rows)for(const k of ['economia','social','institucional','territorial','relaciones_exteriores','fuentes_comparables','desacuerdo_explicito'])assert.ok(String(r[k]||'').trim().length>0,`${r.anio}: ${k}`)});

test('text extraction tab has TF-IDF, frequency and sentiment tables',()=>{const h=fs.readFileSync(path.join(root,'app/index.html'),'utf8');const j=fs.readFileSync(path.join(root,'app/js/mineria-texto.js'),'utf8');const d=fs.readFileSync(path.join(root,'app/data/mineria-texto-data.js'),'utf8');for(const id of ['mineriaTfidf','mineriaFrecuencia','mineriaAnual','mineriaDocumentos','mineriaMuestrasNegativas','mineriaMuestrasPositivas','mineriaClasificaciones','mineriaLexico'])assert.ok(h.includes(id),id);assert.match(j,/download/);assert.match(j,/data-mining-tab/);assert.match(d,/MINERIA_TEXTUAL/);const payload=JSON.parse(d.replace(/^window\.MINERIA_TEXTUAL\s*=\s*/,'').replace(/;\s*$/,''));assert.ok(payload.tfidf.length>0);assert.ok(payload.frecuencia.length>0);assert.ok(payload.sentimientoAnual.length>0);assert.ok(payload.lexico.length>0)});

test('didactic Mining of Coal menu explains preprocessing, parameters, TF-IDF and policies', () => {
  const html = fs.readFileSync(new URL('../app/index.html', import.meta.url), 'utf8');
  assert.match(html, /data-view="carbon"[^>]*>Minería de carbón/i);
  assert.match(html, /id="carbon"/);
  assert.match(html, /Preprocesamiento, paso a paso/);
  assert.match(html, /TF-IDF sin misterio/);
  assert.match(html, /Políticas de calidad y trazabilidad/);
  assert.match(html, /Monte Carlo/);
});

test('orchestrator blocks downstream stale results after failures',()=>{const run=fs.readFileSync(path.join(root,'run_pipeline.R'),'utf8');const utils=fs.readFileSync(path.join(root,'R/00_utils.R'),'utf8');assert.match(run,/dependencias/);assert.match(run,/fallidos/);assert.match(run,/evita usar resultados antiguos/);assert.match(utils,/safe_step/);assert.match(utils,/TRUE/);assert.match(utils,/FALSE/)});

test('API limits upload size, file types, overwrites and log tail size',()=>{
  const s=fs.readFileSync(path.join(root,'R/07_api.R'),'utf8');
  assert.match(s,/MAX_UPLOAD_BYTES <- 25 \* 1024\^2/);
  assert.match(s,/EXTENSIONES_PERMITIDAS/);
  assert.match(s,/file\.exists\(dest\)/);
  assert.match(s,/tail_log\(f, n\)/);
  assert.match(s,/max_bytes = 256 \* 1024/);
});
test('dataset maestro disables repeated full-document text and bounds inputs',()=>{
  const s=fs.readFileSync(path.join(root,'R/10_dataset_maestro.R'),'utf8');
  assert.match(s,/Modo inseguro deshabilitado/);
  assert.match(s,/max_csv_mb > 64/);
  assert.match(s,/comprobar_rds/);
});
test('war panel does not label missing evidence as peace',()=>{
  const s=fs.readFileSync(path.join(root,'R/11_conflictos_belicos.R'),'utf8');
  assert.match(s,/TRUE ~ "sin_informacion"/);
  assert.match(s,/flag == 0L ~ "paz"/);
  assert.match(s,/tipo de conflicto vacío/);
});
test('classic alias is only a safe redirect to operational view',()=>{
  const s=fs.readFileSync(path.join(root,'app/clasico.html'),'utf8');
  assert.match(s,/index\.html#operativo/);
  assert.doesNotMatch(s,/<script/i);
});
test('secret environment file is not distributed',()=>{
  assert.ok(!fs.existsSync(path.join(root,'.Renviron')));
  assert.ok(fs.existsSync(path.join(root,'.Renviron.example')));
});

test('pipeline normalizes step order before execution',()=>{
  const s=fs.readFileSync(path.join(root,'run_pipeline.R'),'utf8');
  assert.match(s,/sort\(unique\(as\.integer\(pasos\)\)\)/);
  assert.match(s,/pasos <- seleccionados/);
});
