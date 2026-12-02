import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const output = path.join(root, 'app', 'data', 'candidatos-potenciales.json');
const targetYear = Number(process.env.BSXXII_TARGET_ELECTION_YEAR || 2030);
const periodStart = Number(process.env.BSXXII_SCRAPER_START_YEAR || 2026);
const queries = [
  `Bolivia (presidenciable OR "candidato presidencial" OR "candidata presidencial") after:${periodStart}-01-01 before:${targetYear}-12-31`,
  `Bolivia ("candidatura presidencial" OR "candidato a presidente" OR "candidata a presidenta") after:${periodStart}-01-01 before:${targetYear}-12-31`,
  `Bolivia elecciones presidenciales ${targetYear} candidatos partidos after:${periodStart}-01-01 before:${targetYear}-12-31`,
];
const decodeXml = s => s.replace(/<!\[CDATA\[([\s\S]*?)\]\]>/g,'$1').replace(/&amp;/g,'&').replace(/&lt;/g,'<').replace(/&gt;/g,'>').replace(/&quot;/g,'"').replace(/&apos;/g,"'").replace(/&#(x[\da-f]+|\d+);/gi,(_,c)=>String.fromCodePoint(c[0].toLowerCase()==='x'?parseInt(c.slice(1),16):Number(c))).trim();
const tag = (xml,n) => decodeXml(xml.match(new RegExp(`<${n}(?:\s[^>]*)?>([\s\S]*?)<\/${n}>`,'i'))?.[1]||'');
const isBolivia = text => /\bbolivia\b|\bolp\b|\btse\b|\boep\b|\btarija\b|\bla paz\b|\bcochabamba\b|\bsanta cruz\b|\boruro\b|\bpotos[ií]\b|\bbeni\b|\bpando\b|\bchuquisaca\b/i.test(text);
const isPresidential = text => /presidenci|president[ea]|elecciones generales|binomio presidencial|candidat[oa].{0,40}(?:president|presidencia)|(?:president|presidencia).{0,40}candidat[oa]/i.test(text);
const inPeriod = item => { const t=Date.parse(item.publicado); if(!Number.isFinite(t)) return false; const y=new Date(t).getUTCFullYear(); return y>=periodStart && y<=targetYear; };
async function fetchRSS(query){ const u=new URL('https://news.google.com/rss/search');u.search=new URLSearchParams({q:query,hl:'es-419',gl:'BO',ceid:'BO:es-419'});const r=await fetch(u,{headers:{'user-agent':'BSXXII-Political-Research/1.1'},signal:AbortSignal.timeout(25000)});if(!r.ok)throw new Error(`HTTP ${r.status}`);const xml=await r.text();return [...xml.matchAll(/<item\b[\s\S]*?<\/item>/gi)].map(([item])=>{const title=tag(item,'title'),url=tag(item,'link'),published=tag(item,'pubDate'),desc=tag(item,'description'),source=decodeXml(item.match(/<source(?:\s[^>]*)?>([\s\S]*?)<\/source>/i)?.[1]||'');return {titulo:title,url,medio:source,publicado:published&&Number.isFinite(Date.parse(published))?new Date(published).toISOString():'',evidencia:desc,consulta:query};}).filter(x=>x.titulo&&x.url);}
const byUrl=new Map(),errors=[];for(const q of queries){try{for(const x of await fetchRSS(q))if(!byUrl.has(x.url))byUrl.set(x.url,x);}catch(e){errors.push({consulta:q,error:e.message||String(e)});}}
const mentions=[...byUrl.values()].filter(x=>isBolivia(`${x.titulo} ${x.evidencia}`)&&isPresidential(`${x.titulo} ${x.evidencia}`)&&inPeriod(x)).sort((a,b)=>Date.parse(b.publicado)-Date.parse(a.publicado)).slice(0,80);
// Métricas automáticas sin etiquetado manual: se denominan proxies operativos, no
// precisión/exhaustividad estadística. No existe ground truth para una búsqueda futura.
const totalFetched = byUrl.size;
const totalFiltered = mentions.length;
const completeEvidence = mentions.filter(x => x.url && x.titulo && x.publicado && x.medio && x.evidencia).length;
const queriesSucceeded = queries.length - errors.length;
const filterRate = totalFetched ? totalFiltered / totalFetched : 0;
const evidenceCompleteness = totalFiltered ? completeEvidence / totalFiltered : 0;
const queryCoverage = queries.length ? queriesSucceeded / queries.length : 0;
const validation = {
  modo: 'validacion_automatica_por_reglas',
  requiere_revision_manual: false,
  menciones_recibidas: totalFetched,
  menciones_filtradas: totalFiltered,
  evidencia_completa: completeEvidence,
  tasa_filtro_relevancia_proxy: filterRate,
  completitud_evidencia_proxy: evidenceCompleteness,
  cobertura_consultas_proxy: queryCoverage,
  consultas_totales: queries.length,
  consultas_exitosas: queriesSucceeded,
  consultas_fallidas: errors.length,
  estado: 'calculado_automaticamente',
  limitaciones: 'Estos indicadores miden cumplimiento de reglas, evidencia y ejecución de consultas; NO son precision, recall ni F1. Para métricas estadísticas de detección se necesitaría un conjunto de referencia etiquetado. El radar no afirma confirmar candidaturas.'
};
const snapshot={consultado:new Date().toISOString(),proveedor:'Google News RSS',pais:'Bolivia',cargo:'Presidencia',periodo:{desde:periodStart,hasta:targetYear},consultas:queries,criterios:{pais:'Bolivia y entidades geográficas/institucionales bolivianas',cargo:'presidencia/candidatura presidencial',periodo:`${periodStart}-${targetYear}`},nota:'Cada titular y fragmento RSS es evidencia de una mención, no confirmación de candidatura. No inferir partido ni orientación.',errores:errors,validacion:validation,menciones};
fs.mkdirSync(path.dirname(output),{recursive:true});fs.writeFileSync(output,JSON.stringify(snapshot,null,2)+'\n');if(!mentions.length&&errors.length===queries.length)process.exitCode=1;console.log(`${mentions.length} menciones filtradas; ${errors.length} consultas fallidas; validación automática sin muestra manual.`);
