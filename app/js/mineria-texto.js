(() => {
  const $ = s => document.querySelector(s);
  const esc = s => String(s ?? "").replace(/[&<>"']/g, c => ({"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;","'":"&#39;"}[c]));
  const fmt = (v, digits=4) => v == null || !Number.isFinite(Number(v)) ? "—" : Number(v).toFixed(digits);
  const d = window.MINERIA_TEXTUAL;
  const dataRows = (arr, fields, formatter = x => x) => (arr || []).map(row => `<tr>${fields.map(k => `<td>${esc(formatter(row[k],k,row))}</td>`).join("")}</tr>`).join("");
  const csvDownload = (name, rows) => {
    if (!rows?.length) return;
    const cols = Object.keys(rows[0]);
    const q = v => `"${String(v ?? "").replaceAll('"','""')}"`;
    const csv = [cols.map(q).join(","), ...rows.map(r => cols.map(c => q(r[c])).join(","))].join("\r\n");
    const blob = new Blob(["\ufeff",csv],{type:"text/csv;charset=utf-8"});
    const a = document.createElement("a"); a.href = URL.createObjectURL(blob); a.download = name; a.click(); window.setTimeout(()=>URL.revokeObjectURL(a.href),1000);
  };
  const render = () => {
    if (!d) { $("#mineriaEstado").textContent="No hay snapshot de minería textual"; $("#mineriaResumen").innerHTML='<p class="empty">Ejecuta el paso 08 · Minería de texto para generar resultados.</p>'; return; }
    const m=d.meta||{};
    const sentiment=m.conteosSentimiento||{};
    const summaries=[
      [m.totalDocumentos||0,"documentos"],[m.totalOraciones||0,"oraciones"],[m.vocabularioTFIDF||0,"términos TF-IDF"],[`${fmt(m.coberturaLexicaPct,2)}%`,"cobertura léxica"],
      [sentiment.positivo||0,"oraciones positivas"],[sentiment.negativo||0,"oraciones negativas"],[sentiment.sin_evidencia_lexica||0,"sin coincidencia léxica"]
    ];
    $("#mineriaResumen").innerHTML=summaries.map(([value,label])=>`<div class="mineria-stat"><strong>${esc(value)}</strong><span>${esc(label)}</span></div>`).join("");
    $("#mineriaCoberturaTitulo").textContent=`${fmt(m.coberturaLexicaPct,2)}% de las oraciones`;
    $("#mineriaCoberturaTexto").textContent=`${m.oracionesConLexico||0} oraciones contienen al menos una palabra del léxico de tono; ${sentiment.sin_evidencia_lexica||0} no presentan coincidencia. El diccionario es limitado y sus resultados no deben interpretarse como opinión pública.`;
    $("#mineriaAnual").innerHTML=dataRows(d.sentimientoAnual,["anio","oraciones","con_lexico","sin_lexico","positivas","negativas","balanceadas_con_hits","tono_medio"],(v,k)=>k==="tono_medio"?fmt(v,4):v);
    $("#mineriaTfidf").innerHTML=dataRows(d.tfidf,["termino","tfidf_medio"],(v,k)=>k==="tfidf_medio"?fmt(v,6):String(v).replace(/^neg_/,"negación: "));
    $("#mineriaFrecuencia").innerHTML=dataRows(d.frecuencia,["termino","frecuencia"]);
    $("#mineriaDocumentos").innerHTML=dataRows(d.sentimientoDocumentos,["titulo","oraciones","con_lexico","sin_lexico","positivas","negativas","balanceadas_con_hits","tono_medio"],(v,k)=>k==="tono_medio"?fmt(v,4):v);
    const samples=(arr)=>dataRows(arr,["anio","tono_lexico","hits_lexico","texto"],(v,k)=>k==="tono_lexico"?fmt(v,4):v);
    $("#mineriaMuestrasNegativas").innerHTML=samples(d.muestrasNegativas);
    $("#mineriaMuestrasPositivas").innerHTML=samples(d.muestrasPositivas);
    $("#mineriaClasificaciones").innerHTML=dataRows(d.clasificaciones,["clasificacion","oraciones"]);
    $("#mineriaLexico").innerHTML=dataRows(d.lexico,["clasificacion","termino","frecuencia"]);
    const bindSearch=(input,body)=>{const el=$(input); if(!el)return; el.oninput=()=>{const q=el.value.trim().toLowerCase();$(body).querySelectorAll("tr").forEach(tr=>tr.classList.toggle("hide",q&&!tr.textContent.toLowerCase().includes(q)));};};
    bindSearch("#tfidfBuscar","#mineriaTfidf");bindSearch("#frecuenciaBuscar","#mineriaFrecuencia");
    $("#tfidfDescargar").onclick=()=>csvDownload("tfidf_top.csv",d.tfidf);
    $("#frecuenciaDescargar").onclick=()=>csvDownload("frecuencia_palabras.csv",d.frecuencia);
    document.querySelectorAll("[data-mining-tab]").forEach(btn=>btn.onclick=()=>{
      document.querySelectorAll("[data-mining-tab]").forEach(b=>{b.classList.toggle("active",b===btn);b.setAttribute("aria-selected",b===btn?"true":"false");});
      document.querySelectorAll("[data-mining-panel]").forEach(panel=>panel.classList.toggle("active",panel.dataset.miningPanel===btn.dataset.miningTab));
    });
    $("#mineriaEstado").textContent="Snapshot disponible";
  };
  Atlas.vistas.extraccion=render;
  document.addEventListener("DOMContentLoaded",()=>{if(Atlas.estado.vista==="extraccion")render();});
})();
