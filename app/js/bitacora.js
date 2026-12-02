/* BSXXII · Bitácora sencilla (local al navegador) */
(() => {
  const STORAGE_KEY = 'bsxxii_bitacora_v1';
  const $ = (s, root=document) => root.querySelector(s);
  const esc = s => String(s ?? '').replace(/[&<>"']/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
  const read = () => { try { const v = JSON.parse(localStorage.getItem(STORAGE_KEY) || '[]'); return Array.isArray(v) ? v : []; } catch { return []; } };
  let entries = read();
  let lastAuto = '';
  const now = () => new Date().toLocaleString('es-BO', {dateStyle:'medium', timeStyle:'short'});
  const add = (type, title, detail='') => {
    entries.unshift({id:Date.now()+'-'+Math.random().toString(16).slice(2,7), date:new Date().toISOString(), type, title, detail});
    persist(); render();
  };
  const persist = () => { try { localStorage.setItem(STORAGE_KEY, JSON.stringify(entries)); } catch { alert('No se pudo guardar: el almacenamiento del navegador está lleno. Exporta la bitácora y libera espacio.'); } };
  const exportJSON = () => download('BSXXII_bitacora.json', JSON.stringify(entries, null, 2), 'application/json;charset=utf-8');
  const exportCSV = () => {
    const rows = [['Fecha','Tipo','Registro','Detalle'], ...entries.map(e => [new Date(e.date).toLocaleString('es-BO'), e.type, e.title, e.detail])];
    const csv = rows.map(row => row.map(v => '"'+String(v ?? '').replace(/"/g,'""')+'"').join(';')).join('\n');
    download('BSXXII_bitacora.csv', '\ufeff'+csv, 'text/csv;charset=utf-8');
  };
  function download(name, content, mime) { const blob=new Blob([content],{type:mime}); const url=URL.createObjectURL(blob); const a=document.createElement('a'); a.href=url; a.download=name; a.click(); setTimeout(()=>URL.revokeObjectURL(url),1000); }
  const nav = $('#nav'); const page = $('.page');
  if (!nav || !page || $('#bitacora')) return;
  const button = document.createElement('button'); button.dataset.view='bitacora'; button.textContent='Bitácora'; nav.append(button);
  const section = document.createElement('section'); section.id='bitacora'; section.className='view';
  section.innerHTML = `
    <div class="section-head"><div><div class="eyebrow">Registro local</div><h2>Bitácora</h2><p>Guarda las corridas del pipeline, decisiones y cambios importantes. Se almacena en este navegador; exporta una copia para conservarla fuera del equipo.</p></div></div>
    <div class="cards" style="grid-template-columns:repeat(auto-fit,minmax(210px,1fr));margin-bottom:18px">
      <div class="card"><div class="metric" id="bitacoraTotal">0</div><div class="metric-label">registros guardados</div></div>
      <div class="card"><div class="metric" id="bitacoraCorridas">0</div><div class="metric-label">corridas registradas</div></div>
      <div class="card"><div class="metric" id="bitacoraCambios">0</div><div class="metric-label">notas / cambios manuales</div></div>
    </div>
    <div class="card" style="margin-bottom:16px"><h3>Registrar una nota o cambio</h3><div class="toolbar" style="align-items:stretch">
      <select id="bitacoraTipo" aria-label="Tipo de registro"><option>Nota</option><option>Cambio</option><option>Decisión metodológica</option><option>Incidencia</option></select>
      <input id="bitacoraTitulo" type="text" placeholder="Título breve (obligatorio)" style="flex:1;min-width:190px">
      <input id="bitacoraDetalle" type="text" placeholder="Detalle, motivo o resultado (opcional)" style="flex:2;min-width:220px">
      <button class="primary" id="bitacoraGuardar">Guardar registro</button>
    </div><p class="hint">Ejemplo: «Se ajustó la limpieza de OCR» · «Se decidió excluir los CSV generados del corpus».</p></div>
    <div class="card"><div class="section-head"><div><h3>Historial</h3><p id="bitacoraAviso">Los registros más recientes aparecen primero.</p></div><div class="toolbar"><button class="secondary" id="bitacoraJSON">Exportar JSON</button><button class="secondary" id="bitacoraCSV">Exportar CSV</button><button class="secondary" id="bitacoraVaciar">Vaciar</button></div></div>
    <div class="table-wrap"><table><thead><tr><th>Fecha</th><th>Tipo</th><th>Registro</th><th>Detalle</th><th></th></tr></thead><tbody id="bitacoraFilas"></tbody></table></div></div>
    <p class="hint">Alcance: esta bitácora es local a este navegador. No sincroniza con SQLite ni con otros equipos. Usa Exportar JSON/CSV como respaldo.</p>`;
  page.append(section);
  // Integrar con la navegación existente, sin modificar vistas.js.
  button.addEventListener('click', () => { if (window.Atlas?.irA) Atlas.irA('bitacora'); else { nav.querySelectorAll('button').forEach(b=>b.classList.toggle('active',b===button)); document.querySelectorAll('.view').forEach(v=>v.classList.toggle('active',v===section)); } });
  $('#bitacoraGuardar').addEventListener('click', () => { const title=$('#bitacoraTitulo').value.trim(); if(!title){$('#bitacoraTitulo').focus();return;} add($('#bitacoraTipo').value,title,$('#bitacoraDetalle').value.trim()); $('#bitacoraTitulo').value=''; $('#bitacoraDetalle').value=''; });
  $('#bitacoraJSON').addEventListener('click',exportJSON); $('#bitacoraCSV').addEventListener('click',exportCSV);
  $('#bitacoraVaciar').addEventListener('click', () => { if(entries.length && confirm('¿Eliminar todos los registros guardados en esta bitácora? Esta acción no se puede deshacer.')){ entries=[]; persist(); render(); } });
  $('#bitacoraFilas').addEventListener('click', e => { const b=e.target.closest('[data-del]'); if(!b)return; entries=entries.filter(x=>x.id!==b.dataset.del); persist(); render(); });
  function render(){
    const tbody=$('#bitacoraFilas'); if(!tbody)return;
    $('#bitacoraTotal').textContent=entries.length;
    $('#bitacoraCorridas').textContent=entries.filter(e=>e.type==='Corrida').length;
    $('#bitacoraCambios').textContent=entries.filter(e=>e.type!=='Corrida').length;
    tbody.innerHTML=entries.length?entries.map(e=>`<tr><td>${esc(new Date(e.date).toLocaleString('es-BO'))}</td><td>${esc(e.type)}</td><td>${esc(e.title)}</td><td>${esc(e.detail||'—')}</td><td><button class="secondary" data-del="${esc(e.id)}" title="Eliminar registro">×</button></td></tr>`).join(''):'<tr><td colspan="5" class="empty">Aún no hay registros. Puedes guardar una nota o ejecutar el pipeline.</td></tr>';
  }
  // Captura operaciones conocidas: se registra el clic y luego el mensaje final del sistema.
  const actions=[['#opEjecutar','Corrida','Pipeline: pasos seleccionados'],['#opDataset','Cambio','Actualización de SQLite'],['#opSnapshot','Cambio','Reconstrucción del Atlas'],['#opScrape','Cambio','Actualización del radar']];
  actions.forEach(([selector,type,title])=>{const el=$(selector); if(el)el.addEventListener('click',()=>{lastAuto=title+'|'+Date.now(); add(type,title, selector==='#opEjecutar'?'Pasos: '+$$('.op-paso:checked').map(x=>x.value).join(', '):'Operación solicitada. El resultado se puede completar en una nota manual.');}, {capture:true});});
  // Registra cuando cambia el mensaje de resultado/error, asociado a la última operación.
  const message=$('#opMensaje'); if(message){new MutationObserver(()=>{const text=message.textContent.trim(); if(!text||!lastAuto||text.includes('Iniciando pasos')||text.includes('Actualizando')||text.includes('Reconstruyendo'))return; const key=lastAuto+'|'+text; if(key===window.__bsxxiiBitacoraLastResult)return; window.__bsxxiiBitacoraLastResult=key; add('Resultado',lastAuto.split('|')[0],text);}).observe(message,{childList:true,subtree:true,characterData:true});}
  render();
})();
