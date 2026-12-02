(() => {
  const $ = selector => document.querySelector(selector);
  const $$ = selector => [...document.querySelectorAll(selector)];
  let polling = false;

  async function api(path, options = {}) {
    const response = await fetch(path, options);
    const data = await response.json();
    if (!response.ok || data.ok === false) throw new Error(data.mensaje || `Error HTTP ${response.status}`);
    return data;
  }

  async function actualizarEstado() {
    try {
      const [estado, logs] = await Promise.all([api('/api/estado'), api('/api/logs?n=160')]);
      $('#opEstado').textContent = estado.corriendo ? `En ejecución · ${estado.paso || 'preparando'}` : 'Servidor local conectado';
      $('#opEstado').classList.toggle('on', estado.corriendo);
      $('#opDatasetTitulo').textContent = `${estado.n_docs_raw ?? 0} fuentes documentales · SQLite ${estado.db_configurada ? 'lista' : 'pendiente'}`;
      $('#opDatasetDetalle').textContent = `${estado.tablas?.length ?? 0} tablas disponibles · ${estado.graficos?.length ?? 0} gráficos · ${estado.interactivos?.length ?? 0} reportes interactivos`;
      $('#opLog').textContent = logs.lineas?.length ? logs.lineas.join('\n') : 'Aún no hay actividad del pipeline.';
      $('#opEjecutar').disabled = estado.corriendo;
      $('#opDataset').disabled = estado.corriendo;
      return estado;
    } catch (error) {
      $('#opEstado').textContent = 'Servidor R desconectado';
      $('#opDatasetTitulo').textContent = 'Inicia el servidor local desde RStudio para operar el pipeline.';
      $('#opDatasetDetalle').textContent = 'Ejecuta source("iniciar_interfaz.R") en la carpeta del proyecto.';
      $('#opLog').textContent = error instanceof Error ? error.message : String(error);
      return null;
    }
  }

  async function ejecutarPasos() {
    const pasos = $$('.op-paso:checked').map(input => input.value);
    const mensaje = $('#opMensaje');
    if (!pasos.length) { mensaje.textContent = 'Selecciona al menos un paso.'; return; }
    $('#opEjecutar').disabled = true;
    mensaje.textContent = `Iniciando pasos ${pasos.join(', ')}…`;
    try {
      const resultado = await api(`/api/ejecutar?pasos=${encodeURIComponent(pasos.join(','))}`, { method: 'POST' });
      mensaje.textContent = resultado.mensaje || 'Pipeline iniciado.';
      let estado = await actualizarEstado();
      while (estado?.corriendo) {
        await new Promise(resolve => window.setTimeout(resolve, 1800));
        estado = await actualizarEstado();
      }
      if (pasos.includes('7') || pasos.includes('8')) {
        mensaje.textContent = 'Pipeline terminado. Actualizando snapshot del Atlas…';
        const snapshot = await api('/api/atlas/reconstruir', { method: 'POST' });
        mensaje.textContent = snapshot.mensaje || 'Pipeline y visualizaciones actualizados.';
        if (snapshot.ok) window.setTimeout(() => window.location.reload(), 700);
      } else mensaje.textContent = 'Pipeline terminado.';
    } catch (error) { mensaje.textContent = error.message; }
    finally { $('#opEjecutar').disabled = false; }
  }

  async function construirDataset() {
    $('#opDataset').disabled = true;
    $('#opMensaje').textContent = 'Actualizando el dataset SQLite…';
    try {
      const resultado = await api('/api/dataset/construir', { method: 'POST' });
      $('#opMensaje').textContent = resultado.mensaje;
      await actualizarEstado();
    } catch (error) { $('#opMensaje').textContent = error.message; }
    finally { $('#opDataset').disabled = false; }
  }

  async function reconstruirSnapshot() {
    $('#opSnapshot').disabled = true;
    $('#opMensaje').textContent = 'Reconstruyendo visualizaciones desde SQLite…';
    try {
      const resultado = await api('/api/atlas/reconstruir', { method: 'POST' });
      $('#opMensaje').textContent = resultado.mensaje;
      if (resultado.ok) window.setTimeout(() => window.location.reload(), 700);
    } catch (error) { $('#opMensaje').textContent = error.message; }
    finally { $('#opSnapshot').disabled = false; }
  }

  async function actualizarRadar() {
    const button = $('#opScrape'), message = $('#opScrapeMensaje');
    button.disabled = true;
    message.textContent = 'Consultando titulares públicos…';
    try {
      const result = await api('/api/politica/actualizar', { method: 'POST' });
      message.textContent = result.mensaje || 'Radar actualizado.';
      await Atlas.cargarRadarPolitico();
    } catch (error) { message.textContent = `No se pudo actualizar: ${error.message}`; }
    finally { button.disabled = false; }
  }

  function subirArchivo(file) {
    return new Promise((resolve, reject) => {
      const xhr = new XMLHttpRequest();
      xhr.open('POST', `/api/subir?nombre=${encodeURIComponent(file.name)}`);
      xhr.setRequestHeader('Content-Type', 'application/octet-stream');
      xhr.timeout = 60000;
      xhr.onload = () => {
        try {
          const data = JSON.parse(xhr.responseText);
          if (xhr.status >= 200 && xhr.status < 300 && data.ok) resolve(data);
          else reject(new Error(data.mensaje || `El servidor rechazó el archivo (${xhr.status}).`));
        } catch (error) { reject(new Error('El servidor respondió en un formato inesperado.')); }
      };
      xhr.onerror = () => reject(new Error('No se pudo conectar con el servidor local.'));
      xhr.ontimeout = () => reject(new Error('La carga superó 60 segundos.'));
      xhr.send(file);
    });
  }

  async function subirFuentes(files) {
    const message = $('#opUploadMensaje'), list = [...files];
    if (!list.length) return;
    let loaded = 0;
    const failed = [];
    for (let index = 0; index < list.length; index++) {
      const file = list[index];
      message.textContent = `Subiendo ${index + 1}/${list.length}: ${file.name}…`;
      if (file.size > 25 * 1024 * 1024) {
        failed.push(`${file.name}: supera el límite de 25 MB`);
        continue;
      }
      try { await subirArchivo(file); loaded++; }
      catch (error) { failed.push(`${file.name}: ${error.message}`); }
    }
    message.textContent = failed.length
      ? `${loaded}/${list.length} fuentes cargadas. ${failed.join(' · ')}`
      : `${loaded} fuentes cargadas en data_raw/. Ejecuta el paso 01 para incorporarlas.`;
    $('#opFiles').value = '';
    await actualizarEstado();
  }

  Atlas.vistas.operativo = () => { void actualizarEstado(); };

  document.addEventListener('DOMContentLoaded', () => {
    $('#opEjecutar').addEventListener('click', ejecutarPasos);
    $('#opDataset').addEventListener('click', construirDataset);
    $('#opSnapshot').addEventListener('click', reconstruirSnapshot);
    $('#opScrape').addEventListener('click', actualizarRadar);
    $('#opActualizar').addEventListener('click', actualizarEstado);
    $('#opFiles').addEventListener('change', event => subirFuentes(event.target.files));
    const drop = $('#opDrop');
    for (const eventName of ['dragenter', 'dragover']) drop.addEventListener(eventName, event => { event.preventDefault(); drop.classList.add('over'); });
    for (const eventName of ['dragleave', 'drop']) drop.addEventListener(eventName, event => { event.preventDefault(); drop.classList.remove('over'); });
    drop.addEventListener('drop', event => subirFuentes(event.dataTransfer.files));
    if (window.location.hash === '#operativo') Atlas.irA('operativo');
    window.setInterval(() => { if (Atlas.estado.vista === 'operativo' && !polling) { polling = true; void actualizarEstado().finally(() => { polling = false; }); } }, 8000);
  });
})();
