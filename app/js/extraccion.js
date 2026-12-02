Atlas.vistas.extraccion = () => {
  if ((!Atlas.datos.extraccion || !Atlas.datos.extraccion.estadoIngesta) && !Atlas._extraccionPromise) {
    Atlas._extraccionPromise = fetch("/api/extraccion").then(respuesta => respuesta.json()).then(resultado => {
      if (resultado.ok) Atlas.datos.extraccion = resultado;
      else Atlas._extraccionError = resultado.mensaje;
      Atlas.vistas.extraccion();
    }).catch(() => {
      Atlas._extraccionError = "Abre el atlas desde la interfaz local para consultar la extracción guardada.";
      Atlas.vistas.extraccion();
    });
  }
  const datos = Atlas.datos.extraccion || {};
  const documentos = datos.documentos || [];
  const menciones = datos.menciones || [];
  const registros = datos.registros || [];
  const ejes = [...new Set(menciones.map(fila => fila.eje).filter(Boolean))];
  const selector = document.querySelector("#extraccionEje");
  const busqueda = document.querySelector("#extraccionBuscar");
  const filtroAnterior = selector.value;
  selector.innerHTML = '<option value="">Todos los temas</option>' + ejes.map(eje => `<option value="${escapar(eje)}">${escapar(Atlas.nombreTema(eje))}</option>`).join("");
  selector.value = ejes.includes(filtroAnterior) ? filtroAnterior : "";

  const porEje = menciones.reduce((conteo, fila) => {
    conteo[fila.eje] = (conteo[fila.eje] || 0) + 1;
    return conteo;
  }, {});
  const principal = Object.entries(porEje).sort((a, b) => b[1] - a[1])[0];
  document.querySelector("#extraccionResumen").innerHTML = [
    ["Documentos", datos.totalDocumentos || documentos.length, "Fuentes con vista previa conservada"],
    ["Oraciones", datos.totalOraciones || 0, "Unidades de texto preparadas para análisis"],
    ["Filas tabulares", datos.totalRegistros || registros.length, "Registros estructurados conservados con sus campos de origen"],
    ["Coincidencias temáticas", datos.totalMenciones || menciones.length, principal ? `${Atlas.nombreTema(principal[0])} reúne más frases en esta muestra priorizada por peso` : "Aún no hay coincidencias guardadas"],
  ].map(([etiqueta, valor, nota]) => `<article class="card"><span class="smallcap">${escapar(etiqueta)}</span><div class="metric">${Number(valor).toLocaleString("es-BO")}</div><p>${escapar(nota)}</p></article>`).join("");
  const estados = datos.estadoIngesta || [];
  document.querySelector("#extraccionEstado").innerHTML = estados.length
    ? `<div class="smallcap">Lectura de cada archivo</div><p>Los archivos sin texto utilizable quedan registrados para revisión; el atlas no los convierte en datos inventados.</p><div class="table-wrap"><table><thead><tr><th>Archivo</th><th>Formato detectado</th><th>Estado</th><th>Detalle</th></tr></thead><tbody>${estados.map(item => `<tr><td>${escapar(item.archivo)}</td><td>${escapar(item.formato_detectado)}</td><td>${escapar(item.estado)}</td><td>${escapar(item.detalle)}</td></tr>`).join("")}</tbody></table></div>`
    : `<div class="smallcap">Registro de lectura</div><p>Las vistas previas y frases provienen del último snapshot guardado. Abre el modo operativo y ejecuta la ingesta para actualizar el estado detallado por archivo.</p>`;

  const dibujar = () => {
    const consulta = busqueda.value.trim().toLocaleLowerCase("es");
    const eje = selector.value;
    const frases = menciones.filter(fila => (!eje || fila.eje === eje) && (!consulta || `${fila.texto} ${fila.eje} ${fila.anio} ${fila.id}`.toLocaleLowerCase("es").includes(consulta))).slice(0, 120);
    const docs = documentos.filter(doc => !consulta || `${doc.archivo} ${doc.titulo} ${doc.anio} ${doc.limpio}`.toLocaleLowerCase("es").includes(consulta)).slice(0, 60);
    document.querySelector("#extraccionLectura").textContent = frases.length
      ? `Se muestran ${frases.length} frases de mayor peso entre las coincidencias guardadas. El peso ordena la revisión; no mide por sí solo la importancia histórica.`
    : (Atlas._extraccionError || "No hay frases que coincidan con estos filtros. Prueba otro término o tema.");
    document.querySelector("#extraccionMenciones").innerHTML = frases.length ? `<table><thead><tr><th>Año</th><th>Tema</th><th>Hallazgo</th><th>Fuente</th></tr></thead><tbody>${frases.map((fila, i) => `<tr class="fila-evidencia" tabindex="0" data-i="${i}"><td>${escapar(fila.anio || "Sin año")}</td><td>${escapar(Atlas.nombreTema(fila.eje))}</td><td>${escapar(fila.texto || "La frase no está disponible en la exportación guardada.")}</td><td>${escapar(fila.id)}</td></tr>`).join("")}</tbody></table>` : '<div class="empty">Todavía no hay menciones temáticas guardadas. Ejecuta los pasos de ingesta y extracción para construirlas.</div>';
    document.querySelector("#extraccionDocumentos").innerHTML = docs.length ? docs.map((doc, i) => `<button class="card fuente-extraida" data-i="${i}" style="display:block;width:100%;text-align:left;margin-bottom:10px"><span class="smallcap">${escapar(doc.anio || "Año sin identificar")} · ${escapar(doc.calidad || "calidad no evaluada")}</span><h3>${escapar(doc.titulo || doc.archivo)}</h3><p>${escapar(doc.limpio || "No hay vista limpia guardada.")}</p></button>`).join("") : '<div class="empty">No se encontraron documentos con ese filtro.</div>';
    let registrosHost = document.querySelector("#extraccionRegistros");
    if (!registrosHost) {
      registrosHost = document.createElement("div");
      registrosHost.id = "extraccionRegistros";
      registrosHost.className = "card";
      document.querySelector("#extraccionDetalle").before(registrosHost);
    }
    const listaRegistros = registros.filter(registro => !consulta || Object.values(registro).join(" ").toLocaleLowerCase("es").includes(consulta)).slice(0, 80);
    const columnasRegistros = Object.keys(listaRegistros[0] || {});
    registrosHost.innerHTML = `<div class="smallcap">Datos estructurados conservados</div><h3>Filas tabulares de las fuentes</h3><p>Los campos originales se muestran como llegaron. Revisa su unidad, cobertura y procedencia antes de compararlos.</p>${listaRegistros.length ? `<div class="table-wrap"><table><thead><tr>${columnasRegistros.map(campo => `<th>${escapar(campo)}</th>`).join("")}</tr></thead><tbody>${listaRegistros.map(registro => `<tr>${columnasRegistros.map(campo => `<td>${escapar(registro[campo])}</td>`).join("")}</tr>`).join("")}</tbody></table></div>` : '<div class="empty">No hay filas estructuradas guardadas en el snapshot. Las plantillas vacías aportan columnas, no observaciones.</div>'}`;
    document.querySelectorAll(".fila-evidencia").forEach(fila => {
      const abrir = () => {
        const item = frases[+fila.dataset.i];
        const doc = documentos.find(registro => registro.id === item.id);
        document.querySelector("#extraccionDetalle").innerHTML = `<div class="smallcap">Evidencia · ${escapar(item.anio || "año no asignado")} · ${escapar(Atlas.nombreTema(item.eje))}</div><h3>${escapar(doc?.titulo || doc?.archivo || item.id)}</h3><div class="split"><div class="method"><strong>Frase localizada</strong><span>${escapar(item.texto)}</span></div><div class="method"><strong>Cómo entró al análisis</strong><span>La frase se asignó a «${escapar(Atlas.nombreTema(item.eje))}» por coincidencias léxicas. Coincidencias: ${escapar(item.coincidencias)}; peso documental: ${escapar(Number(item.peso || 0).toFixed(2))}. La etiqueta es una pista para revisar, no una verificación histórica.</span></div></div><button class="secondary" id="irAnioEvidencia">Seguir la serie de ${escapar(item.anio || "este año")}</button>`;
        const ir = document.querySelector("#irAnioEvidencia");
        if (ir && Number(item.anio)) ir.onclick = () => { Atlas.fijarAnio(Number(item.anio)); Atlas.irA("series"); };
      };
      fila.onclick = abrir;
      fila.onkeydown = evento => { if (evento.key === "Enter" || evento.key === " ") { evento.preventDefault(); abrir(); } };
    });
    document.querySelectorAll(".fuente-extraida").forEach(boton => boton.onclick = () => {
      const doc = docs[+boton.dataset.i];
      document.querySelector("#extraccionDetalle").innerHTML = `<div class="smallcap">Fuente · ${escapar(doc.archivo)}</div><h3>${escapar(doc.titulo || doc.archivo)}</h3><p class="hint">${escapar(doc.anio || "Año no identificado")} · ${escapar(doc.tipo || "tipo no indicado")} · ${escapar(doc.calidad || "calidad no evaluada")}</p><div class="split"><div class="method"><strong>Fragmento original</strong><span>${escapar(doc.original || "No se conservó el fragmento original en esta exportación.")}</span></div><div class="method"><strong>Vista limpia</strong><span>${escapar(doc.limpio || "No se conservó el fragmento limpio en esta exportación.")}</span></div></div>`;
    });
  };
  busqueda.oninput = dibujar;
  selector.onchange = dibujar;
  dibujar();
};
