const $ = selector => document.querySelector(selector);
const $$ = selector => [...document.querySelectorAll(selector)];
const escapar = texto => String(texto ?? "").replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));

Atlas.vistas = {};

Atlas.irA = vista => {
  $$(".nav button").forEach(b => b.classList.toggle("active", b.dataset.view === vista));
  $$(".view").forEach(s => s.classList.toggle("active", s.id === vista));
  Atlas.estado.vista = vista;
  (Atlas.vistas[vista] || (() => {}))();
  window.scrollTo({ top: 0, behavior: "smooth" });
};

Atlas.fijarAnio = anio => {
  Atlas.estado.anio = anio;
  $("#anioSelector").value = anio;
  const relato = Atlas.texto.anio(anio);
  $("#anioTitulo").textContent = relato.titulo;
  $("#anioCuerpo").textContent = relato.cuerpo;
  $("#anioGemelos").innerHTML = relato.gemelos.length ? "Se parece a: " + relato.gemelos.map(g => `<button class="gemelo" data-anio="${g}">${g}</button>`).join("") : "";
  $$(".gemelo").forEach(b => b.onclick = () => Atlas.fijarAnio(+b.dataset.anio));
  (Atlas.vistas[Atlas.estado.vista] || (() => {}))();
};

Atlas.reproducir = () => {
  const boton = $("#anioPlay");
  if (Atlas.estado.temporizador) { clearInterval(Atlas.estado.temporizador); Atlas.estado.temporizador = null; boton.textContent = "▶"; return; }
  boton.textContent = "❚❚";
  if (Atlas.estado.anio >= 2026) Atlas.fijarAnio(1825);
  Atlas.estado.temporizador = setInterval(() => {
    if (Atlas.estado.anio >= 2026) return Atlas.reproducir();
    Atlas.fijarAnio(Atlas.estado.anio + 1);
  }, 650);
};

Atlas.vistas.inicio = () => {
  const decadas = {};
  Atlas.filas.forEach(f => { const d = Math.floor(f.anio / 10) * 10; (decadas[d] = decadas[d] || []).push(f.cambios); });
  const [decadaTurbulenta, valorTurbulento] = Object.entries(decadas).map(([d, v]) => [d, promedio(v)]).sort((a, b) => b[1] - a[1])[0];
  const [decadaCalma, valorCalma] = Object.entries(decadas).filter(([d]) => d >= 1900).map(([d, v]) => [d, promedio(v)]).sort((a, b) => a[1] - b[1])[0];
  const rareza = Atlas.datos.anomalias.slice().sort((a, b) => b.rareza - a.rareza)[0];
  const militares = Atlas.filas.filter(f => f.militar === 1).length;
  const gemelo = Atlas.gemelos(2026, 1)[0];
  const tarjetas = [
    ["Lo más turbulento", `Los ${decadaTurbulenta}`, `${valorTurbulento.toFixed(1)} cambios de mando por año en promedio: la década donde más veces cambió quién gobernaba.`, () => Atlas.irA("series")],
    ["Lo más estable", `Los ${decadaCalma}`, `Solo ${valorCalma.toFixed(2)} cambios por año desde 1900: el periodo donde el mando casi no se movió.`, () => Atlas.irA("series")],
    ["El año más raro", String(rareza.anio), Atlas.texto.anomalia(rareza), () => { Atlas.fijarAnio(rareza.anio); Atlas.irA("anomalias"); }],
    ["Bajo botas", `${militares} años`, `Desde 1925, ${militares} años estuvieron marcados como militares o de facto: casi uno de cada tres.`, () => Atlas.irA("series")],
    ["Eco del presente", gemelo ? String(gemelo.anio) : "—", gemelo ? `Por sus rasgos, 2026 se parece más a ${gemelo.anio} que a ningún otro año de la historia comparable.` : "Sin gemelo claro.", () => { if (gemelo) Atlas.fijarAnio(gemelo.anio); }],
  ];
  $("#insightsInicio").innerHTML = tarjetas.map(([tag, titulo, texto], i) => `<article class="card insight" data-i="${i}"><span class="smallcap">${tag}</span><div class="metric">${escapar(titulo)}</div><p>${escapar(texto)}</p></article>`).join("");
  $$("#insightsInicio .insight").forEach(c => c.onclick = tarjetas[+c.dataset.i][3]);
};

Atlas.vistas.historia = () => {
  $("#capitulos").innerHTML = Atlas.datos.periodos.map((p, i) => {
    const filas = Atlas.filas.filter(f => f.anio >= p.inicio && f.anio <= p.fin);
    const cambios = promedio(filas.map(f => f.cambios)), militar = promedio(filas.map(f => f.militar));
    const choque = Atlas.datos.choques.filter(c => c.anio >= p.inicio && c.anio <= p.fin).sort((a, b) => b.impacto - a.impacto)[0];
    const actual = Atlas.estado.anio >= p.inicio && Atlas.estado.anio <= p.fin;
    return `<article class="card capitulo${actual ? " actual" : ""}" data-inicio="${p.inicio}"><span class="smallcap">Capítulo ${i + 1} · ${p.inicio}–${p.fin}</span><h3>${escapar(p.nombre)}</h3><p>${cambios.toFixed(2)} cambios de mando por año${valido(militar) ? `; ${Math.round(militar * 100)}% de años militares o de facto` : ""}.${choque ? ` Golpe más fuerte del periodo: ${escapar(choque.evento)} (${choque.anio}).` : ""}</p><button class="secondary">Viajar a ${p.inicio}</button></article>`;
  }).join("");
  $$(".capitulo button").forEach(b => b.onclick = () => Atlas.fijarAnio(+b.closest(".capitulo").dataset.inicio));
};

Atlas.vistas.series = () => {
  const clave = $("#serieClave").value, ventana = +$("#serieVentana").value, banda = +$("#serieBanda").value / 10, sens = +$("#serieRuptura").value / 10;
  const puntos = Atlas.puntos(clave), suave = Atlas.suavizar(puntos, ventana), rupturas = Atlas.rupturas(puntos, sens), ciclo = Atlas.ciclo(puntos);
  const zoom = Atlas.estado.zoom;
  $("#valorSerieVentana").textContent = ventana + " años";
  $("#valorSerieBanda").textContent = banda ? "±" + banda.toFixed(1) + "σ" : "apagada";
  $("#valorSerieRuptura").textContent = sens < 0.5 ? "alta" : sens < 1 ? "media" : "baja";
  Atlas.dibujar($("#serieGrafico"), { puntos, suave, banda, rupturas, marcas: Atlas.datos.choques.filter(c => c.impacto >= 4), dominio: zoom, anio: Atlas.estado.anio, alAnio: Atlas.fijarAnio, formato: Atlas.series[clave].formato, cero: clave !== "tono" });
  $("#serieRelato").textContent = Atlas.texto.serie(clave, puntos, suave, rupturas, ciclo);
  const a = Atlas.datos.periodos[+$("#periodoA").value], b = Atlas.datos.periodos[+$("#periodoB").value];
  $("#comparacionRelato").textContent = Atlas.texto.comparacion(clave, a, b);
};

Atlas.vistas.temas = () => {
  const tema = $("#temaClave").value, clave = "eje_" + tema;
  const puntos = Atlas.puntos(clave), suave = Atlas.suavizar(puntos, 7);
  Atlas.dibujar($("#temaGrafico"), { puntos, suave, banda: 0, marcas: [], anio: Atlas.estado.anio, alAnio: Atlas.fijarAnio, formato: Atlas.series[clave].formato, cero: true, alto: 360 });
  const porPeriodo = Atlas.datos.periodos.map(p => ({ p, m: Atlas.estadisticasPeriodo(p, clave).media })).filter(x => valido(x.m));
  const maximo = Math.max(...porPeriodo.map(x => x.m)), cima = porPeriodo.find(x => x.m === maximo);
  const picos = puntos.slice().sort((a, b) => b.y - a.y).slice(0, 3).map(p => p.x).sort((a, b) => a - b);
  $("#temaBarras").innerHTML = porPeriodo.map(x => `<div class="prob"><span class="prob-label">${escapar(x.p.nombre)}</span><span class="bar"><b style="width:${x.m / maximo * 100}%"></b></span><strong>${Math.round(x.m * 100)}%</strong></div>`).join("");
  $("#temaRelato").textContent = `${Atlas.nombreTema(tema)} ocupa su mayor espacio en «${cima.p.nombre}» (${Math.round(maximo * 100)}% del discurso documentado). Sus tres picos individuales son ${picos.join(", ")}: ${picos.map(a => { const e = Atlas.texto.eventosCercanos(a, 2).choques[0]; return e ? `${a} coincide con ${e.evento}` : `${a} no tiene un choque catalogado cerca`; }).join("; ")}. Es presencia en los textos, no opinión pública.`;
};

Atlas.vistas.anomalias = () => {
  const percentil = +$("#anomUmbral").value / 100;
  $("#valorAnomUmbral").textContent = "top " + Math.round((1 - percentil) * 100) + "%";
  Atlas.dibujarDispersion($("#anomGrafico"), Atlas.datos.anomalias, percentil, Atlas.fijarAnio);
  const marcados = Atlas.datos.anomalias.filter(r => r.rareza >= percentil).sort((a, b) => b.rareza - a.rareza);
  $("#anomLista").innerHTML = marcados.slice(0, 18).map(r => `<article class="card anomalia${r.anio === Atlas.estado.anio ? " actual" : ""}" data-anio="${r.anio}"><span class="smallcap">${r.anio} · rareza ${Math.round(r.rareza * 100)}%</span><h3>${escapar((Atlas.periodoDe(r.anio) || {}).nombre)}</h3><p>${escapar(Atlas.texto.anomalia(r))}</p></article>`).join("") || '<div class="empty">Ningún año supera este umbral.</div>';
  $$("#anomLista .anomalia").forEach(c => c.onclick = () => Atlas.fijarAnio(+c.dataset.anio));
};

Atlas.vistas.predicciones = () => {
  const parametros = { clave: $("#predSerie").value, horizonte: +$("#predHorizonte").value, memoria: +$("#predMemoria").value, cautela: +$("#predCautela").value / 100, escenario: $("#predEscenario").value };
  $("#valorPredHorizonte").textContent = parametros.horizonte + " años";
  $("#valorPredMemoria").textContent = "últimos " + parametros.memoria + " años";
  $("#valorPredCautela").textContent = Math.round(parametros.cautela * 100) + "% de certeza";
  const resultado = Atlas.proyectar(parametros), serie = Atlas.series[parametros.clave];
  const historia = Atlas.suavizar(resultado.historia, 5).map(p => ({ x: p.x, y: p.y }));
  Atlas.dibujar($("#predGrafico"), { puntos: historia, proyeccion: resultado, formato: serie.formato, cero: parametros.clave !== "tono", anio: null, dominio: [Math.max(1825, 2026 - Math.max(parametros.horizonte * 2, 40)), 2026 + parametros.horizonte] });
  $("#predRelato").textContent = Atlas.texto.proyeccion(resultado, parametros.clave, parametros);
  const umbral = +$("#predUmbral").value, turbulencia = Atlas.probabilidadTurbulencia(umbral, parametros.memoria, parametros.horizonte);
  $("#valorPredUmbral").textContent = umbral + " o más cambios";
  $("#predTurbulencia").innerHTML = `<div class="prob"><span class="prob-label">Al menos un año con ${umbral}+ cambios de mando en ${parametros.horizonte} años</span><span class="bar"><b style="width:${turbulencia.acumulada * 100}%"></b></span><strong>${Math.round(turbulencia.acumulada * 100)}%</strong></div><p class="hint">Cada año ha tenido ${Math.round(turbulencia.tasa * 100)}% de probabilidad en los últimos ${parametros.memoria} años; la barra compone esa tasa a lo largo del horizonte.</p>`;
  $("#predGemelos").innerHTML = Atlas.gemelos(2026, 3).map(g => `<button class="gemelo" data-anio="${g.anio}">${g.anio}</button>`).join("");
  $$("#predGemelos .gemelo").forEach(b => b.onclick = () => Atlas.fijarAnio(+b.dataset.anio));
  const orientacion = Atlas.estimarOrientacion();
  if (orientacion) {
    const nombres = { izquierda: "Izquierda", centroizquierda: "Centroizquierda", centro: "Centro", centroderecha: "Centroderecha", derecha: "Derecha" };
    $("#orientacionNota").textContent = `${orientacion.n} presidencias en la serie (1982–${orientacion.corte}); frecuencias históricas ponderadas, no probabilidad calibrada de ganar.`;
    $("#orientacionIdeologias").innerHTML = orientacion.ideologias.map(x => `<div class="orientacion-fila"><span>${escapar(nombres[x.valor] || x.valor)}</span><span class="bar"><b style="width:${(x.probabilidad * 100).toFixed(1)}%"></b></span><strong>${Math.round(x.probabilidad * 100)}%</strong></div>`).join("");
    $("#orientacionPartidos").innerHTML = orientacion.partidos.slice(0, 6).map(x => `<span class="pill">${escapar(x.valor)} ${Math.round(x.probabilidad * 100)}%</span>`).join("");
    $("#regimenContexto").textContent = `Contexto histórico separado: ${orientacion.regimen.aniosDeFacto} de ${orientacion.regimen.total} años del panel están marcados como militares o de facto (${Math.round(orientacion.regimen.porcentaje * 100)}%). Es una frecuencia histórica, no una predicción de dictadura.`;
    $("#orientacionHistoria").innerHTML = orientacion.historia.map(d => `<tr><td>${d.anio}</td><td>${escapar(d.presidente)}</td><td>${escapar(d.partido)}</td><td>${escapar(nombres[d.ideologia] || d.ideologia)} · ${escapar(d.certeza)}</td><td>${escapar(d.regimen_electoral)}</td><td>${escapar(d.economia || "Sin dato comparativo")}</td><td>${escapar(d.social || "Sin dato comparativo")}</td><td>${escapar(d.institucional || "Sin dato comparativo")}</td><td>${escapar(d.territorial || "Sin dato comparativo")}</td><td>${escapar(d.relaciones_exteriores || "Sin dato comparativo")}</td><td>${escapar(d.coalicion_gobierno || "—")} · ${escapar(d.periodo_gobierno || "—")}</td><td>${escapar(d.desacuerdo_explicito || d.nota || "—")}<br><a href="${escapar(d.fuente_eleccion)}" target="_blank" rel="noopener">Elección ↗</a> · ${(d.fuentes_comparables || d.fuente_ideologia || "").split(";").filter(Boolean).map((url,i)=>`<a href="${escapar(url.trim())}" target="_blank" rel="noopener">Fuente ${i+1} ↗</a>`).join(" · ")}</td></tr>`).join("");
  } else {
    $("#orientacionNota").textContent = "Falta la tabla curada de orientación presidencial. Recalcula el snapshot para cargar data_raw/07_orientacion_presidencial.csv.";
  }
};

Atlas.vistas.metodo = () => {
  $("#metodoFecha").textContent = new Date(Atlas.datos.generado).toLocaleString("es-BO");
  const definitivo = Atlas.datos.dataset_definitivo || {};
  $("#metodoCifras").textContent = `${Atlas.filas.length} años · ${definitivo.documentos ?? "—"} documentos · ${definitivo.oraciones ?? "—"} oraciones · ${Atlas.datos.choques.length} choques · ${Atlas.datos.conflictos.length} conflictos · ${Atlas.datos.orientacion_presidencial?.length ?? 0} presidencias con partido e ideología`;
  const diccionario = [
    ['anio','Año calendario; unidad: año',`${Atlas.filas[0]?.anio}–${Atlas.filas.at(-1)?.anio}`,'Series históricas; fronteras entre fuentes deben auditarse.'],
    ['autoridades','Nombre(s) de autoridades registradas; texto',`${Atlas.filas.filter(x=>x.autoridades).length} años con dato`,'No normalizado; no usar como variable categórica sin limpieza.'],
    ['cambios','Cambios de autoridad estimados; conteo',`${Atlas.filas.filter(x=>x.cambios!=null).length} años con dato`,'Criterio fuente puede variar; confirmar eventos.'],
    ['militar','Proporción de años militares/de facto; 0–1',`${Atlas.filas.filter(x=>x.militar!=null).length} años con dato`,'Cobertura parcial y definición histórica heterogénea.'],
    ['conflicto_armado','Indicador de conflicto; escala fuente',`${Atlas.filas.filter(x=>x.conflicto_armado!=null).length} años con dato`,'No convertir directamente a causalidad.'],
    ['golpe','Indicador de golpe/transición; escala fuente',`${Atlas.filas.filter(x=>x.golpe!=null).length} años con dato`,'Cobertura y criterios requieren revisión histórica.'],
    ['crisis','Indicador de crisis política; escala fuente',`${Atlas.filas.filter(x=>x.crisis!=null).length} años con dato`,'No confundir ausencia de registro con ausencia de crisis.'],
    ['reforma','Marcador de reforma; escala fuente',`${Atlas.filas.filter(x=>x.reforma!=null).length} años con dato`,'Revisión independiente previa a inferencia.'],
    ['tono','Balance tonal del corpus; score',`${Atlas.filas.filter(x=>x.tono!=null).length} años con dato`,'Cobertura depende de documentos/oraciones por año.'],
    ['temas','Peso relativo de temas; proporción',`${Atlas.filas.filter(x=>x.oraciones>0).length} años con texto`,'Tema es detección documental, no opinión pública.'],
  ];
  const hostDic = document.querySelector('#atlasDiccionario');
  if(hostDic) hostDic.innerHTML = diccionario.map(r=>`<tr><td>${escapar(r[0])}</td><td>${escapar(r[1])}</td><td>${escapar(r[2])}</td><td>${escapar(r[3])}</td></tr>`).join('');
  const inicio = Atlas.filas[0]?.anio, fin = Atlas.filas.at(-1)?.anio;
  $("#datasetTitulo").textContent = `${Atlas.filas.length} registros · ${inicio}–${fin}`;
  $("#datasetAnualFilas").innerHTML = Atlas.filas.map(f => `<tr><td>${f.anio}</td><td>${escapar(f.autoridades || "—")}</td><td>${escapar(f.cambios ?? "—")}</td><td>${escapar(f.transicion ?? "—")}</td><td>${escapar(f.militar ?? "—")}</td><td>${escapar(f.conflicto_armado ?? "—")}</td><td>${escapar(f.golpe ?? "—")}</td><td>${escapar(f.crisis ?? "—")}</td><td>${escapar(f.reforma ?? "—")}</td><td>${escapar(f.notas || "—")}</td></tr>`).join("");
};

Atlas.cargarRadarPolitico = async () => {
  const estado = $("#radarEstado"), lista = $("#radarMenciones");
  if (!estado || !lista) return;
  try {
    const respuesta = await fetch("data/candidatos-potenciales.json", { cache: "no-store" });
    if (!respuesta.ok) throw new Error("No se encontró el snapshot del radar.");
    const datos = await respuesta.json();
    estado.textContent = datos.consultado
      ? `Actualizado: ${new Date(datos.consultado).toLocaleString("es-BO")} · ${datos.menciones.length} menciones`
      : "Aún no hay datos. Abre Operación y pulsa «Actualizar radar de candidaturas».";
    lista.innerHTML = datos.menciones.length ? datos.menciones.map(m => `<article class="radar-item"><div class="smallcap">${escapar(m.medio || "Fuente de prensa")} · ${m.publicado ? new Date(m.publicado).toLocaleDateString("es-BO") : "fecha no disponible"}</div><a href="${escapar(m.url)}" target="_blank" rel="noopener noreferrer">${escapar(m.titulo)} ↗</a><div class="radar-tags"><span>Posible candidatura: mención periodística</span><span>Partido: por verificar</span><span>Ideología: por verificar</span></div></article>`).join("") : "";
    if (datos.errores?.length) estado.textContent += ` · ${datos.errores.length} consulta(s) fallaron`;
  } catch (error) {
    estado.textContent = "No se pudo cargar el radar. Abre Operación para revisar la conexión y actualizarlo.";
  }
};

Atlas.reconstruir = async () => {
  const mensaje = $("#reconstruirMensaje");
  mensaje.textContent = "Recalculando…";
  try {
    const respuesta = await (await fetch("/api/atlas/reconstruir", { method: "POST" })).json();
    mensaje.textContent = respuesta.mensaje;
    if (respuesta.ok) setTimeout(() => location.reload(), 900);
  } catch (error) { mensaje.textContent = "El servidor R no responde. Confirma que el modo operativo esté iniciado."; }
};

Atlas.iniciar = () => {
  $("#serieClave").innerHTML = Object.entries(Atlas.series).map(([k, s]) => `<option value="${k}">${escapar(s.nombre)}</option>`).join("");
  $("#predSerie").innerHTML = Object.entries(Atlas.series).filter(([k]) => ["cambios", "tono", "conflicto", ...Atlas.temas.map(t => "eje_" + t)].includes(k)).map(([k, s]) => `<option value="${k}">${escapar(s.nombre)}</option>`).join("");
  $("#temaClave").innerHTML = Atlas.temas.map(t => `<option value="${t}">${escapar(Atlas.nombreTema(t))}</option>`).join("");
  const opcionesPeriodo = Atlas.datos.periodos.map((p, i) => `<option value="${i}">${escapar(p.nombre)}</option>`).join("");
  $("#periodoA").innerHTML = opcionesPeriodo; $("#periodoB").innerHTML = opcionesPeriodo;
  $("#periodoA").value = 6; $("#periodoB").value = 8;
  $("#zoomPeriodos").innerHTML = '<button class="secondary" data-i="">Todo</button>' + Atlas.datos.periodos.map((p, i) => `<button class="secondary" data-i="${i}">${p.inicio}</button>`).join("");
  $$("#zoomPeriodos button").forEach(b => b.onclick = () => { const p = Atlas.datos.periodos[+b.dataset.i]; Atlas.estado.zoom = b.dataset.i === "" ? null : [p.inicio, p.fin]; Atlas.vistas.series(); });
  $$(".nav button").forEach(b => b.onclick = () => Atlas.irA(b.dataset.view));
  ["#serieClave", "#serieVentana", "#serieBanda", "#serieRuptura", "#periodoA", "#periodoB"].forEach(s => $(s).oninput = Atlas.vistas.series);
  $("#temaClave").oninput = Atlas.vistas.temas;
  $("#anomUmbral").oninput = Atlas.vistas.anomalias;
  ["#predSerie", "#predHorizonte", "#predMemoria", "#predCautela", "#predEscenario", "#predUmbral"].forEach(s => $(s).oninput = Atlas.vistas.predicciones);
  $("#anioSelector").oninput = e => Atlas.fijarAnio(+e.target.value);
  $("#anioPlay").onclick = Atlas.reproducir;
  $("#bReconstruir").onclick = Atlas.reconstruir;
  Atlas.estado.vista = "inicio";
  Atlas.fijarAnio(2026);
  Atlas.vistas.inicio();
  Atlas.cargarRadarPolitico();
};
document.addEventListener("DOMContentLoaded", Atlas.iniciar);
