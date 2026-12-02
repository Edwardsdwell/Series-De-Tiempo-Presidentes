Atlas.dibujar = (svg, opciones) => {
  const { puntos, suave = [], banda = 0, rupturas = [], marcas = [], dominio, proyeccion, anio, alAnio, formato = v => v.toFixed(2) } = opciones;
  const ancho = 1000, alto = opciones.alto || 430, margen = { i: 58, d: 22, s: 24, b: 40 };
  const piso0 = v => (opciones.cero ? Math.max(0, v) : v);
  const [x0, x1] = dominio || [puntos[0].x, proyeccion ? proyeccion.anios.at(-1) : puntos.at(-1).x];
  const visibles = puntos.filter(p => p.x >= x0 && p.x <= x1);
  const valores = visibles.map(p => p.y).concat(proyeccion ? proyeccion.alto.concat(proyeccion.bajo) : [], banda ? suave.filter(s => s.x >= x0 && s.x <= x1).flatMap(s => [piso0(s.y - banda * s.s), s.y + banda * s.s]) : []);
  let y0 = Math.min(...valores), y1 = Math.max(...valores);
  const holgura = (y1 - y0) * 0.08 || 0.5;
  y0 -= holgura; y1 += holgura;
  if (opciones.cero) y0 = 0;
  const sx = x => margen.i + (x - x0) / (x1 - x0 || 1) * (ancho - margen.i - margen.d);
  const sy = y => alto - margen.b - (y - y0) / (y1 - y0 || 1) * (alto - margen.s - margen.b);
  const linea = lista => lista.map((p, i) => (i ? "L" : "M") + sx(p.x).toFixed(1) + " " + sy(p.y).toFixed(1)).join(" ");
  let salida = '<defs><linearGradient id="relleno" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="#52c4de" stop-opacity=".34"/><stop offset="1" stop-color="#52c4de" stop-opacity="0"/></linearGradient></defs>';
  Atlas.datos.periodos.forEach((p, i) => {
    const a = Math.max(p.inicio, x0), b = Math.min(p.fin + 1, x1);
    if (b <= a) return;
    salida += `<rect class="periodo-sombra${i % 2 ? " alterno" : ""}" x="${sx(a)}" y="${margen.s}" width="${sx(b) - sx(a)}" height="${alto - margen.s - margen.b}"/>`;
    if (sx(b) - sx(a) > 70) salida += `<text class="periodo-etiqueta" x="${sx(a) + 6}" y="${margen.s + 13}">${p.nombre.length > (sx(b) - sx(a)) / 6.2 ? p.nombre.slice(0, Math.floor((sx(b) - sx(a)) / 6.2)) + "…" : p.nombre}</text>`;
  });
  for (let i = 0; i < 5; i++) {
    const y = y0 + (y1 - y0) * i / 4;
    salida += `<line class="chart-grid" x1="${margen.i}" x2="${ancho - margen.d}" y1="${sy(y)}" y2="${sy(y)}"/><text class="chart-axis" x="8" y="${sy(y) + 4}">${formato(y)}</text>`;
  }
  for (let i = 0; i < 7; i++) {
    const x = x0 + (x1 - x0) * i / 6;
    salida += `<text class="chart-axis" x="${sx(x) - 16}" y="${alto - 14}">${Math.round(x)}</text>`;
  }
  if (banda && suave.length) {
    const tramo = suave.filter(s => s.x >= x0 && s.x <= x1);
    const techo = tramo.map(s => ({ x: s.x, y: s.y + banda * s.s })), piso = tramo.map(s => ({ x: s.x, y: piso0(s.y - banda * s.s) })).reverse();
    salida += `<path class="banda" d="${linea(techo)} L ${linea(piso).slice(1)} Z"/>`;
  }
  salida += `<path class="chart-area" d="${linea(visibles)} L ${sx(visibles.at(-1).x)} ${alto - margen.b} L ${sx(visibles[0].x)} ${alto - margen.b} Z"/>`;
  salida += `<path class="linea-cruda" d="${linea(visibles)}"/>`;
  if (suave.length) salida += `<path class="chart-line" d="${linea(suave.filter(s => s.x >= x0 && s.x <= x1))}"/>`;
  rupturas.filter(r => r.anio >= x0 && r.anio <= x1).forEach(r => {
    salida += `<line class="ruptura" x1="${sx(r.anio)}" x2="${sx(r.anio)}" y1="${margen.s}" y2="${alto - margen.b}"/><text class="ruptura-etiqueta" x="${sx(r.anio) + 4}" y="${alto - margen.b - 8}">${r.anio}</text>`;
  });
  marcas.filter(m => m.anio >= x0 && m.anio <= x1).forEach(m => {
    salida += `<circle class="marca-evento" cx="${sx(m.anio)}" cy="${margen.s + 4}" r="${2 + m.impacto}"><title>${m.anio} · ${m.evento}</title></circle>`;
  });
  if (proyeccion) {
    const futuro = proyeccion.anios.map((a, i) => ({ x: a, y: proyeccion.mediana[i] }));
    const techo = proyeccion.anios.map((a, i) => ({ x: a, y: proyeccion.alto[i] })), piso = proyeccion.anios.map((a, i) => ({ x: a, y: proyeccion.bajo[i] })).reverse();
    salida += `<rect class="zona-futuro" x="${sx(proyeccion.anios[0] - 1)}" y="${margen.s}" width="${ancho - margen.d - sx(proyeccion.anios[0] - 1)}" height="${alto - margen.s - margen.b}"/>`;
    salida += `<path class="banda proyectada" d="${linea(techo)} L ${linea(piso).slice(1)} Z"/>`;
    salida += `<path class="linea-proyectada" d="${linea([{ x: puntos.at(-1).x, y: puntos.at(-1).y }].concat(futuro))}"/>`;
  }
  if (anio && anio >= x0 && anio <= x1) salida += `<line class="cursor" x1="${sx(anio)}" x2="${sx(anio)}" y1="${margen.s}" y2="${alto - margen.b}"/>`;
  svg.setAttribute("viewBox", `0 0 ${ancho} ${alto}`);
  svg.innerHTML = salida;
  if (alAnio) {
    const mover = e => {
      if (e.type === "pointermove" && !e.buttons) return;
      const r = svg.getBoundingClientRect(), x = (e.clientX - r.left) / r.width * ancho;
      alAnio(Math.round(acotar(x0 + (x - margen.i) / (ancho - margen.i - margen.d) * (x1 - x0), 1825, 2026)));
    };
    svg.onpointerdown = mover;
    svg.onpointermove = mover;
  }
  svg.style.cursor = alAnio ? "ew-resize" : "default";
};

Atlas.dibujarDispersion = (svg, registros, umbral, alAnio) => {
  const ancho = 1000, alto = 300, margen = { i: 50, d: 20, s: 16, b: 34 };
  const sx = x => margen.i + (x - 1825) / 201 * (ancho - margen.i - margen.d), sy = y => alto - margen.b - y * (alto - margen.s - margen.b);
  let salida = `<line class="chart-grid" x1="${margen.i}" x2="${ancho - margen.d}" y1="${sy(umbral)}" y2="${sy(umbral)}" stroke-dasharray="5 4" style="stroke:var(--warn)"/><text class="chart-axis" x="8" y="${sy(umbral) + 4}">${Math.round(umbral * 100)}%</text>`;
  for (let a = 1825; a <= 2025; a += 25) salida += `<text class="chart-axis" x="${sx(a) - 14}" y="${alto - 10}">${a}</text>`;
  registros.forEach(r => { salida += `<circle class="punto-rareza${r.rareza >= umbral ? " marcado" : ""}" data-anio="${r.anio}" cx="${sx(r.anio)}" cy="${sy(r.rareza)}" r="${r.rareza >= umbral ? 5 : 3}"><title>${r.anio}</title></circle>`; });
  svg.setAttribute("viewBox", `0 0 ${ancho} ${alto}`);
  svg.innerHTML = salida;
  svg.querySelectorAll(".punto-rareza").forEach(c => c.onclick = () => alAnio(+c.dataset.anio));
};
