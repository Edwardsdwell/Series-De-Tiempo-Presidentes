const Atlas = { datos: window.ATLAS, estado: { anio: 2026, escuchas: [] } };
Atlas.filas = Atlas.datos.anios;
Atlas.porAnio = new Map(Atlas.filas.map(fila => [fila.anio, fila]));
Atlas.temas = Atlas.datos.temas;
Atlas.nombreTema = tema => tema.replaceAll("_", " ").replace("educ salud", "educación y salud");

const valido = valor => valor !== null && valor !== undefined && Number.isFinite(valor);
const promedio = valores => { const v = valores.filter(valido); return v.length ? v.reduce((a, b) => a + b, 0) / v.length : null; };
const desviacion = valores => { const v = valores.filter(valido), m = promedio(v); return v.length > 1 ? Math.sqrt(v.reduce((a, b) => a + (b - m) ** 2, 0) / (v.length - 1)) : 0; };
const acotar = (valor, minimo, maximo) => Math.min(maximo, Math.max(minimo, valor));

Atlas.maximoPorAnio = (lista, campo) => {
  const mapa = new Map();
  lista.forEach(item => mapa.set(item.anio, Math.max(mapa.get(item.anio) || 0, item[campo])));
  return mapa;
};
Atlas.mapaChoques = Atlas.maximoPorAnio(Atlas.datos.choques, "impacto");
Atlas.mapaConflictos = Atlas.maximoPorAnio(Atlas.datos.conflictos, "intensidad");

Atlas.series = {
  cambios: { nombre: "Cambios de mando por año", unidad: "cambios", valor: f => f.cambios, formato: v => v.toFixed(2) },
  militar: { nombre: "Años militares o de facto", unidad: "proporción", valor: f => f.militar, formato: v => Math.round(v * 100) + "%" },
  tono: { nombre: "Tono del lenguaje histórico", unidad: "balance", valor: f => (f.oraciones >= 5 ? f.tono : null), formato: v => v.toFixed(2) },
  conflicto: { nombre: "Intensidad del conflicto social", unidad: "escala 0–5", valor: f => Atlas.mapaConflictos.get(f.anio) || 0, formato: v => v.toFixed(1) },
  choque: { nombre: "Impacto de choques históricos", unidad: "escala 0–5", valor: f => Atlas.mapaChoques.get(f.anio) || 0, formato: v => v.toFixed(1) },
};
Atlas.temas.forEach(tema => {
  Atlas.series["eje_" + tema] = { nombre: "Peso del tema: " + Atlas.nombreTema(tema), unidad: "proporción del discurso", valor: f => (f.oraciones >= 5 ? f["eje_" + tema] : null), formato: v => Math.round(v * 100) + "%" };
});

Atlas.puntos = clave => Atlas.filas.map(f => ({ x: f.anio, y: Atlas.series[clave].valor(f) })).filter(p => valido(p.y));

Atlas.suavizar = (puntos, ventana) => puntos.map(p => {
  const vecinos = puntos.filter(q => Math.abs(q.x - p.x) <= ventana / 2);
  const valores = vecinos.map(q => q.y);
  const m = promedio(valores), s = desviacion(valores);
  return { x: p.x, y: m, s };
});

Atlas.rupturas = (puntos, sensibilidad) => {
  const n = puntos.length;
  if (n < 16) return [];
  const suma = [0], cuadrados = [0];
  puntos.forEach(p => { suma.push(suma.at(-1) + p.y); cuadrados.push(cuadrados.at(-1) + p.y * p.y); });
  const sse = (a, b) => { const k = b - a, s = suma[b] - suma[a]; return cuadrados[b] - cuadrados[a] - s * s / k; };
  const varianza = desviacion(puntos.map(p => p.y)) ** 2;
  const penalizacion = sensibilidad * varianza * Math.log(n);
  const cortes = [];
  const dividir = (a, b) => {
    if (b - a < 12) return;
    let mejor = null;
    for (let k = a + 6; k <= b - 6; k++) {
      const ganancia = sse(a, b) - sse(a, k) - sse(k, b);
      if (!mejor || ganancia > mejor.ganancia) mejor = { k, ganancia };
    }
    if (mejor && mejor.ganancia > penalizacion) { cortes.push(mejor.k); dividir(a, mejor.k); dividir(mejor.k, b); }
  };
  dividir(0, n);
  return cortes.sort((a, b) => a - b).map(k => {
    const antes = promedio(puntos.slice(Math.max(0, k - 10), k).map(p => p.y));
    const despues = promedio(puntos.slice(k, k + 10).map(p => p.y));
    return { anio: puntos[k].x, antes, despues };
  });
};

Atlas.ciclo = puntos => {
  const ys = puntos.map(p => p.y), m = promedio(ys), v = ys.reduce((a, b) => a + (b - m) ** 2, 0);
  const correlacion = lag => ys.slice(lag).reduce((a, y, i) => a + (y - m) * (ys[i] - m), 0) / v;
  let mejor = null;
  for (let lag = 3; lag <= Math.min(40, ys.length >> 1); lag++) {
    const r = correlacion(lag);
    if (r > correlacion(lag - 1) && r >= correlacion(lag + 1) && (!mejor || r > mejor.r)) mejor = { lag, r };
  }
  return mejor && mejor.r > 0.12 ? mejor : null;
};

Atlas.periodoDe = anio => Atlas.datos.periodos.find(p => anio >= p.inicio && anio <= p.fin);

Atlas.estadisticasPeriodo = (periodo, clave) => {
  const valores = Atlas.filas.filter(f => f.anio >= periodo.inicio && f.anio <= periodo.fin).map(Atlas.series[clave].valor);
  return { media: promedio(valores), dispersion: desviacion(valores), n: valores.filter(valido).length };
};

Atlas.vectorHistorico = anio => {
  const ventana = Atlas.filas.filter(f => f.anio > anio - 5 && f.anio <= anio);
  const cercanos = a => { let m = 0; for (let d = -2; d <= 2; d++) m = Math.max(m, a.get(anio + d) || 0); return m; };
  const conTexto = ventana.filter(f => f.oraciones >= 5);
  return [
    promedio(ventana.map(f => f.cambios)),
    promedio(ventana.map(f => f.militar)),
    promedio(conTexto.map(f => f.tono)),
    cercanos(Atlas.mapaConflictos) / 5,
    cercanos(Atlas.mapaChoques) / 5,
    ...Atlas.temas.map(t => promedio(conTexto.map(f => f["eje_" + t]))),
  ];
};

Atlas.gemelos = (anio, cantidad = 3, distanciaMinima = 12) => {
  const candidatos = Atlas.filas.map(f => ({ anio: f.anio, v: Atlas.vectorHistorico(f.anio) }));
  const dimensiones = candidatos[0].v.length;
  const escala = Array.from({ length: dimensiones }, (_, i) => desviacion(candidatos.map(c => c.v[i])) || 1);
  const objetivo = Atlas.vectorHistorico(anio);
  return candidatos
    .filter(c => Math.abs(c.anio - anio) >= distanciaMinima)
    .map(c => {
      let suma = 0, usadas = 0;
      objetivo.forEach((valor, i) => { if (valido(valor) && valido(c.v[i])) { suma += ((valor - c.v[i]) / escala[i]) ** 2; usadas++; } });
      return { anio: c.anio, distancia: usadas >= 3 ? Math.sqrt(suma / usadas) : Infinity };
    })
    .sort((a, b) => a.distancia - b.distancia)
    .filter((c, i, lista) => lista.slice(0, i).every(previo => Math.abs(previo.anio - c.anio) > 4))
    .slice(0, cantidad);
};

Atlas.generadorAleatorio = semilla => () => { semilla = (semilla * 1664525 + 1013904223) % 4294967296; return semilla / 4294967296; };

Atlas.proyectar = ({ clave, horizonte, memoria, cautela, escenario }) => {
  const todos = Atlas.puntos(clave);
  const ultimo = todos.at(-1).x;
  const base = todos.filter(p => p.x > ultimo - memoria);
  const ys = base.map(p => p.y);
  const nivelReciente = promedio(ys.slice(-15));
  const nivelMemoria = promedio(ys);
  const centro = escenario === "retorno" ? nivelMemoria : nivelReciente;
  const media = promedio(ys);
  const covarianza = ys.slice(1).reduce((a, y, i) => a + (y - media) * (ys[i] - media), 0);
  const persistencia = acotar(covarianza / (ys.reduce((a, y) => a + (y - media) ** 2, 0) || 1), 0, 0.95);
  const residuos = ys.slice(1).map((y, i) => y - centro - persistencia * (ys[i] - centro));
  const aleatorio = Atlas.generadorAleatorio(2026);
  const probabilidadChoque = escenario === "choque" ? Atlas.datos.choques.filter(c => c.impacto >= 4 && c.anio > ultimo - memoria).length / Math.min(memoria, 202) : 0;
  const salto = escenario === "choque" ? desviacion(ys) * 0.8 : 0;
  const minimo = clave === "tono" ? -Infinity : 0;
  const trayectorias = Array.from({ length: 700 }, () => {
    let actual = ys.at(-1), pulso = 0;
    const anuales = Array.from({ length: horizonte }, () => {
      if (aleatorio() < probabilidadChoque) pulso = salto;
      actual = centro + persistencia * (actual - centro) + residuos[Math.floor(aleatorio() * residuos.length)] + pulso;
      pulso *= 0.5;
      return Math.max(minimo, actual);
    });
    const historial = ys.slice(-4).concat(anuales);
    return anuales.map((_, h) => promedio(historial.slice(h, h + 5)));
  });
  const cuantil = (columna, q) => { const orden = columna.slice().sort((a, b) => a - b); return orden[Math.floor(acotar(q, 0, 1) * (orden.length - 1))]; };
  const cola = (1 - cautela) / 2;
  const columnas = Array.from({ length: horizonte }, (_, h) => trayectorias.map(t => t[h]));
  return {
    anios: Array.from({ length: horizonte }, (_, h) => ultimo + h + 1),
    mediana: columnas.map(c => cuantil(c, 0.5)),
    bajo: columnas.map(c => cuantil(c, cola)),
    alto: columnas.map(c => cuantil(c, 1 - cola)),
    nivelReciente, nivelMemoria, probabilidadChoque, persistencia,
    historia: base,
  };
};

Atlas.probabilidadTurbulencia = (umbral, memoria, horizonte) => {
  const ventana = Atlas.filas.filter(f => f.anio > 2026 - memoria);
  const tasa = (ventana.filter(f => f.cambios >= umbral).length + 0.5) / (ventana.length + 1);
  return { tasa, acumulada: 1 - Math.pow(1 - tasa, horizonte) };
};

Atlas.estimarOrientacion = () => {
  const datos = Atlas.orientacionPresidencial || Atlas.datos.orientacion_presidencial || [];
  if (!datos.length) return null;
  const corte = Math.max(...datos.map(d => +d.anio));
  const vidaMedia = 12;
  const ponderados = (campo) => {
    const sumas = new Map();
    for (const d of datos) {
      const valor = d[campo];
      if (!valor || valor === "") continue;
      const peso = Math.pow(0.5, (corte - +d.anio) / vidaMedia);
      sumas.set(valor, (sumas.get(valor) || 0) + peso);
    }
    const total = [...sumas.values()].reduce((a, b) => a + b, 0) || 1;
    return [...sumas].map(([valor, peso]) => ({ valor, probabilidad: peso / total }))
      .sort((a, b) => b.probabilidad - a.probabilidad);
  };
  const filas = Atlas.filas.filter(f => f.anio >= 1825 && f.anio <= corte);
  const aniosDeFacto = filas.filter(f => f.militar === 1).length;
  const categorias = ["izquierda", "centroizquierda", "centro", "centroderecha", "derecha"];
  const estimacionIdeologica = ponderados("ideologia");
  return {
    corte, n: datos.length,
    ideologias: categorias.map(valor => estimacionIdeologica.find(x => x.valor === valor) || { valor, probabilidad: 0 }),
    partidos: ponderados("partido"),
    regimen: { aniosDeFacto, total: filas.length, porcentaje: filas.length ? aniosDeFacto / filas.length : 0 },
    historia: datos.slice().sort((a, b) => b.anio - a.anio), vidaMedia,
  };
};
