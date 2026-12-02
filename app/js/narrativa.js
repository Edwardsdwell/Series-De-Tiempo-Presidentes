Atlas.texto = {};

Atlas.texto.eventosCercanos = (anio, radio = 1) => {
  const cerca = lista => lista.filter(e => Math.abs(e.anio - anio) <= radio);
  return {
    choques: cerca(Atlas.datos.choques).sort((a, b) => b.impacto - a.impacto),
    conflictos: cerca(Atlas.datos.conflictos).sort((a, b) => b.intensidad - a.intensidad),
    elecciones: cerca(Atlas.datos.elecciones),
    economia: cerca(Atlas.datos.economia),
  };
};

Atlas.texto.anio = anio => {
  const fila = Atlas.porAnio.get(anio), periodo = Atlas.periodoDe(anio);
  const { choques, conflictos, elecciones, economia } = Atlas.texto.eventosCercanos(anio, 0);
  const frases = [];
  const gobernantes = fila.autoridades ? fila.autoridades.split(";").map(x => x.trim()) : [];
  if (gobernantes.length > 1) frases.push(`${gobernantes.length} autoridades compartieron el año (${gobernantes.slice(0, 3).join(", ")}${gobernantes.length > 3 ? "…" : ""}): el mando cambió de manos ${fila.cambios} ${fila.cambios === 1 ? "vez" : "veces"}.`);
  else if (gobernantes.length === 1) frases.push(`${gobernantes[0]} gobernó el año sin relevo.`);
  if (fila.militar === 1) frases.push("Fue un año de régimen militar o de facto.");
  if (fila.golpe === 1) frases.push("Las cronologías registran un golpe o una transición forzada.");
  if (fila.conflicto_armado === 1) frases.push("Hubo guerra o conflicto armado.");
  if (fila.crisis === 1) frases.push("Se marca como crisis política.");
  if (fila.reforma === 1) frases.push("Es un año de reformas.");
  choques.slice(0, 2).forEach(c => frases.push(`${c.evento}: ${c.lectura.toLowerCase()} (impacto ${c.impacto}/5).`));
  conflictos.slice(0, 1).forEach(c => frases.push(`Conflicto social — ${c.evento}, intensidad ${c.intensidad}/5, ${c.sector.toLowerCase()} demandando ${c.demanda.toLowerCase()}.`));
  elecciones.forEach(e => frases.push(`Elecciones: ${e.hito.toLowerCase()}; ${e.lectura.toLowerCase()}`));
  economia.slice(0, 1).forEach(e => frases.push(`Economía: ${e.hito.toLowerCase()} (${e.lectura.toLowerCase()}).`));
  if (fila.notas) frases.push(fila.notas.split("|")[0].trim());
  const gemelos = Atlas.gemelos(anio, 2).map(g => g.anio);
  return {
    titulo: `${anio} · ${periodo ? periodo.nombre : ""}`,
    cuerpo: frases.length ? frases.join(" ") : "El archivo casi no registra eventos este año: silencio documental, no necesariamente calma.",
    gemelos,
  };
};

Atlas.texto.serie = (clave, puntos, suave, rupturas, ciclo) => {
  const serie = Atlas.series[clave];
  const ultimo = puntos.at(-1).x;
  const reciente = promedio(puntos.filter(p => p.x > ultimo - 10).map(p => p.y));
  const previo = promedio(puntos.filter(p => p.x > ultimo - 20 && p.x <= ultimo - 10).map(p => p.y));
  const global = promedio(puntos.map(p => p.y));
  const maximo = puntos.reduce((a, p) => (p.y > a.y ? p : a));
  const f = serie.formato;
  const partes = [`${serie.nombre}: el valor medio de toda la historia es ${f(global)}; su punto más alto llegó en ${maximo.x} (${f(maximo.y)}).`];
  if (valido(reciente) && valido(previo)) {
    const delta = reciente - previo, relativo = Math.abs(delta) / (Math.abs(previo) || 1);
    partes.push(relativo < 0.1 ? `En la última década (${f(reciente)}) casi no se movió frente a la anterior.` : `En la última década (${f(reciente)}) ${delta > 0 ? "subió" : "bajó"} un ${Math.round(relativo * 100)}% frente a la anterior (${f(previo)}).`);
  }
  if (rupturas.length) {
    const mayor = rupturas.reduce((a, r) => (Math.abs(r.despues - r.antes) > Math.abs(a.despues - a.antes) ? r : a));
    const periodo = Atlas.periodoDe(mayor.anio);
    partes.push(`El mayor cambio de régimen aparece en ${mayor.anio} (${periodo ? periodo.nombre : ""}): la serie pasó de ${f(mayor.antes)} a ${f(mayor.despues)}.`);
  } else partes.push("No se detectan rupturas con esta sensibilidad: la serie se comporta como un solo régimen.");
  if (ciclo) partes.push(`Hay un eco cada ~${ciclo.lag} años (correlación ${ciclo.r.toFixed(2)}): los episodios intensos tienden a repetirse con ese ritmo.`);
  return partes.join(" ");
};

Atlas.texto.comparacion = (clave, a, b) => {
  const sa = Atlas.estadisticasPeriodo(a, clave), sb = Atlas.estadisticasPeriodo(b, clave);
  if (!valido(sa.media) || !valido(sb.media)) return "Uno de los periodos no tiene datos para esta serie.";
  const f = Atlas.series[clave].formato, razon = sb.media / (sa.media || 1e-9);
  const contraste = Math.abs(razon - 1) < 0.1 ? "prácticamente al mismo nivel que" : razon > 1 ? `${razon.toFixed(1)} veces el nivel de` : `${(1 / razon).toFixed(1)} veces por debajo de`;
  return `${b.nombre} (${f(sb.media)}) está ${contraste} ${a.nombre} (${f(sa.media)}). ${sb.dispersion > sa.dispersion * 1.3 ? "Además fue más errático." : sb.dispersion < sa.dispersion * 0.7 ? "Además fue más estable." : "La variabilidad es similar."}`;
};

Atlas.texto.anomalia = registro => {
  const nombres = { cambios: "cambios de mando", transicion: "transición", militar: "régimen militar", conflicto_armado: "guerra", golpe: "golpe", crisis: "crisis política", reforma: "reformas", tono: "tono del lenguaje", volumen: "volumen documental", choque: "choques históricos", conflicto: "conflicto social" };
  const razones = registro.factores.filter(x => x.z > 0.8).map(x => nombres[x.variable] || x.variable);
  const contexto = Atlas.texto.eventosCercanos(registro.anio, 1);
  const evento = contexto.choques[0] || contexto.conflictos[0];
  const base = razones.length ? `Se aparta del patrón por ${razones.join(", ")}.` : "Su combinación de rasgos no se parece a la de sus vecinos.";
  return evento ? `${base} Cerca de ese año: ${evento.evento}.` : `${base} No hay un evento catalogado cercano: conviene revisar fuentes.`;
};

Atlas.texto.proyeccion = (resultado, clave, parametros) => {
  const serie = Atlas.series[clave], f = serie.formato, h = parametros.horizonte;
  const final = resultado.mediana.at(-1), bajo = resultado.bajo.at(-1), alto = resultado.alto.at(-1);
  const anioFinal = resultado.anios.at(-1);
  const delta = final - resultado.nivelReciente;
  const relativo = Math.abs(delta) / (Math.abs(resultado.nivelReciente) || 1);
  const direccion = relativo < 0.08 ? "se mantendría cerca del nivel actual" : delta > 0 ? "subiría" : "bajaría";
  const escenarios = { continuidad: "Si el presente continúa", retorno: "Si el país regresa a su promedio histórico", choque: "Si vuelven los choques externos como en el pasado" };
  const ancho = Math.abs(alto - bajo) / (Math.abs(final) || 1);
  const partes = [`${escenarios[parametros.escenario]}, ${serie.nombre.toLowerCase()} ${direccion} hacia ${anioFinal}: ${f(final)} como cifra central (rango ${f(bajo)} a ${f(alto)}).`];
  partes.push(ancho > 1.2 ? "El rango es amplio: la historia boliviana reciente da poca base para fijar un número." : "El rango es estrecho: la serie ha sido bastante regular.");
  const periodoComparable = Atlas.datos.periodos.map(p => ({ p, m: Atlas.estadisticasPeriodo(p, clave).media })).filter(x => valido(x.m)).sort((a, b) => Math.abs(a.m - final) - Math.abs(b.m - final))[0];
  if (periodoComparable) partes.push(`Ese nivel se parece al de «${periodoComparable.p.nombre}» (${f(periodoComparable.m)}).`);
  if (parametros.escenario === "choque") partes.push(`Se asume ${(resultado.probabilidadChoque * 100).toFixed(0)}% de probabilidad anual de un choque de impacto alto, según su frecuencia histórica.`);
  if (h > 25) partes.push("A más de 25 años la incertidumbre domina: léase como ejercicio, no como pronóstico.");
  return partes.join(" ");
};
