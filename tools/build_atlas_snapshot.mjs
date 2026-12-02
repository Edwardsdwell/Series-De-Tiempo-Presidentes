import fs from 'node:fs';
import path from 'node:path';
import { DatabaseSync } from 'node:sqlite';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const dbPath = path.join(root, 'data_clean', 'bolivia_dataset.sqlite');
const atlasPath = path.join(root, 'app', 'data', 'atlas-data.js');
const readAtlas = () => JSON.parse(fs.readFileSync(atlasPath, 'utf8').replace(/^window\.ATLAS\s*=\s*/, '').replace(/;\s*$/, ''));
if (!fs.existsSync(dbPath)) throw new Error('Falta data_clean/bolivia_dataset.sqlite. Construye primero el paso 07.');

const atlas = readAtlas();
const db = new DatabaseSync(dbPath, { readOnly: true });
const yearRows = db.prepare(`SELECT year AS anio, authorities AS autoridades, n_authorities AS cantidad_autoridades,
  changes_est AS cambios, transition_year AS transicion, military_or_de_facto_year AS militar,
  war_conflict AS conflicto_armado, coup_transition AS golpe, political_crisis AS crisis,
  reform_marker AS reforma, event_notes AS notas FROM annual_panel ORDER BY year`).all();
if (!yearRows.length) throw new Error('annual_panel está vacío; no se modificó el snapshot actual.');
const byYear = new Map(yearRows.map(row => [Number(row.anio), row]));
atlas.anios = atlas.anios.map(row => {
  const definitive = byYear.get(Number(row.anio));
  return definitive ? { ...row, ...definitive, anio: Number(definitive.anio) } : row;
});
const tableExists = db.prepare("SELECT 1 FROM sqlite_master WHERE type='table' AND name=?");
const count = (table) => tableExists.get(table)
  ? Number(db.prepare(`SELECT COUNT(*) AS n FROM ${table}`).get().n) : 0;
atlas.orientacion_presidencial = tableExists.get('presidential_orientation')
  ? db.prepare('SELECT * FROM presidential_orientation ORDER BY anio').all()
  : [];
atlas.dataset_definitivo = {
  fuente: 'data_clean/bolivia_dataset.sqlite', anios_panel: count('annual_panel'),
  documentos: count('documents'), oraciones: count('sentences'),
  eventos_electorales: count('electoral_events'), orientaciones_presidenciales: count('presidential_orientation'),
  notas: 'Panel anual leído directamente desde SQLite; las capas analíticas conservan sus tablas de salida del pipeline.',
};
atlas.generado = new Date().toISOString().replace(/\.\d{3}Z$/, 'Z');
db.close();
const tempPath = `${atlasPath}.tmp`;
fs.writeFileSync(tempPath, `window.ATLAS = ${JSON.stringify(atlas)};\n`, 'utf8');
fs.renameSync(tempPath, atlasPath);
console.log(`Snapshot actualizado desde SQLite: ${yearRows.length} años, ${atlas.dataset_definitivo.documentos} documentos y ${atlas.dataset_definitivo.orientaciones_presidenciales} clasificaciones políticas.`);
