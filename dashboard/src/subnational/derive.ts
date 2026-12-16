// Pure helpers for the "Where in the US" page: one stage's rows from the columnar places document, a region's
// row at every stage, the label colours and the number formats. No IO, no React.

import { PLACE_LABELS, type PlaceLabel, type PlaceStage, type PlacesDoc } from './contract.ts';

/** Label colours: the plant-backed labels in the brand blues, the readiness labels in the signal orange ramp,
 *  the rest muted (dark theme). */
export const LABEL_COLOR: Record<PlaceLabel, string> = {
  Established: '#1889b0',
  Emerging: '#62c5ee',
  Ready: '#f58229',
  Partial: '#ffc39e',
  'Site only': '#6b7280',
  Weak: '#374151',
  'Not covered': '#1f2937',
};

/** Plain-language meaning of each label (glossary id place_evidence carries the long form). */
export const LABEL_MEANING: Record<PlaceLabel, string> = {
  Established: 'An operating plant in this stage',
  Emerging: 'Plants under construction or announced, none operating yet',
  Ready: 'No plant yet, but a fitting site, a local signal (specialised industry or resource) and neighbouring-stage plants',
  Partial: 'A fitting site and one of: a local signal, neighbouring-stage plants',
  'Site only': 'A fitting industrial site, little else',
  Weak: 'Little evidence for this stage',
  'Not covered': 'No data source for this stage yet',
};

export interface PlaceRow {
  r: number;
  id: string;
  name: string;
  state: string;
  settlement: string;
  population: number | null;
  lat: number | null;
  lon: number | null;
  tier: string;
  shortlisted: boolean;
  label: PlaceLabel;
  labelCode: number;
  score: number | null;
  plantsOp: number;
  plantsPipe: number;
  capexOp: number;
  capexPipe: number;
  capOp: number | null;
  capPipe: number | null;
  adjacent: number;
  industries: string;
  signals: string;
  layers: string;
  lq: number | null;
  sites: number | null;
  siteAcres: number | null;
  sourcesDiffer: string;
}

/** Index of each (tech, stage) block of cells: cells are written block by block, so a block is a contiguous range. */
export function cellRange(doc: PlacesDoc, t: number, s: number): [number, number] {
  const c = doc.cells;
  let a = -1;
  let b = -1;
  for (let i = 0; i < c.t.length; i++) {
    if (c.t[i] === t && c.s[i] === s) {
      if (a < 0) a = i;
      b = i + 1;
    } else if (a >= 0) break;
  }
  return a < 0 ? [0, 0] : [a, b];
}

function rowAt(doc: PlacesDoc, i: number): PlaceRow {
  const c = doc.cells;
  const g = doc.regions;
  const r = c.r[i];
  return {
    r,
    id: g.id[r],
    name: g.name[r],
    state: g.state[r],
    settlement: g.settlement[r],
    population: g.population[r],
    lat: g.lat[r],
    lon: g.lon[r],
    tier: g.tier[r],
    shortlisted: g.shortlisted[r],
    label: PLACE_LABELS[c.l[i]],
    labelCode: c.l[i],
    score: c.e[i],
    plantsOp: c.po[i] ?? 0,
    plantsPipe: c.pp[i] ?? 0,
    capexOp: c.xo[i] ?? 0,
    capexPipe: c.xp[i] ?? 0,
    capOp: c.go[i],
    capPipe: c.gp[i],
    adjacent: c.a[i] ?? 0,
    industries: c.si[i],
    signals: c.ls[i],
    layers: c.ly[i],
    lq: c.lq[i],
    sites: c.fs[i],
    siteAcres: c.fa[i],
    sourcesDiffer: c.sd[i],
  };
}

/** One stage's rows, ordered by label then evidence score (the export's ranking). */
export function stageRows(doc: PlacesDoc, t: number, s: number): PlaceRow[] {
  const [a, b] = cellRange(doc, t, s);
  const rows: PlaceRow[] = [];
  for (let i = a; i < b; i++) rows.push(rowAt(doc, i));
  return rows.sort((x, y) => x.labelCode - y.labelCode || (y.score ?? -1) - (x.score ?? -1) || x.name.localeCompare(y.name));
}

export interface RegionStage {
  t: number;
  s: number;
  tech: string;
  stage: PlaceStage;
  row: PlaceRow;
}

/** A region's row at every technology and stage. */
export function regionStages(doc: PlacesDoc, r: number): RegionStage[] {
  const out: RegionStage[] = [];
  const c = doc.cells;
  for (let i = 0; i < c.t.length; i++) {
    if (c.r[i] !== r) continue;
    const tech = doc.techs[c.t[i]];
    out.push({ t: c.t[i], s: c.s[i], tech: tech.name, stage: tech.stages[c.s[i]], row: rowAt(doc, i) });
  }
  return out;
}

export interface PlantRow {
  name: string;
  company: string;
  status: string;
  operating: boolean;
  capex: number | null;
  lat: number;
  lon: number;
  layer: string;
  source: string;
  r: number;
}

export function stagePlants(doc: PlacesDoc, t: number, s: number, region?: number): PlantRow[] {
  const p = doc.plants;
  const out: PlantRow[] = [];
  for (let i = 0; i < p.t.length; i++) {
    if (p.t[i] !== t || p.s[i] !== s) continue;
    if (region !== undefined && p.r[i] !== region) continue;
    const lat = p.lat[i];
    const lon = p.lon[i];
    if (lat === null || lon === null) continue;
    out.push({ name: p.name[i], company: p.company[i], status: p.status[i], operating: p.operating[i], capex: p.capex[i], lat, lon, layer: p.layer[i], source: p.source[i], r: p.r[i] });
  }
  return out;
}

/** "US$1.2bn", "US$340m", "–". */
export function fmtCapex(musd: number | null | undefined): string {
  if (!musd) return '–';
  return musd >= 1000 ? `US$${(musd / 1000).toFixed(1)}bn` : `US$${Math.round(musd)}m`;
}

export function fmtCap(v: number | null | undefined, unit: string | null): string {
  if (v === null || v === undefined || v === 0 || !unit) return '–';
  return `${v >= 10 ? Math.round(v) : v.toFixed(1)} ${unit.replace('/yr', '')}`;
}

/** The size of a region's bubble for a stage: capacity if the stage has it, else investment, else plant count. */
export function bubbleValue(row: PlaceRow, hasCapacity: boolean): number {
  if (hasCapacity) return (row.capOp ?? 0) + 0.5 * (row.capPipe ?? 0);
  return row.capexOp + 0.5 * row.capexPipe + 50 * (row.plantsOp + 0.5 * row.plantsPipe);
}

/** The labels a stage uses, in order (for the legend). */
export function stageLabels(stage: PlaceStage): PlaceLabel[] {
  return PLACE_LABELS.filter((l) => (stage.counts[l] ?? 0) > 0);
}
