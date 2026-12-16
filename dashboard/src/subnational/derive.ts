// Pure helpers for the "Where in the US" page: one stage's rows from the columnar places document, a region's
// row at every stage, the label colours and the number formats. No IO, no React.

import { PLACE_LABELS, type DeployPlantsDoc, type PlaceLabel, type PlacePlants, type PlaceRules, type PlaceStage, type PlacesDoc } from './contract.ts';

/** The thresholds when an older bundle has none (config/sector_fit/*.yml). */
export const DEFAULT_RULES: PlaceRules = { naics_lq_min: 1.25, naics_min_emp: 500, capacity_min_for_label: 1, site_max_miles_hv: 3 };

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
  /** fitting sites within the grid distance of >= 230 kV */
  sitesNearHv: number | null;
  signalValue: number | null;
  /** every industry of the step, specialised or not */
  naics: { code: string; lq: number | null; jobs: number | null }[];
  /** the evidence score's components, 0-100 percentiles within the step (null: not part of this step's score) */
  comps: { plants: number | null; workforce: number | null; neighbours: number | null; site: number | null; signal: number | null };
}

function parseNaics(s: string | undefined): PlaceRow['naics'] {
  if (!s) return [];
  return s.split(';').filter(Boolean).map((x) => {
    const [code, lq, jobs] = x.split('|');
    return { code, lq: lq === '' || lq === undefined ? null : Number(lq), jobs: jobs === '' || jobs === undefined ? null : Number(jobs) };
  });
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
    sitesNearHv: c.hv?.[i] ?? null,
    signalValue: c.sv?.[i] ?? null,
    naics: parseNaics(c.nd?.[i]),
    comps: { plants: c.cp?.[i] ?? null, workforce: c.cw?.[i] ?? null, neighbours: c.cn?.[i] ?? null, site: c.cs?.[i] ?? null, signal: c.cg?.[i] ?? null },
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
  /** EIA-860M plants: operating and planned MW */
  mwOp: number | null;
  mwPipe: number | null;
}

export function stagePlants(doc: PlacesDoc | DeployPlantsDoc, t: number, s: number, region?: number): PlantRow[] {
  return plantsOf(doc.plants, t, s, region);
}

export function plantsOf(p: PlacePlants, t: number, s: number, region?: number): PlantRow[] {
  const out: PlantRow[] = [];
  for (let i = 0; i < p.t.length; i++) {
    if (p.t[i] !== t || p.s[i] !== s) continue;
    if (region !== undefined && p.r[i] !== region) continue;
    const lat = p.lat[i];
    const lon = p.lon[i];
    if (lat === null || lon === null) continue;
    out.push({ name: p.name[i], company: p.company[i], status: p.status[i], operating: p.operating[i], capex: p.capex[i], lat, lon, layer: p.layer[i], source: p.source[i], r: p.r[i], mwOp: p.mwo?.[i] ?? null, mwPipe: p.mwp?.[i] ?? null });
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

/** The criteria behind a region's label for one step, in the order the rule reads them (sector_fit.py):
 *  plants first (Established / Emerging), then site, local signal and neighbouring plants (Ready / Partial). */
export interface Criterion {
  key: 'plants' | 'site' | 'signal' | 'neighbours';
  name: string;
  met: boolean | null;
  detail: string;
}

export function criteria(stage: PlaceStage, row: PlaceRow, rules: PlaceRules = DEFAULT_RULES): Criterion[] {
  const out: Criterion[] = [];
  const unit = stage.capacity_unit;
  const capOk = (v: number | null) => (v ?? 0) >= (stage.capacity_from === 'plants' ? 0.0001 : rules.capacity_min_for_label);
  if (stage.plant_data) {
    const cap = unit && (row.capOp || row.capPipe) ? `; capacity ${fmtCap(row.capOp, unit)} operating, ${fmtCap(row.capPipe, unit)} planned` : '';
    out.push({
      key: 'plants',
      name: 'Plants in this step',
      met: row.plantsOp > 0 || capOk(row.capOp) ? true : row.plantsPipe > 0 || capOk(row.capPipe) ? null : false,
      detail: `${row.plantsOp} operating, ${row.plantsPipe} under construction or announced${row.capexOp + row.capexPipe ? ` (${fmtCapex(row.capexOp + row.capexPipe)})` : ''}${cap}${row.layers ? `: ${row.layers}` : ''}`,
    });
  }
  if (stage.has_site !== false && stage.site_bar_acres !== null) {
    out.push({
      key: 'site',
      name: 'Industrial site',
      met: (row.sites ?? 0) > 0,
      detail: (row.sites ?? 0) > 0
        ? `${row.sites} mapped industrial clusters of ${stage.site_bar_acres} ac or more (largest ${row.siteAcres?.toLocaleString()} ac); ${row.sitesNearHv ?? 0} within ${rules.site_max_miles_hv} mi of >= 230 kV`
        : `No mapped industrial cluster of ${stage.site_bar_acres} ac or more (the median size of this step's existing plant sites)`,
    });
  }
  const specialised = row.naics.filter((n) => (n.lq ?? 0) >= rules.naics_lq_min && (n.jobs ?? 0) >= rules.naics_min_emp);
  const sig = row.signals;
  if ((stage.naics?.length ?? 0) > 0 || (stage.signals?.length ?? 0) > 0) {
    out.push({
      key: 'signal',
      name: 'Local signal',
      met: specialised.length > 0 || !!sig,
      detail: [specialised.length ? `specialised in ${specialised.map((n) => n.code).join(', ')}` : `no industry of the step at LQ >= ${rules.naics_lq_min} with ${rules.naics_min_emp.toLocaleString()}+ jobs`, sig].filter(Boolean).join('; '),
    });
  }
  if (stage.adjacent_rule) {
    out.push({ key: 'neighbours', name: 'Neighbouring-stage plants', met: row.adjacent > 0, detail: `${row.adjacent} plants within reach: ${adjacentWords(stage.adjacent_rule)}` });
  }
  return out;
}

/** "ev_customers <= 50 mi; components <= 10 mi" -> "EV assembly within 50 mi, components within 10 mi". */
export function adjacentWords(rule: string): string {
  const name: Record<string, string> = { ev_customers: 'EV assembly', extraction: 'mines', refining: 'refining', components: 'components', assembly: 'assembly', deployment: 'deployment' };
  return rule
    .split(';')
    .map((x) => x.trim())
    .filter(Boolean)
    .map((x) => {
      const m = /^(\w+)\s*<=\s*([\d.]+)\s*mi$/.exec(x);
      return m ? `${name[m[1]] ?? m[1]} plants within ${m[2]} mi` : x;
    })
    .join(', ');
}

/** Why a region has its label, in one sentence. */
export function labelReason(stage: PlaceStage, row: PlaceRow): string {
  switch (row.label) {
    case 'Established':
      return stage.capacity_from === 'plants' ? 'At least one plant of this step is operating here.' : 'At least one plant of this step is operating here (or 1 GWh/yr or more of operating cell capacity).';
    case 'Emerging':
      return 'Plants are under construction or announced here, none operating yet.';
    case 'Ready':
      return stage.adjacent_rule ? 'No plant yet, but it has a fitting site, a local signal and neighbouring-stage plants.' : 'No plant yet, but it has the local signal this step needs.';
    case 'Partial':
      return 'A fitting site and one of: a local signal, neighbouring-stage plants.';
    case 'Site only':
      return 'A fitting industrial site, but no local signal and no neighbouring-stage plants.';
    case 'Weak':
      return 'Little evidence for this step: none of the criteria is met.';
    default:
      return 'No data source for this step yet.';
  }
}

/** The region indicators the drawer shows, grouped (keys of regions.ind). */
export const INDICATOR_GROUPS: { title: string; items: { key: string; label: string; fmt: (v: number) => string }[] }[] = [
  {
    title: 'Workforce',
    items: [
      { key: 'mfg_emp', label: 'Manufacturing jobs', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'mfg_lq', label: 'Manufacturing specialisation (LQ)', fmt: (v) => v.toFixed(2) },
    ],
  },
  {
    title: 'Grid and power',
    items: [
      { key: 'tx345_km', label: 'Lines >= 345 kV (km)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'tx230_km', label: 'Lines >= 230 kV (km)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'subs345', label: 'Substations >= 345 kV', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'gen_mw', label: 'Generation operating (MW)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'storage_mw', label: 'Storage operating (MW)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'q_storage_mw', label: 'Storage in the queue (MW)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'q_wind_solar_mw', label: 'Wind and solar in the queue (MW)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'price_ind', label: 'Industrial power price (c/kWh)', fmt: (v) => v.toFixed(1) },
    ],
  },
  {
    title: 'Land and heavy industry',
    items: [
      { key: 'largest_cluster_ac', label: 'Largest industrial cluster (ac)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'clusters_near_hv', label: 'Clusters >= 100 ac near >= 230 kV', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'chem_tco2e', label: 'Chemicals emissions (tCO2e)', fmt: (v) => Math.round(v).toLocaleString() },
      { key: 'metals_tco2e', label: 'Metals emissions (tCO2e)', fmt: (v) => Math.round(v).toLocaleString() },
    ],
  },
];

/** The components of a step's evidence score (labels and keys). */
export const COMPONENTS: { key: keyof PlaceRow['comps']; label: string }[] = [
  { key: 'plants', label: 'Plants' },
  { key: 'workforce', label: 'Workforce' },
  { key: 'neighbours', label: 'Neighbours' },
  { key: 'site', label: 'Site' },
  { key: 'signal', label: 'Signal' },
];

export type SortKey = 'rank' | 'name' | 'score' | 'plants' | 'capacity' | 'investment' | 'workforce' | 'neighbours' | 'site' | 'signal' | 'fit' | 'readiness' | `aiz:${string}`;

export const RATING_WORD = ['Low', 'Moderate', 'High'] as const;

export function sortRows(rows: PlaceRow[], key: SortKey, desc: boolean, aiz?: PlacesDoc['aiz']): PlaceRow[] {
  const v = (r: PlaceRow): number | string => {
    if (key.startsWith('aiz:')) return aiz?.points[key.slice(4)]?.[r.r] ?? -1;
    if (key === 'fit') return aiz?.fit_total[r.r] ?? -1;
    if (key === 'readiness') return aiz?.readiness_total[r.r] ?? -1;
    switch (key) {
      case 'name':
        return r.name;
      case 'score':
        return r.score ?? -1;
      case 'plants':
        return r.plantsOp * 1000 + r.plantsPipe;
      case 'capacity':
        return (r.capOp ?? 0) + 0.5 * (r.capPipe ?? 0);
      case 'investment':
        return r.capexOp + r.capexPipe;
      case 'rank':
        return -(r.labelCode * 1000 - (r.score ?? 0));
      default:
        return r.comps[key as keyof PlaceRow['comps']] ?? -1;
    }
  };
  const out = [...rows].sort((a, b) => {
    const x = v(a);
    const y = v(b);
    const c = typeof x === 'string' ? x.localeCompare(y as string) : (x as number) - (y as number);
    return desc ? -c : c;
  });
  return out;
}
