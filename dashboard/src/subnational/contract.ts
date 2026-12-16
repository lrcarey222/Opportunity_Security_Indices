// The sub-national data contract ("Where in the US", /countries/USA/places): the bundle that
// subnational/scripts/export_explorer.py writes to public/data/subnational/. A manifest (fetched with no-cache)
// names two hashed files: `places` (technologies -> stages with the US choice, the regions and one cell per
// technology x stage x region, all columnar) and `states` (US state outlines, GeoJSON). Pure data and checks:
// every check returns the problems found (empty = valid), never throws.

export const SUBNATIONAL_VERSION = 1;
export const SUBNATIONAL_DATA_DIR = 'data/subnational/';
export const SUBNATIONAL_MANIFEST_FILE = 'manifest.json';

/** The place-evidence labels, in order (the label code of a cell is an index into this list). */
export const PLACE_LABELS = ['Established', 'Emerging', 'Ready', 'Partial', 'Site only', 'Weak', 'Not covered'] as const;
export type PlaceLabel = (typeof PLACE_LABELS)[number];

export interface SubnationalManifest {
  version: number;
  created: string;
  git_commit: string;
  posture: { bundle?: string; commit?: string };
  regions: number;
  cells: number;
  plants: number;
  /** hv_lines (transmission lines >= 230 kV) and deploy_plants (EIA-860M plants of the Deployment steps) are
   *  loaded only when the map shows them */
  files: { places: string; states: string; hv_lines?: string; deploy_plants?: string; aiz_drivers?: string };
  credits: string[];
}

export interface PlaceStage {
  id: string;
  name: string;
  osi_stage: string;
  osi_node: string;
  us_choice: string | null;
  us_variant: string | null;
  choice_means: string;
  us_confidence: string | null;
  us_need: number | null;
  us_prize: number | null;
  us_position: number | null;
  covered: boolean;
  plant_data: boolean;
  capacity_unit: string | null;
  site_bar_acres: number | null;
  adjacent_rule: string;
  note: string;
  home_gap: string;
  counts: Partial<Record<PlaceLabel, number>>;
  /** QCEW industries whose specialisation counts for the step */
  naics?: string[];
  /** metric signals (label, threshold) */
  signals?: { label: string; min: number }[];
  /** where capacity comes from: NAATBatt cell plants, or the step's own plants (EIA-860M MW) */
  capacity_from?: string | null;
  has_site?: boolean;
}

export interface PlaceTech {
  id: string;
  name: string;
  osi_tech: string;
  stages: PlaceStage[];
}

export interface PlaceRegions {
  id: string[];
  name: string[];
  state: string[];
  settlement: string[];
  population: (number | null)[];
  lat: (number | null)[];
  lon: (number | null)[];
  tier: string[];
  shortlisted: boolean[];
  /** region indicators (subnational/outputs/explorer_geo/region_metrics.csv), one column per key */
  ind?: Record<string, (number | null)[]>;
}

type Num = (number | null)[];

/** One entry per technology x stage x region (t, s index techs[t].stages[s]; r indexes the regions). */
export interface PlaceCells {
  t: number[];
  s: number[];
  r: number[];
  /** the label code (PLACE_LABELS) */
  l: number[];
  /** evidence score 0-100 (relative within the stage) */
  e: Num;
  /** plants operating / in the pipeline */
  po: Num;
  pp: Num;
  /** plant capex, US$ million (2024), operating / pipeline */
  xo: Num;
  xp: Num;
  /** capacity (stage capacity_unit), operating / pipeline */
  go: Num;
  gp: Num;
  /** neighbouring-stage plants within the stage's distance */
  a: Num;
  /** specialised industries, local signals, layers present (text) */
  si: string[];
  ls: string[];
  ly: string[];
  lq: Num;
  /** fitting industrial sites and the largest one, acres */
  fs: Num;
  fa: Num;
  /** where the plant sources disagree ('' when they agree) */
  sd: string[];
  /** fitting sites within 3 mi of >= 230 kV; the signal value; each industry of the step as "code|lq|jobs" (;-joined) */
  hv?: Num;
  sv?: Num;
  nd?: string[];
  /** the evidence score's components, each a 0-100 percentile within the step: plants, workforce, neighbours, site, signal */
  cp?: Num;
  cw?: Num;
  cn?: Num;
  cs?: Num;
  cg?: Num;
}

export interface PlacePlants {
  t: number[];
  s: number[];
  /** region index, -1 when the plant is outside every candidate region */
  r: number[];
  name: string[];
  company: string[];
  status: string[];
  operating: boolean[];
  capex: Num;
  lat: Num;
  lon: Num;
  layer: string[];
  source: string[];
  /** EIA-860M plants: operating and planned MW */
  mwo?: Num;
  mwp?: Num;
}

export interface DeployPlantsDoc {
  version: number;
  plants: PlacePlants;
}

export interface PlaceRules {
  naics_lq_min: number;
  naics_min_emp: number;
  capacity_min_for_label: number;
  site_max_miles_hv: number;
}

/** The AIZ Landscape Assessment's Phase 2 ratings (5 Fit and 5 Readiness dimensions; 0 Low, 1 Moderate, 2 High). */
export interface PlaceAiz {
  dims: { id: string; short: string; name: string; group: string }[];
  points: Record<string, (number | null)[]>;
  fit_total: (number | null)[];
  readiness_total: (number | null)[];
  overall_fit: string[];
  overall_readiness: string[];
  archetype: string[];
  binding: string[];
}

/** The ratings' drivers and confidence, by dimension id (loaded when a region opens). */
export interface AizDriversDoc {
  version: number;
  drivers: Record<string, string[]>;
  confidence: Record<string, string[]>;
}

export function checkAizDrivers(x: unknown): string[] {
  if (!isObj(x)) return ['the AIZ drivers file is not an object'];
  const p = versionProblems(x.version, 'AIZ drivers');
  if (!isObj(x.drivers) || !isObj(x.confidence)) p.push('AIZ drivers: drivers and confidence must be objects');
  return p;
}

export interface PlacesDoc {
  version: number;
  /** the AIZ Phase 2 ratings of each region */
  aiz?: PlaceAiz;
  labels: string[];
  /** the label rules' thresholds (config/sector_fit/*.yml) */
  rules?: PlaceRules;
  techs: PlaceTech[];
  regions: PlaceRegions;
  cells: PlaceCells;
  plants: PlacePlants;
  credits: string[];
}

export class SubnationalContractError extends Error {
  readonly problems: string[];
  constructor(what: string, problems: string[]) {
    super(`${what}: ${problems.slice(0, 3).join('; ')}`);
    this.name = 'SubnationalContractError';
    this.problems = problems;
  }
}

const isObj = (x: unknown): x is Record<string, unknown> => typeof x === 'object' && x !== null && !Array.isArray(x);
const isStr = (x: unknown): x is string => typeof x === 'string';

function versionProblems(v: unknown, what: string): string[] {
  if (typeof v !== 'number') return [`${what}: version is missing`];
  if (Math.floor(v) > SUBNATIONAL_VERSION) return [`${what}: version ${v} needs a newer app`];
  return [];
}

export function checkSubnationalManifest(x: unknown): string[] {
  if (!isObj(x)) return ['the manifest is not an object'];
  const p = versionProblems(x.version, 'manifest');
  const f = x.files;
  if (!isObj(f) || !isStr(f.places) || !isStr(f.states)) p.push('manifest: files.places and files.states must be file names');
  if (!Array.isArray(x.credits)) p.push('manifest: credits must be a list');
  return p;
}

/** Column lengths, label codes and indices of the places document. */
export function checkPlaces(x: unknown): string[] {
  if (!isObj(x)) return ['the places document is not an object'];
  const p = versionProblems(x.version, 'places');
  if (!Array.isArray(x.labels) || x.labels.join('|') !== PLACE_LABELS.join('|')) p.push(`places: labels must be ${PLACE_LABELS.join(', ')}`);
  const techs = x.techs;
  if (!Array.isArray(techs) || !techs.length) return [...p, 'places: techs must be a non-empty list'];
  techs.forEach((t, i) => {
    if (!isObj(t) || !isStr(t.id) || !Array.isArray(t.stages) || !t.stages.length) p.push(`places: techs[${i}] needs an id and stages`);
  });
  const reg = x.regions;
  if (!isObj(reg) || !Array.isArray(reg.id)) return [...p, 'places: regions.id must be a list'];
  const nReg = (reg.id as unknown[]).length;
  for (const k of ['name', 'state', 'settlement', 'population', 'lat', 'lon', 'tier', 'shortlisted']) {
    if (!Array.isArray(reg[k]) || (reg[k] as unknown[]).length !== nReg) p.push(`places: regions.${k} must have ${nReg} entries`);
  }
  const c = x.cells;
  if (!isObj(c) || !Array.isArray(c.t)) return [...p, 'places: cells.t must be a list'];
  const n = (c.t as unknown[]).length;
  for (const k of ['s', 'r', 'l', 'e', 'po', 'pp', 'xo', 'xp', 'go', 'gp', 'a', 'si', 'ls', 'ly', 'lq', 'fs', 'fa', 'sd']) {
    if (!Array.isArray(c[k]) || (c[k] as unknown[]).length !== n) p.push(`places: cells.${k} must have ${n} entries`);
  }
  for (const k of ['hv', 'sv', 'nd', 'cp', 'cw', 'cn', 'cs', 'cg']) {
    if (c[k] !== undefined && (!Array.isArray(c[k]) || (c[k] as unknown[]).length !== n)) p.push(`places: cells.${k} must have ${n} entries`);
  }
  if (x.aiz !== undefined) {
    const a = x.aiz as Record<string, unknown>;
    if (!isObj(a) || !Array.isArray(a.dims) || !isObj(a.points)) p.push('places: aiz needs dims and points');
    else for (const [k, v] of Object.entries(a.points)) if (!Array.isArray(v) || v.length !== nReg) p.push(`places: aiz.points.${k} must have ${nReg} entries`);
  }
  if (reg.ind !== undefined) {
    if (!isObj(reg.ind)) p.push('places: regions.ind must be an object');
    else for (const [k, v] of Object.entries(reg.ind)) if (!Array.isArray(v) || v.length !== nReg) p.push(`places: regions.ind.${k} must have ${nReg} entries`);
  }
  if (p.length) return p;
  const ts = techs as PlaceTech[];
  const cc = c as unknown as PlaceCells;
  for (let i = 0; i < n; i++) {
    const t = ts[cc.t[i]];
    if (!t || !t.stages[cc.s[i]] || cc.r[i] < 0 || cc.r[i] >= nReg || cc.l[i] < 0 || cc.l[i] >= PLACE_LABELS.length) {
      p.push(`places: cell ${i} has an index out of range`);
      break;
    }
  }
  const pl = x.plants;
  if (!isObj(pl) || !Array.isArray(pl.t)) p.push('places: plants.t must be a list');
  else {
    const m = (pl.t as unknown[]).length;
    for (const k of ['s', 'r', 'name', 'company', 'status', 'operating', 'capex', 'lat', 'lon', 'layer', 'source']) {
      if (!Array.isArray(pl[k]) || (pl[k] as unknown[]).length !== m) p.push(`places: plants.${k} must have ${m} entries`);
    }
  }
  return p;
}

export function checkDeployPlants(x: unknown): string[] {
  if (!isObj(x)) return ['the deployment plants file is not an object'];
  const p = versionProblems(x.version, 'deployment plants');
  const pl = x.plants;
  if (!isObj(pl) || !Array.isArray(pl.t)) return [...p, 'deployment plants: plants.t must be a list'];
  const m = (pl.t as unknown[]).length;
  for (const k of ['s', 'r', 'name', 'operating', 'lat', 'lon']) if (!Array.isArray(pl[k]) || (pl[k] as unknown[]).length !== m) p.push(`deployment plants: plants.${k} must have ${m} entries`);
  return p;
}

export function checkStates(x: unknown): string[] {
  if (!isObj(x) || x.type !== 'FeatureCollection' || !Array.isArray(x.features)) return ['the states file is not a GeoJSON FeatureCollection'];
  return [];
}
