// Cost evidence (/lab/cost-evidence): the bundle written by scripts/cost_evidence/02_export_cost_evidence.R from the
// hand-kept table data/reference/cost_evidence/cost_evidence.csv, and the words the page uses for it. The gaps, the
// bands and the readings are computed in R/cost_evidence/cost_evidence.R, never here. No score or choice reads this.

import type { SupplyStage } from '../lib/stages.ts';

export type GroupId = 'USA' | 'EUR' | 'KOR' | 'IND' | 'SEA' | 'AUS' | 'BRA';
export type Status = 'small' | 'small_to_material' | 'small_to_large' | 'material' | 'material_to_large' | 'large' | 'disputed' | 'not_measured';
export type Role = 'china' | 'china_reference' | 'estimate' | 'home' | 'context';

export interface Reading { status: Status; low: number | null; high: number | null; n_publishers: number; n_estimates: number }

export interface CostRow {
  id: string;
  source: string;
  economy: string;
  group: GroupId | 'CHN';
  role: Role;
  case: 'baseline' | 'tax_credit' | 'improved';
  value?: number;
  unit?: string;
  /** percent above the cost in China, within the same source */
  gap?: number;
  basis?: 'cost_vs_cost' | 'cost_vs_price' | 'fitted_to_price' | 'location_only';
  year: number;
  locator: string;
  extraction: string;
  note?: string;
}

export interface Capacity {
  kind: 'capacity' | 'production';
  /** what the share is a share of; the IEA's groups are often wider than the product */
  covers: string;
  china_share: number;
  year: number;
  locator: string;
  world?: { value: number; unit: string; year: number; outside_china: number; locator: string };
}

export interface CostProduct {
  id: string;
  label: string;
  tech: string;
  stage: SupplyStage;
  node: string;
  hs6: string[];
  note?: string;
  capacity?: Capacity;
  readings: Record<GroupId, Reading>;
  rows: CostRow[];
}

export interface CostSource { id: string; label: string; publisher: string; citation: string; url: string; licence: string; reuse: 'open' | 'cite_only' | 'check'; counts: string }

export interface CostBundle {
  schema: 'osi-cost-evidence';
  version: number;
  as_of: string;
  bands: { small_max: number; large_min: number; dispute_spread: number };
  groups: { id: GroupId; label: string; note?: string }[];
  sources: CostSource[];
  products: CostProduct[];
  not_found: { label: string; tech: string; stage: string; note: string }[];
  left_out: { label: string; reason: string }[];
}

export async function loadCostEvidence(): Promise<CostBundle> {
  const b = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  const r = await fetch(`${b.endsWith('/') ? b : `${b}/`}data/cost-evidence/cost-evidence.json`, { cache: 'no-cache' });
  if (!r.ok) throw new Error(`the file returned ${r.status}`);
  const j = (await r.json()) as CostBundle;
  if (j.schema !== 'osi-cost-evidence') throw new Error('not a cost evidence file');
  return j;
}

export const STATUS_LABEL: Record<Status, string> = {
  small: 'Small',
  small_to_material: 'Small to material',
  small_to_large: 'Small to large',
  material: 'Material',
  material_to_large: 'Material to large',
  large: 'Large',
  disputed: 'Sources disagree',
  not_measured: 'Not measured',
};

const whole = (x: number) => Math.round(x) + 0; // + 0 turns -0 into 0

/** One gap in words: "16% more", "7% less", "about the same". */
export function gapText(gap: number): string {
  const g = whole(gap);
  if (g === 0) return 'about the same';
  return g > 0 ? `${g}% more` : `${-g}% less`;
}

/** A reading's range in words: "16% to 50% more", "3% less to 6% more". */
export function rangeText(r: Pick<Reading, 'low' | 'high'>): string {
  if (r.low === null || r.high === null) return 'No figure';
  const [lo, hi] = [whole(r.low), whole(r.high)];
  if (lo === hi) return gapText(lo);
  if (lo >= 0) return `${lo}% to ${hi}% more`;
  if (hi <= 0) return hi === 0 ? `up to ${-lo}% less` : `${-hi}% to ${-lo}% less`;
  return `${-lo}% less to ${hi}% more`;
}

export const sourcesText = (r: Reading): string => (r.n_publishers === 1 ? 'one source' : `${r.n_publishers} sources`);

/** ", 3 more not counted" when other figures for the same product and economy are shown and not counted. */
export function uncountedText(p: CostProduct, group: GroupId): string {
  const n = p.rows.filter((r) => r.group === group && r.role === 'context').length;
  return n ? `, ${n} more not counted` : '';
}

/** A cost with its unit: "92 USD/kWh", "0.21 USD/W"; an index reads "141 (China = 100)". */
export function valueText(r: Pick<CostRow, 'value' | 'unit'>): string {
  if (r.value === undefined) return '';
  if (r.unit === 'index') return `${whole(r.value)} (China = 100)`;
  const digits = r.value >= 1000 ? 0 : r.value >= 100 ? 0 : r.value >= 10 ? 1 : r.value >= 1 ? 1 : 3;
  return `${r.value.toLocaleString('en-US', { maximumFractionDigits: digits })} ${r.unit}`;
}

/** Why a row is not one of the estimates behind the reading (null for the estimates and China's own cost). */
export function shownOnly(r: CostRow): string | null {
  if (r.case === 'tax_credit') return 'After tax credits';
  if (r.case === 'improved') return 'After improvements';
  if (r.basis === 'cost_vs_price') return 'Compared with a price';
  if (r.basis === 'fitted_to_price') return 'China figure fitted to a price';
  if (r.basis === 'location_only') return 'Location effect only';
  if (r.role === 'china_reference') return 'Reference value';
  if (r.role === 'context') return 'Not counted, see note';
  return null;
}

/** "about 510 GWh a year" from 0.51 "TWh per year". */
export function capacityText(value: number, unit: string): string {
  const m = /^T(\w+) per year$/.exec(unit);
  if (m && value < 1) return `${whole(value * 1000)} G${m[1]} a year`;
  return `${value.toLocaleString('en-US', { maximumFractionDigits: 1 })} ${unit.replace(' per year', ' a year')}`;
}
