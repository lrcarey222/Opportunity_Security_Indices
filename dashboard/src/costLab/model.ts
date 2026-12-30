// The cost model's part of /lab/cost-evidence: what goes into the cost in China, and how the model did on each run of its
// test. The file is written by scripts/cost_model/04_export_cost_model.R from data/reference/cost_model/. It carries no
// modelled cost (config/cost_model.yml, test: shows_estimates).

export type InputId = 'materials' | 'energy' | 'labour' | 'plant' | 'other';
export type CheckId = 'as_close_as_publishers' | 'band_or_range' | 'no_lean' | 'beats_simple_rule';

export interface Makeup extends Record<InputId, number> { id: string; label: string; group: string; sources: string[]; note?: string }
export interface Check { id: CheckId; result: number; mark: number; passed: boolean }
export interface TestVersion { id: 'location_only' | 'full'; comparisons: number; passed: boolean; checks: Check[] }
export interface TestGroup { id: string; label: string; /** published gaps that come from the study with the most */ from_one_study: number; versions: TestVersion[] }
export interface TestRun { id: number; label: string; groups: TestGroup[] }
export interface ModelBundle {
  schema: 'osi-cost-model';
  version: number;
  as_of: string;
  groups: { id: string; label: string }[];
  makeup: Makeup[];
  /** In the order they were run. The first is the result of the test. */
  runs: TestRun[];
  sources: { id: string; label: string; citation: string; url: string; licence: string; reuse: 'open' | 'cite_only' }[];
}

export async function loadCostModel(): Promise<ModelBundle> {
  const b = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  const r = await fetch(`${b.endsWith('/') ? b : `${b}/`}data/cost-evidence/cost-model.json`, { cache: 'no-cache' });
  if (!r.ok) throw new Error(`the file returned ${r.status}`);
  const j = (await r.json()) as ModelBundle;
  if (j.schema !== 'osi-cost-model') throw new Error('not a cost model file');
  return j;
}

/** In stacking order. Colours checked as a stacked set on the panel ground (#1f2937): lightness, chroma, colour-blind and
 * normal-vision separation and contrast all pass. Other is gray on purpose: it is what is left over. */
export const INPUTS: readonly { id: InputId; label: string; color: string }[] = [
  { id: 'materials', label: 'Materials and parts', color: '#1889b0' },
  { id: 'energy', label: 'Energy', color: '#b98a12' },
  { id: 'labour', label: 'Labour', color: '#7c6cf0' },
  { id: 'plant', label: 'Plant and upkeep', color: '#8b9d17' },
  { id: 'other', label: 'Other', color: '#8492a6' },
];

export const VERSION_LABEL: Record<TestVersion['id'], string> = {
  location_only: 'Wages, energy and financing',
  full: 'Plant cost, materials and yield added',
};

const points = (x: number) => `${Math.abs(Math.round(x))} ${Math.abs(Math.round(x)) === 1 ? 'point' : 'points'}`;

/** What each check asks, what the model scored, and the mark it had to meet. */
export const CHECKS: readonly { id: CheckId; ask: string; result: (c: Check) => string; mark: (c: Check) => string }[] = [
  { id: 'as_close_as_publishers', ask: 'Is it as close to the published figures as they are to each other?', result: (c) => `${points(c.result)} off`, mark: (c) => `at most ${points(c.mark)}` },
  { id: 'band_or_range', ask: 'How often does it land in the right band, or inside the published range?', result: (c) => `${Math.round(c.result)}% of the time`, mark: (c) => `at least ${Math.round(c.mark)}%` },
  { id: 'no_lean', ask: 'Does it lean high or low?', result: (c) => `${Math.abs(c.result).toFixed(1)} points too ${c.result > 0 ? 'high' : 'low'}`, mark: (c) => `within ${points(c.mark)}` },
  { id: 'beats_simple_rule', ask: "Does it beat a simple guess, the economy's average gap on other products?", result: (c) => `${points(c.result)} off`, mark: (c) => `less than ${points(c.mark)}` },
];
