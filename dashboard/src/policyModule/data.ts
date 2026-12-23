// The AIB Explorer policy module (pilot sandbox, /lab/policy-module): the bundle written by
// scripts/46_build_policy_module.R (dashboard/public/data/policy-module/policy-module.json) and the one rule the views
// share, assess(): read a cell's measured policy (strength or support intensity) against the level a strategic goal
// requires (a lens: strategic need, country choice, competitiveness, AIB role) and class the gap. The required levels
// and the thresholds come from the bundle (config/policy_module/goal_lenses.yml), never from this file.

export type LensId = 'need' | 'choice' | 'competitiveness' | 'aib_role';
export type MeasureId = 'strength' | 'intensity';
export type GapClass = 'large_gap' | 'partial_gap' | 'on_track' | 'beyond_goal' | 'little_required' | 'not_assessed';

export interface Lens {
  id: LensId;
  label: string;
  source: string;
  question: string;
  bands?: { min: number; required: number }[];
  required?: Record<string, number>;
  role_classes?: Record<string, string[]>;
}

export interface RoleRow { compact: string; compact_name: string; role: string; role_class: string; member: boolean; tier: string | null }
export interface TopPolicy { policy_id: string; name: string | null; strength_contribution: number; intensity_contribution: number }

export interface ModuleCell {
  iso3: string;
  tech: string;
  stage: string;
  set: string;
  strength: number | null;
  strength_lower: number | null;
  strength_upper: number | null;
  intensity: number | null;
  support_pattern: string | null;
  n_records: number;
  display_status: string;
  confidence: string | null;
  maturity: string | null;
  competitive_position: string | null;
  demand_base: string | null;
  choice_scored: string | null;
  competitiveness_class: string | null;
  posture: string | null;
  verb: string | null;
  posture_need: number | null;
  prize: number | null;
  alignment: string | null;
  alignment_confidence: string | null;
  yard: string | null;
  required: Record<LensId, number | null>;
  roles: RoleRow[];
  top: TopPolicy[];
}

export interface ModuleCountry { iso3: string; label: string; set: string; file: string; records: number; mean_strength: number; mean_intensity: number | null }

export interface PolicyModuleBundle {
  schema: 'osi-policy-module';
  schema_version: number;
  module_version: string;
  created: string;
  sources: { policy_methodology_version: string | string[]; posture_core: string; posture_created: string; compacts: string };
  stages: string[];
  techs: string[];
  lenses: Lens[];
  classes: { thresholds: { beyond_excess_min: number; little_required_max: number; large_gap_min: number; partial_gap_min: number }; order: GapClass[]; labels: Record<GapClass, string> };
  measures: Record<MeasureId, { label: string; note: string }>;
  countries: ModuleCountry[];
  cells: ModuleCell[];
}

function base(): string {
  const b = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  return `${b.endsWith('/') ? b : `${b}/`}data/policy-module/`;
}

export async function loadModule(): Promise<PolicyModuleBundle> {
  const r = await fetch(`${base()}policy-module.json`, { cache: 'no-cache' });
  if (!r.ok) throw new Error(`policy module bundle returned ${r.status}`);
  const j = (await r.json()) as PolicyModuleBundle;
  if (j.schema !== 'osi-policy-module') throw new Error('not a policy module bundle');
  return j;
}

export interface Assessment { required: number | null; measured: number | null; gap: number | null; excess: number | null; cls: GapClass }

/** A cell's measured policy against the level one lens requires (gap = max(0, required - measured)). */
export function assess(cell: ModuleCell, lens: LensId, measure: MeasureId, b: Pick<PolicyModuleBundle, 'classes'>): Assessment {
  const required = cell.required[lens];
  const raw = measure === 'strength' ? cell.strength : cell.intensity;
  const measured = raw ?? (cell.n_records === 0 ? 0 : null);
  if (required == null || measured == null) return { required, measured, gap: null, excess: null, cls: 'not_assessed' };
  const t = b.classes.thresholds;
  const gap = Math.max(0, required - measured);
  const excess = measured - required;
  const cls: GapClass =
    excess >= t.beyond_excess_min ? 'beyond_goal' : required <= t.little_required_max ? 'little_required' : gap >= t.large_gap_min ? 'large_gap' : gap >= t.partial_gap_min ? 'partial_gap' : 'on_track';
  return { required, measured, gap, excess, cls };
}

export const CLASS_STYLE: Record<GapClass, { bg: string; fg: string }> = {
  large_gap: { bg: 'color-mix(in srgb, var(--color-alert) 70%, transparent)', fg: 'var(--color-paper)' },
  partial_gap: { bg: 'color-mix(in srgb, var(--color-signal) 45%, transparent)', fg: 'var(--color-paper)' },
  on_track: { bg: 'color-mix(in srgb, var(--color-brand-green) 45%, transparent)', fg: 'var(--color-paper)' },
  beyond_goal: { bg: 'color-mix(in srgb, var(--color-brand-blue) 55%, transparent)', fg: 'var(--color-paper)' },
  little_required: { bg: 'color-mix(in srgb, var(--color-div-mid) 35%, transparent)', fg: 'var(--color-paper-dim)' },
  not_assessed: { bg: 'transparent', fg: 'var(--color-paper-mute)' },
};

/** A level (0-100) as a teal fill whose strength follows the value. */
export const levelStyle = (v: number | null): { background: string; color: string } =>
  v == null ? { background: 'transparent', color: 'var(--color-paper-mute)' } : { background: `color-mix(in srgb, var(--color-brand-teal) ${Math.round(Math.min(100, Math.max(0, v)) * 0.75)}%, transparent)`, color: 'var(--color-paper)' };

export const VERB_LABEL: Record<string, string> = {
  secure: 'Secure', preserve: 'Preserve', catch_up: 'Catch Up', partner: 'Partner', accelerate: 'Accelerate', deploy_high: 'High deployment priority', deploy_medium: 'Medium deployment priority', deploy_low: 'Low deployment priority', watch: 'Watch', not_assessed: 'Not assessed',
};
export const PATTERN_LABEL: Record<string, string> = {
  heavy_matched: 'Heavy support, covers the needs', heavy_unmatched: 'Heavy support, weak fit', light: 'Light support', none: 'No recorded support',
};
export const ALIGNMENT_LABEL: Record<string, string> = {
  aligned: 'aligned', under_prioritized: 'under-prioritized', over_prioritized: 'over-prioritized', misaligned: 'misaligned',
  deployment_gap: 'under-response (deployment)', mixed: 'mixed', insufficient_data: 'insufficient data',
};
export const STAGE_SHORT: Record<string, string> = {
  Extraction: 'Extraction', Refining: 'Refining', Components: 'Components', Assembly: 'Assembly', Deployment: 'Deployment', Recovery: 'Recovery',
};

export const moduleCellKey = (c: { iso3: string; tech: string; stage: string }): string => `${c.iso3}|${c.tech}|${c.stage}`;

/** The goal behind a lens for one cell, in words (what the lens read). */
export function goalWords(cell: ModuleCell, lens: LensId): string {
  switch (lens) {
    case 'need':
      return cell.posture_need == null ? 'no need assessed' : `need ${cell.posture_need.toFixed(2)}`;
    case 'choice':
      return cell.verb ? VERB_LABEL[cell.verb] ?? cell.verb : 'not assessed';
    case 'competitiveness':
      return cell.competitive_position ? `${cell.competitive_position}, choice ${VERB_LABEL[cell.choice_scored ?? ''] ?? cell.choice_scored ?? '–'}` : 'no position (Deployment / Recovery)';
    case 'aib_role': {
      const r = cell.roles.filter((x) => x.role_class !== 'none');
      return r.length ? [...new Set(r.map((x) => x.role))].join(', ') : 'no build, capability or demand role';
    }
  }
}

/** Mean of the defined values; null when there are none. */
export const mean = (xs: (number | null)[]): number | null => {
  const v = xs.filter((x): x is number => x != null && Number.isFinite(x));
  return v.length ? v.reduce((a, b) => a + b, 0) / v.length : null;
};
