// Industrial Policy Strength prototype data (scripts/44_build_industrial_policy_strength.R writes
// public/data/policy-strength/policy-strength.json). The R engine computes every number; this module only
// types and displays the decomposed result (docs/industrial-policy-strength-methodology.md).

export type Confidence = 'high' | 'medium' | 'low' | 'insufficient';
export type SubStatus = 'observed' | 'partial' | 'unknown' | 'not_applicable';

export interface Subscore {
  id: string;
  label: string;
  pillar: 'fit' | 'force' | 'delivery';
  max: number;
  status: SubStatus;
  score: number | null;
  observed_max: number;
  confidence: Confidence;
  evidence: string[];
  reasoning: string;
  missing_fields: string[];
  source: string[];
  detail?: Record<string, unknown>[] | null;
}

export interface PillarRow { pillar: string; label: string; points: number; max: number; observed_max: number; observed_fraction: number | null }
export interface CapRow { cap_id: string; label: string; max_score: number; reason: string }

export interface PolicyScore {
  policy_id: string;
  tech: string;
  stage: string;
  instrument_archetype: string | null;
  subscores: Subscore[];
  pillars: PillarRow[];
  pre_cap_score: number | null;
  raw_score_lower: number;
  raw_score_upper: number;
  caps_triggered: CapRow[];
  final_score: number | null;
  final_lower: number | null;
  final_upper: number | null;
  completeness: number;
  confidence: Confidence;
  display_status: string;
  headline_missing: string[];
  explanation: string;
}

export interface NeedRow { profile_id: string; constraint_id: string; weight: number; gateway: boolean; rationale: string; sources: string; confidence: Confidence; review_status: string }
// One record's support-intensity contribution to a cell (methodology support_intensity, since 0.9.0).
export interface IntensityRow {
  policy_id: string; mechanism: string; reach: string; mapping_confidence: string;
  coverage_factor: number; legal_factor: number; status_factor: number; i: number;
}

export interface CoverageRow {
  constraint_id: string; label: string; weight: number; gateway: boolean; coverage: number; coverage_lower: number; coverage_upper: number;
  n_policies: number; n_unknown: number; mechanisms: string; best_policy: string | null;
}
export interface ContributionRow {
  policy_id: string; constraint_id: string; mechanism: string; targeted: boolean; fit: number | null; fit_status: string;
  context_fit: number | null; strength: number | null; cap_ratio: number; e: number | null; e_lower: number; e_upper: number;
}
export interface FlagRow { flag: string; severity: string; item: string; message: string }

export interface CellResult {
  country: string;
  tech: string;
  stage: string;
  maturity: string | null;
  maturity_confidence: string | null;
  competitive_position?: string | null;
  demand_base?: string | null;
  objectives: string[];
  status: 'scored' | 'no_need_profile';
  need: NeedRow[] | null;
  coverage: CoverageRow[];
  contributions: ContributionRow[];
  strongest: { policy_id: string; need_weighted_contribution: number; final_score: number | null; display_status: string }[];
  flags: FlagRow[];
  spillovers_in: { policy_id: string; direction: string; mechanism: string }[];
  summary: {
    strength: number | null; strength_lower?: number; strength_upper?: number; strength_before_gateway_cap?: number;
    gateway_capped?: boolean; pillars?: { pillar: string; label: string; max: number; value: number | null }[];
    completeness?: number | null; confidence?: Confidence; display_status: string; n_records?: number; methodology_version?: string;
    intensity?: number | null; intensity_mechanisms?: number | null; known_value_usd?: number | null;
    support_pattern?: string | null; support_pattern_label?: string | null;
  };
  intensity?: IntensityRow[];
  gap: {
    need: number | null; need_normalised: number | null; strength: number | null; gap: number | null; quadrant: string | null; quadrant_label: string | null;
    required_strength?: number | null; competitiveness_gap?: number | null; competitiveness_excess?: number | null;
    competitiveness_class?: string | null; competitiveness_label?: string | null;
  };
  policy_scores: PolicyScore[];
  effectiveness: { metric_id: string; family: string; label: string; status: string; candidate_source: string }[];
}

export interface EvidenceItem { value: unknown; confidence?: Confidence; source?: string; evidence?: string }
export interface PolicyRecord {
  policy_id: string; package_id: string | null; country: string; policy_name: string; source_database: string | null;
  source_ids: string[]; source_url: string | null; announcement_date: string | null; implementation_date: string | null;
  status: string | null; instrument_type_raw: string | null; instrument_archetype: string | null; stated_objectives: string[];
  mappings: { tech: string; stage: string; reach: string; confidence: string; note: string | null }[];
  financial_value_usd: number | null; operational: boolean; evidence: Record<string, EvidenceItem>;
  spillovers: { tech: string; stage: string; direction: string; mechanism: string; source: string | null }[];
  analyst_notes: string | null; record_status: string | null;
}

export type Row = Record<string, string | number | boolean | null>;

export interface PolicyStrengthBundle {
  schema: 'osi-policy-strength';
  schema_version: number;
  methodology_version: string;
  config_fingerprint: string;
  notice: string;
  set?: { set: string; country: string; label: string } | null;
  methodology: {
    pillars: Record<string, { label: string; max: number }>;
    subscores: Record<string, { pillar: string; label: string; max: number; rule: string; question: string }>;
    caps: Record<string, { max_score: number; label: string }>;
    aggregation: Record<string, string | number>;
    policy_gap: Record<string, unknown>;
  };
  ontology: { families: Row[]; constraints: Row[]; subconstraints: Row[]; instruments: Row[]; maturity: Row[]; sequencing: Row[]; stages: string[] };
  matrices: { constraint: Row[]; maturity: Row[]; stage: Row[] };
  need_profiles: Row[];
  records: PolicyRecord[];
  cells: CellResult[];
  review_queue: Row[];
}

export const MATURITY_IDS = ['research', 'pilot_demo', 'foak', 'scale_up', 'mature', 'transition'] as const;

function base(): string {
  const b = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  return `${b.endsWith('/') ? b : `${b}/`}data/policy-strength/`;
}

export interface PolicySetEntry {
  set: string;
  country: string;
  label: string;
  file: string;
  records: number;
  cells: number;
  mean_strength: number;
  mean_intensity?: number;
  methodology_version: string;
}

// The country sets the lab can show (policy-strength-sets.json, written by scripts/44). An empty list when the index
// is absent, in which case the lab shows the default (US) bundle only.
export async function loadSetIndex(): Promise<PolicySetEntry[]> {
  try {
    const r = await fetch(`${base()}policy-strength-sets.json`, { cache: 'no-cache' });
    if (!r.ok) return [];
    const j = (await r.json()) as { schema?: string; sets?: PolicySetEntry[] };
    return j.schema === 'osi-policy-strength-sets' && Array.isArray(j.sets) ? j.sets : [];
  } catch {
    return [];
  }
}

export async function loadBundle(file = 'policy-strength.json'): Promise<PolicyStrengthBundle> {
  const r = await fetch(`${base()}${file}`, { cache: 'no-cache' });
  if (!r.ok) throw new Error(`policy strength bundle returned ${r.status}`);
  const j = (await r.json()) as PolicyStrengthBundle;
  if (j.schema !== 'osi-policy-strength') throw new Error('not a policy strength bundle');
  return j;
}

export const cellKey = (c: { country: string; tech: string; stage: string }): string => `${c.country}|${c.tech}|${c.stage}`;

/** A number for display; null / NaN as an en dash. */
export function fmt(v: number | null | undefined, digits = 0): string {
  return v == null || !Number.isFinite(v) ? '–' : v.toFixed(digits);
}
export const pct = (v: number | null | undefined): string => (v == null || !Number.isFinite(v) ? '–' : `${Math.round(v * 100)}%`);

/** Every scored policy x cell, for the inspector picker. */
export function policyCellOptions(b: PolicyStrengthBundle): { key: string; label: string; cell: CellResult; score: PolicyScore }[] {
  return b.cells.flatMap((cell) =>
    cell.policy_scores.map((score) => ({
      key: `${score.policy_id}@${cellKey(cell)}`,
      label: `${score.policy_id} in ${cell.tech} | ${cell.stage}`,
      cell,
      score,
    })),
  );
}

export const STATUS_LABEL: Record<string, string> = {
  complete: 'Complete evidence',
  incomplete: 'Incomplete evidence',
  insufficient_evidence: 'Insufficient evidence: provisional',
  no_records: 'No policy records in this set',
  no_need_profile: 'No need profile for this cell',
};
