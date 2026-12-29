// Policy strength in the Explorer's Country and Sector policy sections (2026-12-04). The slices written by
// scripts/46_build_policy_module.R (R/policy_module/pmod_explorer.R) into data/policy-strength/explorer/: an index, one
// file per economy and one per technology, from the Industrial Policy Strength module (methodology 0.10.0; G20 economies
// only). Each cell carries its policy strength (need-weighted coverage of what the step still needs, with the range
// unknown evidence allows), its support intensity (how much active support reaches it, whatever its fit), and the
// level of policy each goal asks for: the Country module's choice and need, competitiveness, and the AIB roles.
// gapReading() reads measured policy against one of those levels; the levels and thresholds come from the files.

import { useEffect, useState } from 'react';

export type GoalId = 'choice' | 'need' | 'competitiveness' | 'aib_role';
export type GapClass = 'large_gap' | 'partial_gap' | 'on_track' | 'beyond_goal' | 'little_required' | 'not_assessed';
export type Measure = 'strength' | 'intensity';

export interface StrengthCell {
  tech: string;
  stage: string;
  /** policy strength 0-100 (null when no record reaches the step) and its range */
  s: number | null;
  sl: number | null;
  su: number | null;
  /** support intensity 0-100 */
  i: number | null;
  /** heavy_matched | heavy_unmatched | light | none */
  pat: string | null;
  /** policy records reaching the step */
  n: number;
  /** position against the world leader (producing steps): leader | contender | lagging | absent | declining */
  pos: string | null;
  /** the Country module's choice (secure, preserve, catch_up, partner, accelerate, watch) */
  verb: string | null;
  need: number | null;
  req: Record<GoalId, number | null>;
  roles: string[];
  top: { id: string; name: string; s: number | null; i: number | null }[];
}

interface SliceMeta {
  schema: 'osi-policy-strength-explorer';
  schema_version: number;
  methodology_version: string;
  nipo_extract: string;
  created: string;
  classes: { thresholds: { beyond_excess_min: number; little_required_max: number; large_gap_min: number; partial_gap_min: number }; order: GapClass[]; labels: Record<GapClass, string> };
  lenses: { id: GoalId; label: string; question: string }[];
}
export interface CountrySlice extends SliceMeta { iso3: string; label: string; set: string; records: number; mean_strength: number; mean_intensity: number | null; cells: StrengthCell[] }
export interface SectorRow extends StrengthCell { iso3: string; label: string }
export interface SectorSlice extends SliceMeta { tech: string; slug: string; countries: { iso3: string; label: string; records: number }[]; rows: SectorRow[] }
interface Index { schema: string; countries: Record<string, string>; techs: Record<string, string>; nipo_extract: string; methodology_version: string }

const base = (): string => {
  const b = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  return `${b.endsWith('/') ? b : `${b}/`}data/policy-strength/explorer/`;
};

const cache = new Map<string, Promise<unknown>>();
function getJson<T>(file: string, check: (x: unknown) => boolean): Promise<T> {
  let p = cache.get(file);
  if (!p) {
    p = fetch(`${base()}${file}`).then(async (r) => {
      if (!r.ok) throw new Error(`${file}: ${r.status}`);
      const j: unknown = await r.json();
      if (!check(j)) throw new Error(`${file} is not a policy-strength slice`);
      return j;
    });
    p.catch(() => cache.delete(file));
    cache.set(file, p);
  }
  return p as Promise<T>;
}
const isIndex = (x: unknown) => (x as Index)?.schema === 'osi-policy-strength-explorer-index';
const isSlice = (x: unknown) => (x as SliceMeta)?.schema === 'osi-policy-strength-explorer';

export type Load<T> = { status: 'loading' } | { status: 'none' } | { status: 'error'; message: string } | { status: 'ready'; data: T };

function useSlice<T>(pick: (ix: Index) => string | undefined, key: string | null): Load<T> {
  const [s, setS] = useState<Load<T>>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    if (!key) {
      setS({ status: 'none' });
      return;
    }
    setS({ status: 'loading' });
    getJson<Index>('index.json', isIndex)
      .then((ix) => {
        const f = pick(ix);
        if (!f) return null;
        return getJson<T>(f, isSlice);
      })
      .then(
        (d) => live && setS(d ? { status: 'ready', data: d } : { status: 'none' }),
        (e: unknown) => live && setS({ status: 'error', message: e instanceof Error ? e.message : String(e) }),
      );
    return () => {
      live = false;
    };
    // pick is derived from key
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [key]);
  return s;
}

/** One economy's slice; `none` when the economy is not covered (the G20 economies are). */
export const useCountryStrength = (iso3: string | null): Load<CountrySlice> => useSlice<CountrySlice>((ix) => (iso3 ? ix.countries[iso3] : undefined), iso3);
/** One technology's slice (by its label, e.g. "Electric Grid"); `none` for a technology the module does not cover. */
export const useSectorStrength = (tech: string | null): Load<SectorSlice> => useSlice<SectorSlice>((ix) => (tech ? ix.techs[tech] : undefined), tech);

export interface GapReading { required: number | null; measured: number | null; gap: number | null; excess: number | null; cls: GapClass }

/** Measured policy against the level a goal asks for (gap = max(0, required - measured)); no record = no policy. */
export function gapReading(c: StrengthCell, goal: GoalId, measure: Measure, classes: SliceMeta['classes']): GapReading {
  const required = c.req[goal];
  const raw = measure === 'strength' ? c.s : c.i;
  const measured = raw ?? (c.n === 0 ? 0 : null);
  if (required == null || measured == null) return { required, measured, gap: null, excess: null, cls: 'not_assessed' };
  const t = classes.thresholds;
  const gap = Math.max(0, required - measured);
  const excess = measured - required;
  const cls: GapClass =
    excess >= t.beyond_excess_min ? 'beyond_goal' : required <= t.little_required_max ? 'little_required' : gap >= t.large_gap_min ? 'large_gap' : gap >= t.partial_gap_min ? 'partial_gap' : 'on_track';
  return { required, measured, gap, excess, cls };
}

/** Points short of the level (−n) or above it (+n), rounded first. */
export function gapText(r: GapReading): string {
  if (r.gap == null) return '–';
  const g = Math.round(r.gap);
  const e = Math.round(r.excess ?? 0);
  return g > 0 ? `−${g}` : e > 0 ? `+${e}` : '0';
}

/** The class words for the Country module's choice (the goal the cards lead with). */
export const CHOICE_CLASS_WORDS: Record<GapClass, string> = {
  large_gap: 'Well short of what the choice asks',
  partial_gap: 'Somewhat short of what the choice asks',
  on_track: 'Roughly what the choice asks',
  beyond_goal: 'More than the choice asks',
  little_required: 'The choice asks little policy',
  not_assessed: 'No choice for this step',
};

export const CLASS_FILL: Record<GapClass, string> = {
  large_gap: 'color-mix(in srgb, var(--color-alert) 70%, transparent)',
  partial_gap: 'color-mix(in srgb, var(--color-signal) 45%, transparent)',
  on_track: 'color-mix(in srgb, var(--color-brand-green) 45%, transparent)',
  beyond_goal: 'color-mix(in srgb, var(--color-brand-blue) 55%, transparent)',
  little_required: 'color-mix(in srgb, var(--color-div-mid) 35%, transparent)',
  not_assessed: 'transparent',
};

export const PATTERN_WORDS: Record<string, string> = {
  heavy_matched: 'heavy support that covers the remaining needs',
  heavy_unmatched: 'heavy support with a weak fit to the remaining needs',
  light: 'light support',
  none: 'no recorded support',
};

export const POSITION_WORDS: Record<string, string> = {
  leader: 'a world leader',
  contender: 'a contender',
  lagging: 'behind the leaders',
  absent: 'not present',
  declining: 'a declining industry',
};

export const GOAL_SHORT: Record<GoalId, string> = { choice: 'Choice', need: 'Need', competitiveness: 'Competitiveness', aib_role: 'AIB roles' };

/** The router path of the lab view of one cell (the full decomposition: sub-scores, constraints, records). */
export function labPath(set: string, iso3: string, tech: string, stage: string): string {
  return `/lab/policy-strength?${set !== 'us_pilot' ? `set=${encodeURIComponent(set)}&` : ''}view=cell&cell=${encodeURIComponent(`${iso3}|${tech}|${stage}`)}`;
}
