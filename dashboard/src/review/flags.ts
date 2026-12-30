// Intelligence flags: NEIS Intelligence asks the review to look again at a posture cell (docs/QC_SYSTEM_DESIGN.md;
// NEIS Intelligence src/services/impacts/flags.ts). A flag is raised when several items a NEIS editor linked to the
// same assessment read, by NEIS's fixed rule table, as testing the Explorer's recommendation, setting it back, bearing
// on its Secure step or partnering outside its suggested partners. config/review/intelligence_flags.yml is generated
// by NEIS (`npm run impacts -- flags`) and never edited here; build-review-data.mjs validates it and publishes
// intelligence_flags.json for the admin's Intelligence flags tab.
//
// A flag is a request for a person to write a review case (review_cases.yml, with its authored brief). It is never a
// case, a verdict or a score change, and the build never turns one into a case.

export const FLAGS_SCHEMA = 'aib-intelligence-flags';
export const FLAGS_FILE = 'intelligence_flags.json';

export type FlagReading = 'tests' | 'setback' | 'chokepoint' | 'partner_outside';
export const FLAG_READINGS: readonly FlagReading[] = ['tests', 'setback', 'chokepoint', 'partner_outside'];
export const FLAG_READING_LABEL: Record<FlagReading, string> = {
  tests: 'tests the recommendation',
  setback: 'sets it back',
  chokepoint: 'bears on a Secure step',
  partner_outside: 'partners outside the suggested partners',
};

export interface FlagItem {
  event_id: string;
  event_slug: string;
  impact_id: string;
  review_timestamp: string;
  reading: FlagReading;
  reading_text: string;
}

export interface IntelligenceFlag {
  flag_id: string;
  assessment_id: string;
  iso3: string;
  tech: string;
  stage: string;
  choice: string;
  vintage: string;
  n_items: number;
  readings: Partial<Record<FlagReading, number>>;
  window: { from: string; to: string; days: number };
  raised_at: string;
  summary: string;
  items: FlagItem[];
}

/** A published flag: the flag plus the review cases that already cover its cell. */
export interface PublishedFlag extends IntelligenceFlag {
  covered_by: string[];
}

export interface FlagsDoc {
  schema: typeof FLAGS_SCHEMA;
  schema_version: 1;
  /** false when config/review/intelligence_flags.yml is absent (NEIS has not exported flags) */
  present: boolean;
  flags: PublishedFlag[];
}

const FLAG_ID_RE = /^flag-[0-9a-f]{10}$/;
const ASSESSMENT_RE = /^aib:posture:([A-Z]{3}):[a-z0-9-]+:[a-z0-9-]+$/;
const ISO_TS_RE = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z$/;
const isObj = (x: unknown): x is Record<string, unknown> => typeof x === 'object' && x !== null && !Array.isArray(x);
const isStr = (x: unknown): x is string => typeof x === 'string' && x.length > 0;

/** config/review/intelligence_flags.yml: {flags: [...]} (or a bare list). Errors name the flag and the field. */
export function validateIntelligenceFlags(obj: unknown): { errors: string[]; flags: IntelligenceFlag[] } {
  const e: string[] = [];
  const list = isObj(obj) && Array.isArray(obj.flags) ? obj.flags : obj;
  if (!Array.isArray(list)) return { errors: ['intelligence flags: a {flags: [...]} document is required'], flags: [] };
  const ids = new Set<string>();
  list.forEach((x, i) => {
    if (!isObj(x)) return void e.push(`flags[${i}]: not an object`);
    const where = `flags[${i}] ${String(x.flag_id)}`;
    if (!isStr(x.flag_id) || !FLAG_ID_RE.test(x.flag_id)) e.push(`${where}.flag_id: flag-<10 hex>`);
    else if (ids.has(x.flag_id)) e.push(`${where}.flag_id: used more than once`);
    else ids.add(x.flag_id);
    const m = isStr(x.assessment_id) ? ASSESSMENT_RE.exec(x.assessment_id) : null;
    if (!m) e.push(`${where}.assessment_id: aib:posture:<ISO3>:<tech-slug>:<stage-slug>`);
    else if (x.iso3 !== m[1]) e.push(`${where}.iso3: must match the assessment id`);
    for (const f of ['tech', 'stage', 'choice', 'vintage', 'summary'] as const) if (!isStr(x[f])) e.push(`${where}.${f}: required`);
    if (!Number.isInteger(x.n_items) || (x.n_items as number) < 1) e.push(`${where}.n_items: a positive integer`);
    if (!isStr(x.raised_at) || !ISO_TS_RE.test(x.raised_at)) e.push(`${where}.raised_at: an ISO timestamp (Z)`);
    const w = x.window;
    if (!isObj(w) || !isStr(w.from) || !isStr(w.to) || !Number.isInteger(w.days)) e.push(`${where}.window: {from, to, days}`);
    if (!isObj(x.readings) || Object.keys(x.readings).some((k) => !(FLAG_READINGS as readonly string[]).includes(k)))
      e.push(`${where}.readings: counts by ${FLAG_READINGS.join(', ')}`);
    const items = Array.isArray(x.items) ? x.items : null;
    if (!items) e.push(`${where}.items: a list`);
    else {
      if (items.length !== x.n_items) e.push(`${where}.items: ${items.length} listed, n_items says ${String(x.n_items)}`);
      items.forEach((it, j) => {
        if (!isObj(it) || !isStr(it.event_slug) || !isStr(it.impact_id) || !(FLAG_READINGS as readonly string[]).includes(String(it.reading)))
          e.push(`${where}.items[${j}]: {event_id, event_slug, impact_id, review_timestamp, reading, reading_text}`);
      });
    }
  });
  return { errors: e, flags: e.length ? [] : (list as IntelligenceFlag[]) };
}

/** The posture-cell review cases already covering a flag's cell (iso3 x tech x stage). */
export function coveringCases(flag: Pick<IntelligenceFlag, 'iso3' | 'tech' | 'stage'>, cases: readonly unknown[]): string[] {
  return cases
    .filter(isObj)
    .filter((c) => c.kind === 'posture_cell' && isObj(c.key) && c.key.iso3 === flag.iso3 && c.key.tech === flag.tech && c.key.stage === flag.stage)
    .map((c) => String(c.case_id));
}

/** The published document: the flags (newest first) with their covering cases. */
export function flagsDoc(flags: readonly IntelligenceFlag[] | null, cases: readonly unknown[]): FlagsDoc {
  return {
    schema: FLAGS_SCHEMA,
    schema_version: 1,
    present: flags !== null,
    flags: [...(flags ?? [])]
      .sort((a, b) => b.raised_at.localeCompare(a.raised_at) || a.flag_id.localeCompare(b.flag_id))
      .map((f) => ({ ...f, covered_by: coveringCases(f, cases) })),
  };
}

/** The Country profile's cell drawer for a flag's cell (the review cases' explorer_path form). */
export const flagExplorerPath = (f: Pick<IntelligenceFlag, 'iso3' | 'tech' | 'stage'>): string => `/countries/${f.iso3}?node=${encodeURIComponent(`${f.tech}|${f.stage}`)}`;
