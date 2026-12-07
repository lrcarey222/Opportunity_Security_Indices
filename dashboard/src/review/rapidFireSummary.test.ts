// The rapid-fire summaries, export and demo rounds: aggregate.ts rapidFireSummary (per statement n, distribution,
// mean -2..2, agree / disagree shares, skip rate, contested and polarised flags; by product; the habit-of-agreeing
// check; by expertise match; before vs after the cases; the latest round per reviewer only), buildDashboard's count
// by kind, exports.ts qc_rapid_fire.csv (formula guard, names off by default) and demo.ts makeDemoRapidFire.

import { describe, expect, it } from 'vitest';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
// @ts-expect-error: a plain ES module CLI without type declarations
import { run } from '../../scripts/review/export-review.mjs';
import { buildDashboard, rapidFireExpertiseMatch, rapidFireStatementTags, rapidFireSummary, reviewerRapidFireCounts } from './aggregate.ts';
import { newSubmission } from './context.ts';
import { makeDemoRapidFire, makeDemoSubmissions, SYNTHETIC } from './demo.ts';
import { csvFiles, RAPID_FIRE_COLUMNS, rapidFireRows } from './exports.ts';
import { validateSubmission } from './manifest.ts';
import { pseudonymReviewerCode } from './privacy.ts';
import type { RapidFireAnswer, RapidFirePayload, ReviewerProfile, Submission } from './model.ts';
import { rapidFireFile, RF_STATEMENTS } from './views/__fixtures__/rapidFireFixture.ts';

const FILE = rapidFireFile();
const ST = RF_STATEMENTS;
const sha = (id: string) => ST.find((s) => s.id === id)?.statement_sha256 as string;

const person = (id: string, over: Partial<ReviewerProfile> = {}): ReviewerProfile => ({
  reviewer_id: id,
  name: `Name ${id}`,
  anonymous: false,
  countries: [],
  sectors: [],
  stages: [],
  methods: [],
  confidence: {},
  familiarity_neis: 0,
  familiarity_explorer: 0,
  advised_on: [],
  created_at: '2026-11-20T00:00:00Z',
  ...over,
});
const JAPAN_GRID = { countries: ['JPN'], sectors: ['electric-grid'], confidence: { 'country:JPN': 4, 'sector:electric-grid': 4 } };

let k = 0;
/** A round answering the statements in id order (answers[i] for ST[i]; null leaves it out). */
function round(p: ReviewerProfile, answers: (RapidFireAnswer | null)[], o: { open?: number; at?: string; comment?: string } = {}): Submission {
  const order = ST.map((s) => s.id);
  const entries = order.flatMap((id, i) => (answers[i] ? [{ statement_id: id, statement_sha256: sha(id), answer: answers[i] as RapidFireAnswer, position: i + 1, response_ms: 2000, comment: i === 0 ? (o.comment ?? null) : null }] : []));
  const payload: RapidFirePayload = { set_sha256: FILE.set_sha256, order, entries, completed: entries.length === order.length, open_cases_at_start: o.open ?? 0 };
  k += 1;
  return newSubmission('rapid_fire', payload, { profile: p, campaign_id: 'c1', release: { data_release: FILE.data_release, app_commit: 'test' }, now: o.at ?? `2026-11-21T00:${String(k).padStart(2, '0')}:00Z`, uuid: () => `rf-${k}` });
}

// ST: RF_001 country/action (JPN grid), RF_002 country/restraint, RF_003 sector/action, RF_004 partnership/action,
// RF_005 framework/restraint (no subject), RF_006 compact/restraint
const A = person('rv-a', JAPAN_GRID);
const B = person('rv-b', JAPAN_GRID);
const C = person('rv-c');
const D = person('rv-d');
const SUBS = [
  // A's first round is replaced by the later one
  round(A, ['strongly_agree', 'strongly_agree', 'strongly_agree', 'strongly_agree', 'strongly_agree', 'strongly_agree'], { at: '2026-11-20T09:00:00Z' }),
  round(A, ['disagree', 'agree', 'strongly_agree', 'agree', 'neutral', 'skip'], { at: '2026-11-21T09:00:00Z', comment: '=HYPERLINK("x")' }),
  round(B, ['strongly_disagree', 'strongly_agree', 'agree', 'agree', 'agree', 'agree'], { open: 2 }),
  round(C, ['agree', 'strongly_disagree', 'agree', 'disagree', 'skip', null], { open: 1 }),
  round(D, ['neutral', 'agree', 'agree', 'agree', 'agree', 'agree']),
];

describe('rapidFireSummary', () => {
  const r = rapidFireSummary(SUBS, ST);
  const row = (id: string) => r.statements.find((x) => x.statement_id === id) as (typeof r.statements)[number];

  it('counts the latest round per reviewer only', () => {
    expect(r.n_rounds).toBe(4);
    expect(r.n_rounds_all).toBe(5);
    expect(r.n_completed).toBe(3);
    expect(r.n_ratings + r.n_skips).toBe(6 + 6 + 5 + 6);
    expect(r.n_skips).toBe(2);
  });

  it('per statement: distribution, mean, shares, skip rate and the contested / polarised flags', () => {
    const s1 = row('RF_001'); // disagree, strongly_disagree, agree, neutral
    expect(s1.counts).toMatchObject({ disagree: 1, strongly_disagree: 1, agree: 1, neutral: 1, skip: 0 });
    expect(s1.n).toBe(4);
    expect(s1.mean).toBeCloseTo(-0.5);
    expect(s1.share_disagree).toBeCloseTo(0.5);
    expect(s1.contested).toBe(true);
    expect(s1.polarised).toBe(true);
    expect(s1.n_comments).toBe(1);
    expect(s1.n_expert).toBe(2); // A and B know Japan's grid
    expect(s1.mean_expert).toBeCloseTo(-1.5);
    const s2 = row('RF_002'); // agree, strongly_agree, strongly_disagree, agree: a quarter disagree
    expect(s2.contested).toBe(false);
    expect(s2.polarised).toBe(true);
    const s5 = row('RF_005'); // neutral, agree, skip, agree
    expect(s5.n).toBe(3);
    expect(s5.skip_rate).toBeCloseTo(0.25);
    expect(s5.contested || s5.polarised).toBe(false);
    const s6 = row('RF_006'); // skip, agree, (not reached), agree
    expect(s6.n).toBe(2);
    expect(s6.contested).toBe(false); // too few ratings to flag
    // most contested first
    expect(r.statements[0].statement_id).toBe('RF_001');
    expect(row('RF_003').text).toBe(ST[2].text);
  });

  it('by product, the habit-of-agreeing check, expertise and timing', () => {
    expect(r.by_product.map((g) => g.group)).toEqual(['country', 'sector', 'partnership', 'compact', 'framework']);
    expect(r.by_product.find((g) => g.group === 'country')?.n).toBe(8);
    expect(r.acquiescence.action.n).toBe(12);
    expect(r.acquiescence.restraint.n).toBe(9);
    expect(r.acquiescence.gap).toBeCloseTo((r.acquiescence.action.mean as number) - (r.acquiescence.restraint.mean as number));
    const ex = Object.fromEntries(r.by_expertise.map((g) => [g.group, g]));
    expect(ex.in.n).toBe(2);
    expect(ex.no_subject.n_statements).toBe(2); // the framework statement and the compact one (a compact id names no sector or country)
    const t = Object.fromEntries(r.by_timing.map((g) => [g.group, g]));
    expect(t.before_cases.n + t.before_cases.n_skip).toBe(11); // B and C
    expect(t.after_cases.n + t.after_cases.n_skip).toBe(12); // A and D
    expect(r.set_sha256s).toEqual([FILE.set_sha256]);
  });

  it('without the statement set, statements are listed by id; empty input gives an empty summary', () => {
    const bare = rapidFireSummary(SUBS);
    expect(bare.statements.every((s) => s.text === null && s.product === null)).toBe(true);
    expect(bare.by_product.map((g) => g.group)).toEqual(['unknown']);
    expect(rapidFireSummary([]).statements).toEqual([]);
  });

  it('buildDashboard counts the rounds by kind and carries the summary', () => {
    const d = buildDashboard({ submissions: SUBS, cases: [], rapidFire: ST });
    expect(d.overview.by_kind.rapid_fire).toBe(5);
    expect(d.rapid_fire.n_rounds).toBe(4);
  });

  it('the reviewer counts their own latest round', () => {
    expect(reviewerRapidFireCounts(SUBS.filter((s) => s.reviewer.reviewer_id === 'rv-a'))).toEqual({ n_rated: 5, n_skipped: 1, completed: true });
    expect(reviewerRapidFireCounts([])).toBeNull();
  });

  it('statement tags and the expertise match', () => {
    expect(rapidFireStatementTags(ST[3])).toEqual({ sectors: ['batteries'], countries: ['KOR', 'AUS'], stage: null });
    expect(rapidFireExpertiseMatch(SUBS[1].reviewer, ST[0])).toBe('in');
    expect(rapidFireExpertiseMatch(SUBS[3].reviewer, ST[0])).toBe('outside');
    expect(rapidFireExpertiseMatch(SUBS[1].reviewer, ST[4])).toBe('no_subject');
  });
});

describe('qc_rapid_fire.csv', () => {
  it('one row per entry, every round flagged latest or not; names off by default; formula guard on comments', () => {
    const rows = rapidFireRows(SUBS, { rapidFire: ST });
    expect(rows).toHaveLength(6 + 6 + 6 + 5 + 6);
    expect(Object.keys(rows[0])).toEqual([...RAPID_FIRE_COLUMNS]);
    expect(rows.filter((x) => x.latest_round).length).toBe(23);
    const a = rows.find((x) => x.latest_round && x.reviewer_code === pseudonymReviewerCode('rv-a') && x.statement_id === 'RF_001');
    expect(a).toMatchObject({ answer: 'disagree', score: -1, skipped: false, expertise_match: 'in', statement_current: true, product: 'country', polarity: 'action', after_cases: true });
    expect(rows.find((x) => x.answer === 'skip')?.score).toBeNull();
    const files = csvFiles(SUBS, [], [], { rapidFire: ST });
    const f = files.find((x) => x.name === 'qc_rapid_fire.csv');
    expect(f?.rows).toBe(29);
    expect(f?.text).not.toContain('Name rv-a');
    expect(f?.text).toContain(`'=HYPERLINK`);
    expect(f?.text.split(/\r?\n/)[0]).toBe(RAPID_FIRE_COLUMNS.join(','));
    const named = csvFiles(SUBS, [], [], { rapidFire: ST, includeNames: true }).find((x) => x.name === 'qc_rapid_fire.csv');
    expect(named?.text.split(/\r?\n/)[0]).toContain('reviewer_code,reviewer_name');
    expect(named?.text).toContain('Name rv-a');
  });
});

describe('makeDemoRapidFire', () => {
  const demo = makeDemoRapidFire(ST, 7, 'c1', { data_release: FILE.data_release, app_commit: 'abc', set_sha256: FILE.set_sha256 });

  it('is deterministic, valid and unmistakably synthetic', () => {
    expect(makeDemoRapidFire(ST, 7, 'c1', { data_release: FILE.data_release, app_commit: 'abc', set_sha256: FILE.set_sha256 })).toEqual(demo);
    expect(demo.length).toBe(6);
    for (const s of demo) {
      expect(validateSubmission(s).errors).toEqual([]);
      expect(s.submission_id.startsWith('SUB-DEMO-')).toBe(true);
      expect(s.reviewer.reviewer_id.startsWith('DEMO-')).toBe(true);
      expect(s.reviewer.name).toBeNull();
      for (const e of s.payload.entries) if (e.comment) expect(e.comment.startsWith(SYNTHETIC)).toBe(true);
    }
    expect(makeDemoRapidFire([], 1)).toEqual([]);
  });

  it('exercises the summaries: a contested and a polarised statement, skips, a round ended early, both timings, a replaced round', () => {
    const r = rapidFireSummary(demo, ST);
    expect(r.n_rounds).toBe(5);
    expect(r.n_rounds_all).toBe(6);
    expect(r.statements.find((s) => s.statement_id === 'RF_001')?.contested).toBe(true);
    const s2 = r.statements.find((s) => s.statement_id === 'RF_002');
    expect(s2?.polarised).toBe(true);
    expect(s2?.contested).toBe(false);
    expect(r.n_completed).toBe(4);
    expect(r.by_timing.map((g) => g.group).sort()).toEqual(['after_cases', 'before_cases']);
    expect(r.by_expertise.some((g) => g.group === 'in')).toBe(true);
  });

  it('makeDemoSubmissions appends the rounds only when given the statements, leaving the other rows unchanged', () => {
    const without = makeDemoSubmissions([], [], [], 3, 'c1');
    expect(without.some((s) => s.kind === 'rapid_fire')).toBe(false);
    const withRf = makeDemoSubmissions([], [], [], 3, 'c1', { rapidFire: ST });
    expect(withRf.filter((s) => s.kind === 'rapid_fire')).toHaveLength(6);
    expect(withRf.filter((s) => s.kind !== 'rapid_fire')).toEqual(without);
  });
});

describe('export-review --rapid-fire', () => {
  it('writes qc_rapid_fire.csv with the statement text from the set, names off, and counts the rounds', () => {
    const tmp = mkdtempSync(join(tmpdir(), 'aib-review-rapid-'));
    try {
      writeFileSync(join(tmp, 'subs.json'), JSON.stringify(SUBS));
      writeFileSync(join(tmp, 'rapid_fire.json'), JSON.stringify(FILE));
      const out = join(tmp, 'out');
      const quiet = { log: () => {}, warn: () => {}, error: () => {} };
      expect(run(['--submissions', join(tmp, 'subs.json'), '--rapid-fire', join(tmp, 'rapid_fire.json'), '--out', out], quiet)).toBe(0);
      const csv = readFileSync(join(out, 'qc_rapid_fire.csv'), 'utf8');
      expect(csv.split(/\r?\n/)[0]).toBe(RAPID_FIRE_COLUMNS.join(','));
      expect(csv).toContain(ST[0].text);
      expect(csv).not.toContain('Name rv-a');
      const summary = JSON.parse(readFileSync(join(out, 'export_summary.json'), 'utf8'));
      expect(summary.n_rapid_fire_rounds).toBe(5);
      expect(summary.files.find((f: { name: string }) => f.name === 'qc_rapid_fire.csv').rows).toBe(29);
    } finally {
      rmSync(tmp, { recursive: true, force: true });
    }
  });
});
