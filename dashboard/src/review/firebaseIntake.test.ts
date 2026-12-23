// The Firebase intake (review/firebaseIntake.ts, docs/QC_FIREBASE.md): where a submission is written, what is stored,
// the generated security rules and reading an export back. The rules are checked two ways: their text (the
// committed docs/review_intake/database.rules.json is what the configs generate) and their meaning, by evaluating
// the generated expressions here the way the database does for a REST write at a record path. The evaluator covers
// only what these rules use (.write and .validate on $campaign/$kind/$id and its children; contains, matches,
// beginsWith, hasChildren, isString, isNumber, exists, val, now); a rule error counts as a refusal, as it does in
// Firebase. The live check is send-test-submission.mjs --format firebase --check-rules.

import { readFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { afterAll, beforeAll, describe, expect, it } from 'vitest';
import { newSubmission } from './context.ts';
import {
  DEFAULT_INTAKE_CONFIG,
  FIREBASE_ROOT,
  FIREBASE_TEST_ROOT,
  NO_CAMPAIGN_KEY,
  buildFirebaseRules,
  campaignWindow,
  firebaseRecord,
  firebaseRecordPath,
  firebaseRecordUrl,
  isDatabaseUrl,
  recordsFromExport,
  renderFirebaseRules,
  validateIntakeInputs,
  type FirebaseIntakeConfig,
  type RulesCampaign,
} from './firebaseIntake.ts';
import type { ReviewerProfile, Submission } from './model.ts';
// @ts-expect-error: a plain ES module CLI without type declarations
import { RULES_PATH, rulesText } from '../../scripts/review/build-firebase-rules.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));

const profile: ReviewerProfile = {
  reviewer_id: 'rv-0001',
  name: 'Someone',
  anonymous: false,
  organization: null,
  role: null,
  countries: ['KOR'],
  sectors: ['batteries'],
  stages: [],
  methods: [],
  confidence: { 'country:KOR': 5 },
} as unknown as ReviewerProfile;

/** A real submission as the app builds it (context.ts newSubmission), in a campaign or with none. */
function realSub(campaign: string | null = 'round1', kind: Submission['kind'] = 'data_issue'): Submission {
  const payload = { metric: null, what_is_wrong: 'it\'s "wrong" \\ here', severity: 'minor' };
  return { ...newSubmission('data_issue', payload as never, { profile, campaign_id: campaign, release: { data_release: null, app_commit: 'abc' } }), kind } as Submission;
}

const DAY = 86_400_000;
const active = (over: Partial<RulesCampaign> = {}): RulesCampaign => ({ campaign_id: 'round1', status: 'active', opens: '2027-01-10', closes: '2027-02-10', ...over });
const IN_WINDOW = Date.UTC(2027, 0, 20);

// ---- a small evaluator of the generated rules ----------------------------------------------------------------------

type Json = null | boolean | number | string | Json[] | { [k: string]: Json };
type RuleNode = { [k: string]: RuleNode | string | boolean };

const wrap = (v: Json | undefined) => ({
  val: () => (v === undefined ? null : v),
  exists: () => v !== undefined && v !== null,
  isString: () => typeof v === 'string',
  isNumber: () => typeof v === 'number',
  getPriority: () => (v && typeof v === 'object' && !Array.isArray(v) && (v as Record<string, Json>)['.priority'] !== undefined ? (v as Record<string, Json>)['.priority'] : null),
  hasChildren: (keys: string[]) => !!v && typeof v === 'object' && !Array.isArray(v) && keys.every((k) => (v as Record<string, Json>)[k] !== undefined),
  child: (k: string) => wrap(v && typeof v === 'object' && !Array.isArray(v) ? (v as Record<string, Json>)[k] : undefined),
});

/** Evaluate one rule expression; a thrown error (null.contains, a bad call) is false, as in Firebase. */
function evalRule(expr: string | boolean, vars: { $campaign: string; $kind: string; $id: string; newData: Json | undefined; data: Json | undefined; now: number }): boolean {
  if (typeof expr === 'boolean') return expr;
  try {
    const fn = new Function('$campaign', '$kind', '$id', 'newData', 'data', 'now', `return (${expr});`);
    return fn(vars.$campaign, vars.$kind, vars.$id, wrap(vars.newData), wrap(vars.data), vars.now) === true;
  } catch {
    return false;
  }
}

/**
 * Whether a REST PUT of `value` at <root>/<campaign>/<kind>/<id> is allowed, given what is stored there (`existing`)
 * and the server time. `value` holds received_at as {'.sv': 'timestamp'}, resolved to `now` as the server does.
 */
function allowed(rules: ReturnType<typeof buildFirebaseRules>, path: [string, string, string, string], value: Json, existing: Json | undefined, now: number): boolean {
  const [root, $campaign, $kind, $id] = path;
  const resolve = (v: Json): Json =>
    v && typeof v === 'object' && !Array.isArray(v) ? ('.sv' in v ? now : Object.fromEntries(Object.entries(v).map(([k, x]) => [k, resolve(x)]))) : v;
  const newData = resolve(value);
  const top = rules.rules as unknown as RuleNode;
  if (top['.write'] === true) return true;
  const node = ((((top[root] as RuleNode | undefined)?.$campaign as RuleNode | undefined)?.$kind as RuleNode | undefined)?.$id as RuleNode | undefined) ?? null;
  if (!node) return false;
  const vars = { $campaign, $kind, $id, newData, data: existing, now };
  if (!evalRule(node['.write'] as string | boolean, vars)) return false;
  if (newData === null) return true; // a delete: .validate does not run (and .write above already refused it)
  if (!evalRule(node['.validate'] as string | boolean, vars)) return false;
  for (const [k, v] of Object.entries(newData as Record<string, Json>)) {
    if (k === '.priority') continue; // a priority, not a child (checked by getPriority above)
    const child = (node[k] as RuleNode | undefined) ?? (node.$other as RuleNode);
    if (!evalRule(child['.validate'] as string | boolean, { ...vars, newData: v, data: undefined })) return false;
  }
  return true;
}

// the rule language's string methods, for the evaluator only
const added: string[] = [];
beforeAll(() => {
  const proto = String.prototype as unknown as Record<string, unknown>;
  const define = (name: string, fn: (this: string, ...a: never[]) => unknown) => {
    if (!(name in proto)) {
      Object.defineProperty(String.prototype, name, { value: fn, configurable: true, writable: true });
      added.push(name);
    }
  };
  define('contains', function (this: string, s: string) {
    return this.includes(s);
  });
  define('beginsWith', function (this: string, s: string) {
    return this.startsWith(s);
  });
  define('matches', function (this: string, re: RegExp) {
    return re.test(this);
  });
});
afterAll(() => {
  for (const name of added) delete (String.prototype as unknown as Record<string, unknown>)[name];
});

const put = (s: Submission, root = FIREBASE_ROOT): [string, string, string, string] => [root, s.campaign_id ?? NO_CAMPAIGN_KEY, s.kind, s.submission_id];
const rec = (s: Submission) => firebaseRecord(s) as unknown as Json;
const stored = (s: Submission, at = IN_WINDOW - DAY) => ({ body: JSON.stringify(s), received_at: at }) as Json;

// ---- tests ---------------------------------------------------------------------------------------------------------

describe('the kinds list', () => {
  it('is the validator\'s list (kept as a copy so the sink stays small)', async () => {
    const { SUBMISSION_KINDS: fromManifest } = await import('./manifest.ts');
    const { SUBMISSION_KINDS: local } = await import('./firebaseIntake.ts');
    expect([...local]).toEqual([...fromManifest]);
  });
});

describe('where a submission goes', () => {
  it('is filed by campaign, kind and id; no campaign goes under _none', () => {
    const s = realSub();
    expect(firebaseRecordPath(s)).toBe(`review/round1/data_issue/${s.submission_id}`);
    expect(firebaseRecordPath({ ...s, campaign_id: null })).toBe(`review/_none/data_issue/${s.submission_id}`);
    expect(firebaseRecordPath(s, FIREBASE_TEST_ROOT)).toMatch(/^review_test\//);
    expect(firebaseRecordUrl('https://x-default-rtdb.firebaseio.com/', s)).toBe(`https://x-default-rtdb.firebaseio.com/review/round1/data_issue/${s.submission_id}.json?print=silent`);
  });
  it('stores the JSON text unchanged, with a server timestamp', () => {
    const s = realSub();
    const r = firebaseRecord(s);
    expect(r.body).toBe(JSON.stringify(s));
    expect(JSON.parse(r.body)).toEqual(s);
    expect(r.received_at).toEqual({ '.sv': 'timestamp' });
  });
  it('accepts only a bare database URL', () => {
    for (const ok of ['https://neis-review-default-rtdb.firebaseio.com', 'https://neis-review-default-rtdb.europe-west1.firebasedatabase.app/', 'http://localhost:9000', 'http://127.0.0.1:9000/'])
      expect(isDatabaseUrl(ok), ok).toBe(true);
    for (const bad of ['http://x.firebaseio.com', 'https://x.firebaseio.com/review', 'https://x.firebaseio.com?ns=x', 'javascript:alert(1)', '', null])
      expect(isDatabaseUrl(bad), String(bad)).toBe(false);
  });
});

describe('campaign windows and config checks', () => {
  it('runs from the start of opens anywhere (UTC+14) to the end of closes anywhere (UTC-12)', () => {
    expect(campaignWindow(active())).toEqual({ from: Date.UTC(2027, 0, 9, 10), until: Date.UTC(2027, 1, 11, 12) });
    expect(campaignWindow(active({ opens: null, closes: null }))).toEqual({ from: null, until: null });
    expect(campaignWindow(active({ status: 'draft' }))).toBeNull();
    expect(campaignWindow(active({ status: 'closed' }))).toBeNull();
  });
  it('refuses bad configs', () => {
    expect(validateIntakeInputs([active()], DEFAULT_INTAKE_CONFIG)).toEqual([]);
    expect(validateIntakeInputs([active({ campaign_id: 'Round 1' })], DEFAULT_INTAKE_CONFIG).join()).toMatch(/slug/);
    expect(validateIntakeInputs([active({ campaign_id: '_none' })], DEFAULT_INTAKE_CONFIG).join()).toMatch(/slug/);
    expect(validateIntakeInputs([active(), active()], DEFAULT_INTAKE_CONFIG).join()).toMatch(/twice/);
    expect(validateIntakeInputs([active({ closes: '2027-01-01' })], DEFAULT_INTAKE_CONFIG).join()).toMatch(/before opens/);
    expect(validateIntakeInputs([active({ status: 'open' })], DEFAULT_INTAKE_CONFIG).join()).toMatch(/status/);
    expect(validateIntakeInputs([], { ...DEFAULT_INTAKE_CONFIG, no_campaign_kinds: ['nope'] }).join()).toMatch(/unknown kind/);
    expect(validateIntakeInputs([], { ...DEFAULT_INTAKE_CONFIG, max_body_chars: 10 }).join()).toMatch(/max_body_chars/);
    expect(() => buildFirebaseRules([active({ opens: '2027-13-01' })])).toThrow(/cannot build/);
  });
});

describe('the generated rules, evaluated', () => {
  const rules = buildFirebaseRules([active(), { campaign_id: 'draft1', status: 'draft', opens: null, closes: null }, { campaign_id: 'old', status: 'closed', opens: null, closes: null }]);

  it('nobody can read, and nothing outside a record node can be written', () => {
    expect(rules.rules['.read']).toBe(false);
    expect(rules.rules['.write']).toBe(false);
    expect(JSON.stringify(rules)).not.toMatch(/"\.read":\s*(true|")/);
  });
  it('accepts a real submission in an open campaign, inside its dates only', () => {
    const s = realSub();
    expect(allowed(rules, put(s), rec(s), undefined, IN_WINDOW)).toBe(true);
    expect(allowed(rules, put(s), rec(s), undefined, Date.UTC(2027, 0, 9, 9))).toBe(false);
    expect(allowed(rules, put(s), rec(s), undefined, Date.UTC(2027, 1, 11, 12))).toBe(false);
    for (const kind of ['case_review', 'rapid_fire', 'method_feedback'] as const) {
      const k = { ...s, kind };
      expect(allowed(rules, put(k), rec(k), undefined, IN_WINDOW), kind).toBe(true);
    }
  });
  it('a re-send of the identical record is accepted; any change, or a delete, is refused', () => {
    const s = realSub();
    expect(allowed(rules, put(s), rec(s), stored(s), IN_WINDOW)).toBe(true);
    const changed = { ...s, payload: { ...s.payload, what_is_wrong: 'edited' } } as Submission;
    expect(allowed(rules, put(s), rec(changed), stored(s), IN_WINDOW)).toBe(false);
    expect(allowed(rules, put(s), null, stored(s), IN_WINDOW)).toBe(false);
  });
  it('refuses a record filed under the wrong id, kind or campaign, or with a different schema', () => {
    const s = realSub();
    const other = realSub();
    expect(allowed(rules, [FIREBASE_ROOT, 'round1', 'data_issue', other.submission_id], rec(s), undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, [FIREBASE_ROOT, 'round1', 'case_review', s.submission_id], rec(s), undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, [FIREBASE_ROOT, 'round1', 'not_a_kind', s.submission_id], rec({ ...s, kind: 'not_a_kind' } as never), undefined, IN_WINDOW)).toBe(false);
    const elsewhere = { ...s, campaign_id: 'draft1' };
    expect(allowed(rules, put(elsewhere), rec(s), undefined, IN_WINDOW)).toBe(false);
    const wrongSchema = { ...s, schema: 'something-else' } as never as Submission;
    expect(allowed(rules, put(s), rec(wrongSchema), undefined, IN_WINDOW)).toBe(false);
  });
  it('refuses draft, closed and unknown campaigns, and no campaign while that is off', () => {
    for (const c of ['draft1', 'old', 'zz_unknown']) {
      const s = realSub(c);
      expect(allowed(rules, put(s), rec(s), undefined, IN_WINDOW), c).toBe(false);
    }
    const none = realSub(null);
    expect(allowed(rules, put(none), rec(none), undefined, IN_WINDOW)).toBe(false);
  });
  it('refuses malformed ids, test ids on the live node and real ids on the test node', () => {
    const s = realSub();
    const testId = { ...s, submission_id: `SUB-TEST-${s.submission_id.slice(4)}` };
    expect(allowed(rules, put(testId), rec(testId), undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, put(testId, FIREBASE_TEST_ROOT), rec(testId), undefined, IN_WINDOW)).toBe(true);
    expect(allowed(rules, put(s, FIREBASE_TEST_ROOT), rec(s), undefined, IN_WINDOW)).toBe(false);
    const bad = { ...s, submission_id: 'SUB-1' };
    expect(allowed(rules, put(bad), rec(bad), undefined, IN_WINDOW)).toBe(false);
  });
  it('the test node takes SUB-TEST- ids for draft and active campaigns at any time, never closed ones', () => {
    const t = (c: string) => {
      const s = realSub(c);
      return { ...s, submission_id: `SUB-TEST-${s.submission_id.slice(4)}` };
    };
    const [draft, live, old] = [t('draft1'), t('round1'), t('old')];
    expect(allowed(rules, put(draft, FIREBASE_TEST_ROOT), rec(draft), undefined, 0)).toBe(true);
    expect(allowed(rules, put(live, FIREBASE_TEST_ROOT), rec(live), undefined, Date.UTC(2030, 0, 1))).toBe(true);
    expect(allowed(rules, put(old, FIREBASE_TEST_ROOT), rec(old), undefined, IN_WINDOW)).toBe(false);
  });
  it('validates the stored shape: a string body under the cap, a server timestamp, nothing else', () => {
    const s = realSub();
    const r = firebaseRecord(s) as unknown as Record<string, Json>;
    expect(allowed(rules, put(s), { ...r, extra: 1 }, undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, put(s), { body: r.body }, undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, put(s), { ...r, received_at: 12345 }, undefined, IN_WINDOW)).toBe(false);
    expect(allowed(rules, put(s), { ...r, body: JSON.parse(r.body as string) }, undefined, IN_WINDOW)).toBe(false);
    const small = buildFirebaseRules([active()], { ...DEFAULT_INTAKE_CONFIG, max_body_chars: 1000 });
    const big = { ...s, payload: { ...s.payload, what_is_wrong: 'x'.repeat(1200) } } as Submission;
    expect(allowed(small, put(big), rec(big), undefined, IN_WINDOW)).toBe(false);
    expect(allowed(small, put(s), rec(s), undefined, IN_WINDOW)).toBe(true);
  });
  it('refuses a priority on a record', () => {
    const s = realSub();
    expect(allowed(rules, put(s), { ...(rec(s) as Record<string, Json>), '.priority': 5 }, undefined, IN_WINDOW)).toBe(false);
  });
  it('a write to <id>/received_at alone keeps the stored body and is accepted while open (documented: received_at = latest write)', () => {
    // a child-path write is evaluated at $id against the merged node: the stored body plus the new time
    const s = realSub();
    const merged = { body: JSON.stringify(s), received_at: { '.sv': 'timestamp' } } as Json;
    expect(allowed(rules, put(s), merged, stored(s), IN_WINDOW)).toBe(true);
    expect(allowed(rules, put(s), merged, stored(s), Date.UTC(2027, 2, 1))).toBe(false);
  });
  it('accepts no-campaign reports of the listed kinds only when switched on', () => {
    const cfg: FirebaseIntakeConfig = { ...DEFAULT_INTAKE_CONFIG, accept_no_campaign: true };
    const on = buildFirebaseRules([active()], cfg);
    const issue = realSub(null, 'data_issue');
    expect(allowed(on, put(issue), rec(issue), undefined, IN_WINDOW)).toBe(true);
    const review = realSub(null, 'case_review');
    expect(allowed(on, put(review), rec(review), undefined, IN_WINDOW)).toBe(false);
    // a campaign submission cannot be filed under _none
    const s = realSub();
    expect(allowed(on, [FIREBASE_ROOT, NO_CAMPAIGN_KEY, 'data_issue', s.submission_id], rec(s), undefined, IN_WINDOW)).toBe(false);
  });
  it('with nothing open the live node is closed outright', () => {
    const r = buildFirebaseRules([{ campaign_id: 'draft1', status: 'draft', opens: null, closes: null }]);
    expect(((r.rules.review.$campaign.$kind.$id as Record<string, unknown>)['.write'])).toBe(false);
  });
});

describe('the committed rules', () => {
  it('are what the campaigns and config/review/firebase.yml generate (else run build-firebase-rules.mjs and re-publish)', () => {
    expect(readFileSync(RULES_PATH, 'utf8').replace(/\r\n/g, '\n')).toBe(rulesText());
    expect(RULES_PATH).toBe(join(HERE, '..', '..', '..', 'docs', 'review_intake', 'database.rules.json'));
  });
  it('render as stable JSON', () => {
    const r = buildFirebaseRules([active()]);
    expect(renderFirebaseRules(r)).toBe(`${JSON.stringify(r, null, 2)}\n`);
    expect(JSON.parse(renderFirebaseRules(r))).toEqual(r);
  });
});

describe('reading an export back', () => {
  const s = realSub();
  const t = { ...realSub(), submission_id: `SUB-TEST-${realSub().submission_id.slice(4)}` };
  const tree = {
    review: {
      round1: {
        data_issue: {
          [s.submission_id]: { body: JSON.stringify(s), received_at: IN_WINDOW },
          'SUB-misfiled': { body: JSON.stringify(s), received_at: IN_WINDOW },
          'SUB-broken': { body: '{not json', received_at: IN_WINDOW },
        },
      },
    },
    review_test: { round1: { data_issue: { [t.submission_id]: { body: JSON.stringify(t), received_at: 1 } } } },
  };
  it('reads the whole database, leaving the test node out unless asked', () => {
    const rs = recordsFromExport(tree);
    expect(rs.map((r) => r.id).sort()).toEqual([s.submission_id, 'SUB-broken', 'SUB-misfiled'].sort());
    expect(recordsFromExport(tree, { includeTest: true }).filter((r) => r.root === FIREBASE_TEST_ROOT)).toHaveLength(1);
    const good = rs.find((r) => r.id === s.submission_id);
    expect(good?.problems).toEqual([]);
    expect(good?.submission).toEqual(s);
    expect(good?.received_at).toBe(IN_WINDOW);
    expect(rs.find((r) => r.id === 'SUB-misfiled')?.problems.join()).toMatch(/submission_id/);
    expect(rs.find((r) => r.id === 'SUB-broken')?.problems).toEqual(['the body is not JSON']);
  });
  it('reads an export of the review node alone, and tolerates junk', () => {
    expect(recordsFromExport(tree.review).map((r) => r.root)).toEqual([FIREBASE_ROOT, FIREBASE_ROOT, FIREBASE_ROOT]);
    expect(recordsFromExport(null)).toEqual([]);
    expect(recordsFromExport({ review: { round1: 'x' } })).toEqual([]);
    expect(recordsFromExport({ review: { round1: { data_issue: { a: 5 } } } })[0].problems).toEqual(['no body']);
  });
});
