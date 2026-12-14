// The server intake's contract (docs/review_intake/submission_schema.json, used by the Power Automate flow in
// docs/QC_POWER_AUTOMATE.md) stays in step with the app: the envelope's schema name and version, the kinds, the
// required fields, the submission_id pattern newSubmission generates (and the test sender's SUB-TEST- ids), and the
// flow's body-size limit with ample headroom over the largest demo submission.

import { readFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import { newSubmission } from './context.ts';
import { DEFAULT_MAX_BODY_CHARS, LIVE_ID_PATTERN, TEST_ID_PATTERN } from './firebaseIntake.ts';
import { SUBMISSION_KINDS } from './manifest.ts';
// @ts-expect-error: a plain ES module CLI without type declarations
import { loadIntakeInputs } from '../../scripts/review/build-firebase-rules.mjs';
import { SUBMISSION_SCHEMA, SUBMISSION_SCHEMA_VERSION, type ReviewerProfile } from './model.ts';
// @ts-expect-error: a plain ES module CLI without type declarations
import { buildTestSubmission } from '../../scripts/review/send-test-submission.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));
const REPO = join(HERE, '..', '..', '..');
const schema = JSON.parse(readFileSync(join(REPO, 'docs', 'review_intake', 'submission_schema.json'), 'utf8'));
const guide = readFileSync(join(REPO, 'docs', 'QC_POWER_AUTOMATE.md'), 'utf8');

/** The flow's body-size guard (characters), as docs/QC_POWER_AUTOMATE.md sets it. */
const MAX_BODY_CHARS = 262144;

type Schema = { type?: string | string[]; enum?: unknown[]; pattern?: string; maxLength?: number; required?: string[]; properties?: Record<string, Schema> };
const typeOf = (v: unknown) => (v === null ? 'null' : Array.isArray(v) ? 'array' : Number.isInteger(v) ? 'integer' : typeof v);
/** The JSON-schema keywords the intake schema uses (type, enum, pattern, maxLength, required, properties). */
function check(v: unknown, s: Schema, at = '$'): string[] {
  const e: string[] = [];
  const types = s.type === undefined ? null : Array.isArray(s.type) ? s.type : [s.type];
  const t = typeOf(v);
  if (types && !types.includes(t) && !(t === 'integer' && types.includes('number'))) return [`${at}: ${t} is not ${types.join('|')}`];
  if (s.enum && !s.enum.includes(v)) e.push(`${at}: not in enum`);
  if (typeof v === 'string' && s.pattern && !new RegExp(s.pattern).test(v)) e.push(`${at}: does not match ${s.pattern}`);
  if (typeof v === 'string' && s.maxLength !== undefined && v.length > s.maxLength) e.push(`${at}: longer than ${s.maxLength}`);
  if (t === 'object') {
    const o = v as Record<string, unknown>;
    for (const k of s.required ?? []) if (!(k in o)) e.push(`${at}.${k}: required`);
    for (const [k, sub] of Object.entries(s.properties ?? {})) if (k in o) e.push(...check(o[k], sub, `${at}.${k}`));
  }
  return e;
}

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

const realSub = () =>
  newSubmission('data_issue', { metric: null, what_is_wrong: 'x', severity: 'minor' }, { profile, campaign_id: 'aib_qc_2027_round1', release: { data_release: null, app_commit: 'abc' } });

describe('docs/review_intake/submission_schema.json', () => {
  it('names the app’s schema, version and kinds, and requires the envelope fields', () => {
    expect(schema.properties.schema.enum).toEqual([SUBMISSION_SCHEMA]);
    expect(schema.properties.schema_version.enum).toEqual([SUBMISSION_SCHEMA_VERSION]);
    expect([...schema.properties.kind.enum].sort()).toEqual([...SUBMISSION_KINDS].sort());
    expect([...schema.required].sort()).toEqual(['campaign_id', 'created_at', 'kind', 'payload', 'reviewer', 'schema', 'schema_version', 'submission_id']);
    // every required field is one newSubmission actually writes
    const s = realSub() as unknown as Record<string, unknown>;
    for (const k of schema.required) expect(k in s).toBe(true);
  });
  it('accepts what the app generates (crypto.randomUUID ids) and the test sender’s SUB-TEST- submissions', () => {
    for (let i = 0; i < 20; i++) expect(check(realSub(), schema)).toEqual([]);
    expect(check(buildTestSubmission({ campaign: 'c1' }), schema)).toEqual([]);
  });
  it('refuses a wrong envelope, an unknown kind and ids that are not SUB-<uuid> (no path characters reach a file name)', () => {
    const ok = realSub();
    expect(check({ ...ok, schema: 'x' }, schema)).not.toEqual([]);
    expect(check({ ...ok, schema_version: 2 }, schema)).not.toEqual([]);
    expect(check({ ...ok, kind: 'other' }, schema)).not.toEqual([]);
    const { payload: _p, ...noPayload } = ok;
    expect(check(noPayload, schema)).not.toEqual([]);
    for (const id of ['SUB-DEMO-01234567-89ab-cdef-0123-456789abcdef', 'SUB-../../x', 'SUB-01234567-89AB-CDEF-0123-456789ABCDEF', 'x', `SUB-${'0'.repeat(36)}`])
      expect(check({ ...ok, submission_id: id }, schema), id).not.toEqual([]);
  });
});

describe('the flow’s body-size limit', () => {
  it('is the one the guide states, with ample headroom over the largest demo submission', () => {
    expect(guide).toContain(String(MAX_BODY_CHARS));
    const demo = JSON.parse(readFileSync(join(HERE, '..', '..', 'public', 'data', 'review', 'fixtures', 'demo_submissions.json'), 'utf8'));
    const largest = Math.max(...(demo.submissions as unknown[]).map((s) => JSON.stringify(s).length));
    expect(largest).toBeGreaterThan(0);
    expect(largest * 10).toBeLessThan(MAX_BODY_CHARS);
  });
  it('is the Firebase rules’ cap too, and the rules’ id patterns are the schema’s two forms', () => {
    const { cfg } = loadIntakeInputs();
    expect(cfg.max_body_chars).toBe(MAX_BODY_CHARS);
    expect(DEFAULT_MAX_BODY_CHARS).toBe(MAX_BODY_CHARS);
    const schemaRe = new RegExp(schema.properties.submission_id.pattern);
    const live = new RegExp(LIVE_ID_PATTERN);
    const test = new RegExp(TEST_ID_PATTERN);
    for (let i = 0; i < 5; i++) {
      const id = realSub().submission_id;
      expect([schemaRe.test(id), live.test(id), test.test(id)]).toEqual([true, true, false]);
      const t = buildTestSubmission({ campaign: 'c1' }).submission_id;
      expect([schemaRe.test(t), live.test(t), test.test(t)]).toEqual([true, false, true]);
    }
  });
});
