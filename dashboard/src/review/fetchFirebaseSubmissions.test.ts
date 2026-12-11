// scripts/review/fetch-firebase-submissions.mjs: the console export (or an owner's REST read) into one file per
// submission for export-review.mjs; the private-output guard; records that disagree with where they were filed are
// held back; the access token never appears in output.

import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { afterEach, describe, expect, it } from 'vitest';
import { newSubmission } from './context.ts';
import type { ReviewerProfile } from './model.ts';
// @ts-expect-error: a plain ES module CLI without type declarations
import { parseArgs, run } from '../../scripts/review/fetch-firebase-submissions.mjs';
// @ts-expect-error: a plain ES module CLI without type declarations
import { buildTestSubmission } from '../../scripts/review/send-test-submission.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));
const DB = 'https://neis-review-default-rtdb.firebaseio.com';
const TOKEN = 'ya29-not-a-real-token-0123456789abcdef';
const profile = { reviewer_id: 'rv-0001', name: null, anonymous: true, countries: [], sectors: [], stages: [], methods: [], confidence: {} } as unknown as ReviewerProfile;
// a data_issue needs a page context: borrow the test sender's (it validates)
const pageContext = buildTestSubmission({ campaign: 'round1' }).page_context;
const sub = () => newSubmission('data_issue', { metric: null, what_is_wrong: 'x', severity: 'minor' } as never, { profile, campaign_id: 'round1', release: { data_release: null, app_commit: 'abc' }, page_context: pageContext });

const dirs: string[] = [];
const tmp = () => {
  const d = mkdtempSync(join(tmpdir(), 'aib-fb-fetch-'));
  dirs.push(d);
  return d;
};
afterEach(() => {
  while (dirs.length) rmSync(dirs.pop() as string, { recursive: true, force: true });
});
const lines = () => {
  const out: string[] = [];
  const push = (...a: unknown[]) => out.push(a.map(String).join(' '));
  return { out, log: { log: push, warn: push, error: push } };
};

describe('parseArgs', () => {
  it('needs one input and --out; --db falls back to VITE_REVIEW_ENDPOINT and must be a bare database URL', () => {
    expect(parseArgs(['--from', 'x.json', '--out', 'o'])).toMatchObject({ from: 'x.json', db: null, out: 'o', includeTest: false });
    expect(parseArgs(['--out', 'o'], { VITE_REVIEW_ENDPOINT: DB }).db).toBe(DB);
    expect(() => parseArgs(['--out', 'o'])).toThrow(/no input/);
    expect(() => parseArgs(['--from', 'x', '--db', DB, '--out', 'o'])).toThrow(/not both/);
    expect(() => parseArgs(['--from', 'x'])).toThrow(/--out is required/);
    expect(() => parseArgs(['--db', `${DB}/review`, '--out', 'o'])).toThrow(/bare database URL/);
    let msg = '';
    try {
      parseArgs([`--x?access_token=${TOKEN}`]);
    } catch (e) {
      msg = (e as Error).message;
    }
    expect(msg).not.toContain(TOKEN);
  });
});

describe('run', () => {
  it('writes one file per consistent submission and a received.csv; holds back misfiled records (exit 1)', async () => {
    const a = sub();
    const b = sub();
    // b filed under a key that is not its id: change the id's last character to one it does not already have (the id
    // is random, so a fixed replacement character matches it about one run in sixteen and nothing is misfiled)
    const misfiled = `${b.submission_id.slice(0, -1)}${b.submission_id.endsWith('0') ? '1' : '0'}`;
    const dir = tmp();
    const from = join(dir, 'export.json');
    writeFileSync(
      from,
      JSON.stringify({
        review: { round1: { data_issue: { [a.submission_id]: { body: JSON.stringify(a), received_at: 1798000000000 }, [misfiled]: { body: JSON.stringify(b), received_at: 1 } } } },
        review_test: { round1: { data_issue: { 'SUB-TEST-x': { body: '{}', received_at: 1 } } } },
      }),
    );
    const out = join(dir, 'out');
    const r = lines();
    expect(await run(['--from', from, '--out', out], { env: {}, log: r.log })).toBe(1);
    const written = JSON.parse(readFileSync(join(out, 'round1', 'data_issue', `${a.submission_id}.json`), 'utf8'));
    expect(written).toEqual(a);
    const csv = readFileSync(join(out, 'received.csv'), 'utf8').trim().split('\n');
    expect(csv[0]).toBe('root,campaign,kind,submission_id,received_at,written,problems');
    expect(csv).toHaveLength(3);
    expect(csv.find((l) => l.includes(a.submission_id))).toContain(',2026-12-23T04:26:40.000Z,yes,');
    expect(r.out.join('\n')).toMatch(/held back .*filed under/);
    expect(existsSync(join(out, 'review_test'))).toBe(false);
  });
  it('a re-run removes files whose records were deleted in the console, and leaves other files alone', async () => {
    const [a, b] = [sub(), sub()];
    const dir = tmp();
    const from = join(dir, 'export.json');
    const out = join(dir, 'out');
    const rec = (s: ReturnType<typeof sub>) => ({ body: JSON.stringify(s), received_at: 1 });
    writeFileSync(from, JSON.stringify({ review: { round1: { data_issue: { [a.submission_id]: rec(a), [b.submission_id]: rec(b) } } } }));
    expect(await run(['--from', from, '--out', out], { env: {}, log: lines().log })).toBe(0);
    const fileOf = (s: ReturnType<typeof sub>) => join(out, 'round1', 'data_issue', `${s.submission_id}.json`);
    expect(existsSync(fileOf(b))).toBe(true);
    const packet = join(out, 'round1', 'aib-review-R-12345678-20270101T000000.json');
    writeFileSync(packet, '{}');
    // b deleted in the console
    writeFileSync(from, JSON.stringify({ review: { round1: { data_issue: { [a.submission_id]: rec(a) } } } }));
    const r = lines();
    expect(await run(['--from', from, '--out', out], { env: {}, log: r.log })).toBe(0);
    expect(existsSync(fileOf(a))).toBe(true);
    expect(existsSync(fileOf(b))).toBe(false);
    expect(existsSync(packet)).toBe(true);
    expect(r.out.join('\n')).toMatch(/removed 1 file/);
    // --campaign other leaves round1 alone
    expect(await run(['--from', from, '--out', out, '--campaign', 'other'], { env: {}, log: lines().log })).toBe(0);
    expect(existsSync(fileOf(a))).toBe(true);
  });
  it('refuses an output directory inside the repository outside qc/private (exit 2)', async () => {
    const r = lines();
    expect(await run(['--from', 'x.json', '--out', join(HERE, 'not-here')], { env: {}, log: r.log })).toBe(2);
    expect(r.out.join('\n')).toMatch(/qc\/private|qc\\private/);
  });
  it('reads the review node over REST with the token from FIREBASE_ACCESS_TOKEN, never printing it', async () => {
    const a = sub();
    const out = join(tmp(), 'out');
    const calls: string[] = [];
    const fetcher = async (u: string) => {
      calls.push(u);
      return { status: 200, json: async () => ({ round1: { data_issue: { [a.submission_id]: { body: JSON.stringify(a), received_at: 1 } } } }) };
    };
    const r = lines();
    expect(await run(['--db', DB, '--out', out], { env: { FIREBASE_ACCESS_TOKEN: TOKEN }, log: r.log, fetcher })).toBe(0);
    expect(calls[0]).toBe(`${DB}/review.json?access_token=${TOKEN}`);
    expect(existsSync(join(out, 'round1', 'data_issue', `${a.submission_id}.json`))).toBe(true);
    expect(r.out.join('\n')).not.toContain(TOKEN);
    const denied = lines();
    expect(await run(['--db', DB, '--out', out], { env: { FIREBASE_ACCESS_TOKEN: TOKEN }, log: denied.log, fetcher: async () => ({ status: 401, json: async () => null }) })).toBe(2);
    expect(denied.out.join('\n')).toMatch(/HTTP 401/);
    expect(denied.out.join('\n')).not.toContain(TOKEN);
    const none = lines();
    expect(await run(['--db', DB, '--out', out], { env: {}, log: none.log, fetcher })).toBe(2);
    expect(none.out.join('\n')).toMatch(/FIREBASE_ACCESS_TOKEN/);
  });
});
