#!/usr/bin/env node
// Send ONE clearly synthetic submission to the review intake (docs/QC_FIREBASE.md and docs/QC_POWER_AUTOMATE.md,
// "Test it"), the way the browser does (review/sink.ts: simple text/plain by default, application/json with --format
// json, a PUT to a Firebase Realtime Database with --format firebase), and print what came back: the HTTP status,
// the response body and whether an Access-Control-Allow-Origin header was returned (without it a browser cannot read
// the reply and reports the send as unconfirmed).
//
//   node scripts/review/send-test-submission.mjs [--endpoint <url>] [--format simple|json|firebase] [--campaign <id>]
//        [--origin <origin>] [--kind <kind>] [--twice] [--check-rules] [--dry-run]
//
// --endpoint   the intake URL (for firebase, the database URL). Omit it to read VITE_REVIEW_ENDPOINT, and --format
//              to read VITE_REVIEW_HTTP_FORMAT, from the environment (node --env-file=.env.production.local ...).
//              A signed URL is never printed in full: the sig= value is masked everywhere.
// --campaign   default: the first campaign in public/data/review/manifest.json.
// --origin     sent as the Origin header, as a browser on the published site would (default https://lrcarey222.github.io).
// --twice      send the same submission twice (the second is a re-send: expect success again and the record unchanged).
// --check-rules  firebase only: after the send, check the database's rules refuse what they must: a changed body
//              under the same id, the test id on the live node, an unknown campaign, and any read.
// --dry-run    print the masked endpoint and the submission, send nothing.
//
// The submission is synthetic and easy to find: submission_id 'SUB-TEST-<uuid>', reviewer code R-TEST, no name,
// top-level "synthetic": true and free text starting '[synthetic]'. The flow files SUB-TEST- ids under _test/;
// Firebase keeps them under review_test/, apart from real submissions.
// IO only here; nothing is written to disk and no payload is logged beyond the one printed with --dry-run.

import { randomUUID } from 'node:crypto';
import { existsSync, readFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

import { FIREBASE_ROOT, FIREBASE_TEST_ROOT, firebaseRecord, firebaseRecordPath, firebaseRecordUrl, isDatabaseUrl } from '../../src/review/firebaseIntake.ts';
import { SUBMISSION_KINDS, validateSubmission } from '../../src/review/manifest.ts';

const HERE = dirname(fileURLToPath(import.meta.url));
export const DEFAULT_ORIGIN = 'https://lrcarey222.github.io';
export const TEST_ID_PREFIX = 'SUB-TEST-';
export const TEST_REVIEWER = 'R-TEST';
const CONTENT_TYPE = { simple: 'text/plain;charset=UTF-8', json: 'application/json', firebase: 'application/json' };
const FORMATS = ['simple', 'json', 'firebase'];
const MAX_BODY_PRINT = 2000;

const USAGE =
  'usage: node scripts/review/send-test-submission.mjs [--endpoint <url>] [--format simple|json|firebase] [--campaign <id>] [--origin <origin>] [--kind <kind>] [--twice] [--check-rules] [--dry-run]\n' +
  '       (without --endpoint / --format, VITE_REVIEW_ENDPOINT / VITE_REVIEW_HTTP_FORMAT are read from the environment)';

/** Hide the signature of a signed URL: every sig= value (and any other value of a key named like a secret). */
export function maskSecrets(text) {
  return String(text ?? '').replace(/([?&](?:sig|signature|code|key|token|sv-sig|auth|access_token)=)[^&#\s"'<>]*/gi, '$1***');
}

/** The endpoint as it may be shown: scheme, host and path, with the query's secret values masked. */
export function maskEndpoint(url) {
  return maskSecrets(url);
}

/** Parse argv (after the script) into options; throws with the usage on a malformed command line. */
export function parseArgs(argv, env = {}) {
  const o = { endpoint: null, format: null, campaign: null, origin: DEFAULT_ORIGIN, kind: 'data_issue', twice: false, checkRules: false, dryRun: false };
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i];
    const value = () => {
      const v = argv[i + 1];
      if (v === undefined || v.startsWith('--')) throw new Error(`${a} needs a value\n${USAGE}`);
      i++;
      return v;
    };
    switch (a) {
      case '--endpoint':
        o.endpoint = value();
        break;
      case '--format':
        o.format = value();
        if (!FORMATS.includes(o.format)) throw new Error(`--format is simple, json or firebase, not ${o.format}\n${USAGE}`);
        break;
      case '--campaign':
        o.campaign = value();
        break;
      case '--origin':
        o.origin = value();
        break;
      case '--kind':
        o.kind = value();
        if (!SUBMISSION_KINDS.includes(o.kind)) throw new Error(`--kind is one of ${SUBMISSION_KINDS.join(', ')}\n${USAGE}`);
        if (o.kind !== 'data_issue' && o.kind !== 'break_model') throw new Error(`--kind: only data_issue or break_model test submissions are built\n${USAGE}`);
        break;
      case '--twice':
        o.twice = true;
        break;
      case '--check-rules':
        o.checkRules = true;
        break;
      case '--dry-run':
        o.dryRun = true;
        break;
      case '--help':
      case '-h':
        throw new Error(USAGE);
      default:
        throw new Error(`unknown argument ${maskSecrets(a)}\n${USAGE}`);
    }
  }
  if (!o.endpoint && typeof env.VITE_REVIEW_ENDPOINT === 'string' && env.VITE_REVIEW_ENDPOINT) o.endpoint = env.VITE_REVIEW_ENDPOINT;
  if (!o.format) o.format = FORMATS.includes(env.VITE_REVIEW_HTTP_FORMAT) ? env.VITE_REVIEW_HTTP_FORMAT : 'simple';
  if (!o.endpoint) throw new Error(`no endpoint: pass --endpoint <url> or set VITE_REVIEW_ENDPOINT\n${USAGE}`);
  if (o.format === 'firebase') {
    if (!isDatabaseUrl(o.endpoint))
      throw new Error(`for --format firebase the endpoint is the bare database URL, https://<name>.firebaseio.com or https://<name>.<region>.firebasedatabase.app (got ${maskEndpoint(o.endpoint)})`);
  } else if (!/^https:\/\//.test(o.endpoint) && !/^http:\/\/(localhost|127\.0\.0\.1)(:\d+)?\//.test(o.endpoint))
    throw new Error(`the endpoint must be an https:// URL (got ${maskEndpoint(o.endpoint)})`);
  if (o.checkRules && o.format !== 'firebase') throw new Error(`--check-rules is for --format firebase only\n${USAGE}`);
  return o;
}

/** The campaign of the built review data (first in the manifest), or null when the manifest is absent. */
export function defaultCampaign(manifestPath = join(HERE, '..', '..', 'public', 'data', 'review', 'manifest.json')) {
  if (!existsSync(manifestPath)) return null;
  try {
    const m = JSON.parse(readFileSync(manifestPath, 'utf8'));
    const c = Array.isArray(m?.campaigns) ? m.campaigns.find((x) => x && typeof x.campaign_id === 'string') : null;
    return c ? c.campaign_id : null;
  } catch {
    return null;
  }
}

/** One synthetic submission, valid for the app's validator and the intake schema. */
export function buildTestSubmission({ campaign, kind = 'data_issue', now = new Date().toISOString(), uuid = randomUUID } = {}) {
  return {
    submission_id: `${TEST_ID_PREFIX}${uuid()}`,
    schema: 'aib-review-submission',
    schema_version: 1,
    campaign_id: campaign ?? null,
    kind,
    synthetic: true,
    reviewer: { reviewer_id: TEST_REVIEWER, name: null, anonymous: true, profile_digest: '0'.repeat(64), expertise: { sectors: [], countries: [], stages: [], methods: [], confidence: {} } },
    created_at: now,
    submitted_at: now,
    app_commit: 'send-test-submission',
    data_release: null,
    page_context: {
      url: '/review',
      route: '/review',
      view: 'send-test-submission',
      country: null,
      tech: null,
      stage: null,
      node: null,
      layer: null,
      pair: null,
      sid: null,
      scenario: null,
      displayed_result: null,
      metric_ids: [],
      data_release: null,
      bundle_stamps: {},
      app_commit: 'send-test-submission',
      captured_at: now,
    },
    payload: {
      metric: null,
      what_is_wrong: '[synthetic] Test submission from send-test-submission.mjs. Not a review: delete it.',
      corrected_value: null,
      citation: null,
      severity: 'cosmetic',
      ...(kind === 'break_model' ? { break_type: 'surprising' } : {}),
    },
  };
}

/** The fetch options the browser's sink would use for this format (plus the Origin header a browser adds). */
export function requestInit(sub, format, origin) {
  return {
    method: format === 'firebase' ? 'PUT' : 'POST',
    headers: { 'Content-Type': CONTENT_TYPE[format] ?? CONTENT_TYPE.simple, ...(origin ? { Origin: origin } : {}) },
    body: format === 'firebase' ? JSON.stringify(firebaseRecord(sub)) : JSON.stringify(sub),
    redirect: 'manual',
  };
}

/** Where the test submission goes: the endpoint, or for firebase the record under the TEST node (never the live one). */
export function targetUrl(o, sub) {
  return o.format === 'firebase' ? firebaseRecordUrl(o.endpoint, sub, FIREBASE_TEST_ROOT) : o.endpoint;
}

/**
 * The refusals --check-rules expects of the Firebase rules, each a request that must NOT succeed:
 * a changed body under the same test id, the test id on the live node, an unknown campaign, and reads.
 */
export function ruleProbes(o, sub) {
  const changed = { ...sub, payload: { ...sub.payload, what_is_wrong: `${sub.payload.what_is_wrong} (changed)` } };
  const foreign = { ...sub, campaign_id: 'zz_not_a_campaign' };
  const base = o.endpoint.replace(/\/+$/, '');
  const read = { method: 'GET', headers: o.origin ? { Origin: o.origin } : {}, redirect: 'manual' };
  return [
    { label: 'a changed body under the same id is refused (nothing can be overwritten)', url: firebaseRecordUrl(o.endpoint, sub, FIREBASE_TEST_ROOT), init: requestInit(changed, 'firebase', o.origin) },
    { label: 'a SUB-TEST- id on the live node is refused', url: firebaseRecordUrl(o.endpoint, sub, FIREBASE_ROOT), init: requestInit(sub, 'firebase', o.origin) },
    { label: 'an unknown campaign is refused', url: firebaseRecordUrl(o.endpoint, foreign, FIREBASE_TEST_ROOT), init: requestInit(foreign, 'firebase', o.origin) },
    { label: 'reading the record back is refused', url: `${base}/${firebaseRecordPath(sub, FIREBASE_TEST_ROOT)}.json`, init: read },
    { label: 'reading the whole database is refused', url: `${base}/.json?shallow=true`, init: read },
  ];
}

/** Send it and report. Returns the exit code: 0 on a 2xx with a matching Access-Control-Allow-Origin, 1 otherwise. */
export async function run(argv, { env = process.env, fetcher = globalThis.fetch, log = console, now, uuid } = {}) {
  let o;
  try {
    o = parseArgs(argv, env);
  } catch (e) {
    log.error(maskSecrets(e instanceof Error ? e.message : String(e)));
    return 2;
  }
  const campaign = o.campaign ?? defaultCampaign();
  if (!campaign) log.warn('no --campaign and no built review manifest: campaign_id is null, which the flow refuses (400)');
  const sub = buildTestSubmission({ campaign, kind: o.kind, now, uuid });
  const v = validateSubmission(sub);
  if (!v.ok) {
    log.error(`the test submission does not validate (a bug in this script): ${v.errors.join('; ')}`);
    return 2;
  }
  log.log(`endpoint: ${maskEndpoint(targetUrl(o, sub))}`);
  log.log(`format:   ${o.format} (Content-Type ${CONTENT_TYPE[o.format]})`);
  log.log(`origin:   ${o.origin}`);
  log.log(`sending:  ${sub.submission_id} (${sub.kind}, campaign ${String(sub.campaign_id)}, ${JSON.stringify(sub).length} characters)`);
  if (o.dryRun) {
    log.log(JSON.stringify(sub, null, 2));
    log.log('dry run: nothing sent');
    return 0;
  }
  let all = true;
  for (let attempt = 1; attempt <= (o.twice ? 2 : 1); attempt++) {
    if (o.twice) log.log(`-- send ${attempt} of 2 (the same submission_id${attempt === 2 ? ': a re-send, expect success again and the record unchanged' : ''})`);
    all = (await sendOnce(o, sub, fetcher, log)) && all;
  }
  if (o.checkRules) {
    log.log('-- checking the rules refuse what they must');
    for (const probe of ruleProbes(o, sub)) all = (await probeRefused(probe, fetcher, log)) && all;
  }
  log.log(
    o.format === 'firebase'
      ? `delete the test record ${FIREBASE_TEST_ROOT}/${sub.campaign_id ?? '_none'}/${sub.kind}/${sub.submission_id} in the Firebase console when done`
      : `delete the test file ${sub.submission_id}.json from the library's _test folder when done`,
  );
  return all ? 0 : 1;
}

/** One request that the rules must refuse; true when it was refused (a non-2xx answer). */
async function probeRefused(probe, fetcher, log) {
  let status;
  try {
    status = (await fetcher(probe.url, probe.init)).status;
  } catch (e) {
    log.error(maskSecrets(`  FAIL  ${probe.label}: the request failed (${e instanceof Error ? e.message : String(e)}), so the rule was not tested`));
    return false;
  }
  const refused = !(status >= 200 && status < 300);
  log.log(`  ${refused ? 'ok  ' : 'FAIL'}  ${probe.label} (HTTP ${status})`);
  return refused;
}

/** One POST and its report; true on a 2xx with a matching Access-Control-Allow-Origin. */
async function sendOnce(o, sub, fetcher, log) {
  let res;
  try {
    res = await fetcher(targetUrl(o, sub), requestInit(sub, o.format, o.origin));
  } catch (e) {
    const cause = e && typeof e === 'object' && 'cause' in e && e.cause ? `: ${e.cause.message ?? e.cause}` : '';
    log.error(maskSecrets(`the request failed (${e instanceof Error ? e.message : String(e)}${cause})`));
    return false;
  }
  let body = '';
  try {
    body = await res.text();
  } catch {
    body = '(the response body could not be read)';
  }
  const acao = res.headers?.get?.('access-control-allow-origin') ?? null;
  const ok2xx = res.status >= 200 && res.status < 300;
  const acaoOk = acao === '*' || acao === o.origin;
  log.log(`status:   ${res.status}${ok2xx ? ' (success)' : ''}`);
  log.log(`body:     ${maskSecrets(body.length > MAX_BODY_PRINT ? `${body.slice(0, MAX_BODY_PRINT)}…` : body) || '(empty)'}`);
  log.log(
    `Access-Control-Allow-Origin: ${acao === null ? 'MISSING (a browser could not read this reply; the app would report the send as unconfirmed)' : `${acao}${acaoOk ? ' (matches the origin)' : ` (does NOT match ${o.origin})`}`}`,
  );
  return ok2xx && acaoOk;
}

if (process.argv[1] && import.meta.url === pathToFileURL(resolve(process.argv[1])).href) {
  process.exitCode = await run(process.argv.slice(2));
}
