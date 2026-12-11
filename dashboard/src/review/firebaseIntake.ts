// The Firebase Realtime Database intake for reviewer submissions (docs/QC_FIREBASE.md). Pure: no IO, no SDK.
//
// - Where a submission goes: <root>/<campaign>/<kind>/<submission_id>, written over the database's REST API with one
//   PUT (sink.ts, VITE_REVIEW_HTTP_FORMAT=firebase). <root> is 'review' for real submissions and 'review_test' for the
//   SUB-TEST- ids of scripts/review/send-test-submission.mjs; a submission with no campaign goes under '_none'.
// - What is stored: { body: <the submission's JSON text, exactly as the app built it>, received_at: <server time> }.
//   The text is kept as one string so the database stores it byte for byte (it drops empty arrays and nulls and
//   rejects some key characters in structured data) and so a re-send can be compared whole.
// - The security rules (buildFirebaseRules, generated from config/review/campaigns/*.yml and config/review/firebase.yml
//   by scripts/review/build-firebase-rules.mjs into docs/review_intake/database.rules.json): nobody may read; anyone
//   may add a submission only to an open campaign, under a well-formed id and a known kind, with a body that names
//   the same id, kind and campaign and stays under the size cap; a body can never be changed and a record never
//   deleted (except by the owners in the console). A re-send of the identical body is accepted (so a send whose reply
//   was lost can be repeated, sink.ts resendPending) and moves received_at, so received_at is the time of the LATEST
//   accepted write: while a campaign is open, anyone who knows an id can refresh it (a write to <id>/received_at
//   keeps the stored body and passes), but cannot change anything else. No priority may be set.
// - Reading it back (recordsFromExport): the console's "Export JSON" (or a REST read with an admin token) into
//   submissions plus any filing problems, for scripts/review/fetch-firebase-submissions.mjs.

import { SUBMISSION_SCHEMA, type Submission, type SubmissionKind } from './model.ts';

/**
 * The submission kinds the rules accept. A copy of manifest.ts SUBMISSION_KINDS, kept here so the sink (and the review
 * case view that loads it) does not pull the whole validator module into the browser bundle; firebaseIntake.test.ts
 * checks the two lists are equal.
 */
export const SUBMISSION_KINDS: readonly SubmissionKind[] = ['case_review', 'method_feedback', 'framework_answer', 'decision_use', 'threat_review', 'data_issue', 'break_model', 'rapid_fire'];

/** The database node real submissions are written under. */
export const FIREBASE_ROOT = 'review';
/** The node the test sender's SUB-TEST- submissions are written under (never read into an export by default). */
export const FIREBASE_TEST_ROOT = 'review_test';
/** The campaign key of a submission with no campaign (campaign ids are lower-case slugs, so this cannot clash). */
export const NO_CAMPAIGN_KEY = '_none';
/** The largest body (characters of the submission's JSON text) the rules accept, unless the config says otherwise. */
export const DEFAULT_MAX_BODY_CHARS = 262144;

const UUID = '[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}';
/** A real submission id (context.ts newSubmission) and a test sender id, as regular-expression source. */
export const LIVE_ID_PATTERN = `^SUB-${UUID}$`;
export const TEST_ID_PATTERN = `^SUB-TEST-${UUID}$`;

/** One record as stored: the submission's JSON text and the server's receipt time. */
export interface FirebaseRecord {
  body: string;
  received_at: number | { '.sv': 'timestamp' };
}

/** The campaign key of a submission: its campaign id, or NO_CAMPAIGN_KEY. */
export const campaignKey = (sub: Pick<Submission, 'campaign_id'>): string => (typeof sub.campaign_id === 'string' && sub.campaign_id ? sub.campaign_id : NO_CAMPAIGN_KEY);

/** The record's path below the database root (no leading slash). */
export function firebaseRecordPath(sub: Pick<Submission, 'campaign_id' | 'kind' | 'submission_id'>, root: string = FIREBASE_ROOT): string {
  return [root, campaignKey(sub), sub.kind, sub.submission_id].map((s) => encodeURIComponent(s)).join('/');
}

/** What the PUT writes: the submission's JSON text (unchanged, so a re-send is byte-identical) and a server timestamp. */
export function firebaseRecord(sub: Submission): FirebaseRecord {
  return { body: JSON.stringify(sub), received_at: { '.sv': 'timestamp' } };
}

/**
 * Whether a database URL is usable: https on a host with no path, query or fragment (a trailing slash is allowed), or
 * http on localhost (the emulator). The URL is public by design (docs/QC_FIREBASE.md): the rules protect the data.
 */
export function isDatabaseUrl(url: unknown): url is string {
  return typeof url === 'string' && (/^https:\/\/[a-z0-9.-]+(:\d+)?\/?$/i.test(url) || /^http:\/\/(localhost|127\.0\.0\.1)(:\d+)?\/?$/i.test(url));
}

/** The REST URL a submission is PUT to (?print=silent: the database answers 204 with no body). */
export function firebaseRecordUrl(databaseUrl: string, sub: Pick<Submission, 'campaign_id' | 'kind' | 'submission_id'>, root: string = FIREBASE_ROOT): string {
  return `${databaseUrl.replace(/\/+$/, '')}/${firebaseRecordPath(sub, root)}.json?print=silent`;
}

// ---- the security rules ------------------------------------------------------------------------------------------

/** The campaign fields the rules use (config/review/campaigns/<id>.yml). */
export interface RulesCampaign {
  campaign_id: string;
  status: string;
  opens: string | null;
  closes: string | null;
}

/** config/review/firebase.yml. */
export interface FirebaseIntakeConfig {
  /** Accept submissions with no campaign (Report a problem outside a campaign), of these kinds only. */
  accept_no_campaign: boolean;
  no_campaign_kinds: string[];
  /** The largest body, in characters of the submission's JSON text. */
  max_body_chars: number;
}

export const DEFAULT_INTAKE_CONFIG: FirebaseIntakeConfig = { accept_no_campaign: false, no_campaign_kinds: ['data_issue', 'break_model'], max_body_chars: DEFAULT_MAX_BODY_CHARS };

const HOUR = 3_600_000;
const dayStartUtc = (d: string): number => {
  const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(d);
  if (!m) throw new Error(`not a YYYY-MM-DD date: ${d}`);
  return Date.UTC(Number(m[1]), Number(m[2]) - 1, Number(m[3]));
};

/**
 * When an active campaign accepts submissions, in epoch milliseconds: from the start of `opens` in the earliest time
 * zone (UTC+14) to the end of `closes` in the latest (UTC-12), so the dates hold wherever the reviewer is. A missing
 * date leaves that side open. Null for a campaign that is not active (draft or closed): it accepts nothing.
 */
export function campaignWindow(c: RulesCampaign): { from: number | null; until: number | null } | null {
  if (c.status !== 'active') return null;
  const from = c.opens ? dayStartUtc(c.opens) - 14 * HOUR : null;
  const until = c.closes ? dayStartUtc(c.closes) + 36 * HOUR : null;
  if (from !== null && until !== null && until <= from) throw new Error(`${c.campaign_id}: closes is before opens`);
  return { from, until };
}

/** Checks a config before rules are built from it; an empty list means it is usable. */
export function validateIntakeInputs(campaigns: readonly RulesCampaign[], cfg: FirebaseIntakeConfig): string[] {
  const e: string[] = [];
  const seen = new Set<string>();
  for (const c of campaigns) {
    if (!/^[a-z0-9_-]+$/.test(c.campaign_id) || c.campaign_id === NO_CAMPAIGN_KEY) e.push(`campaign_id ${JSON.stringify(c.campaign_id)}: a lower-case slug, not ${NO_CAMPAIGN_KEY}`);
    if (seen.has(c.campaign_id)) e.push(`campaign_id ${c.campaign_id}: defined twice`);
    seen.add(c.campaign_id);
    if (!['draft', 'active', 'closed'].includes(c.status)) e.push(`${c.campaign_id}: status draft, active or closed`);
    try {
      campaignWindow(c);
    } catch (err) {
      e.push(`${c.campaign_id}: ${err instanceof Error ? err.message : String(err)}`);
    }
  }
  if (typeof cfg.accept_no_campaign !== 'boolean') e.push('accept_no_campaign: true or false');
  for (const k of cfg.no_campaign_kinds ?? []) if (!(SUBMISSION_KINDS as readonly string[]).includes(k)) e.push(`no_campaign_kinds: unknown kind ${k}`);
  if (!Number.isInteger(cfg.max_body_chars) || cfg.max_body_chars < 1000 || cfg.max_body_chars > 10_000_000) e.push('max_body_chars: an integer from 1000 to 10000000');
  return e;
}

// Rule expressions. Campaign ids and kinds are validated slugs, so they are safe inside single-quoted rule strings.
const BODY = "newData.child('body').val()";
const has = (fragment: string) => `${BODY}.contains('${fragment}')`;
const KIND_RE = `/^(${SUBMISSION_KINDS.join('|')})$/`;

function campaignClause(c: RulesCampaign, test: boolean): string | null {
  const parts = [`$campaign === '${c.campaign_id}'`];
  if (!test) {
    const w = campaignWindow(c);
    if (!w) return null;
    if (w.from !== null) parts.push(`now >= ${w.from}`);
    if (w.until !== null) parts.push(`now < ${w.until}`);
  } else if (c.status === 'closed') return null;
  parts.push(has(`"campaign_id":"${c.campaign_id}"`));
  return `(${parts.join(' && ')})`;
}

function noCampaignClause(cfg: FirebaseIntakeConfig): string | null {
  if (!cfg.accept_no_campaign || !cfg.no_campaign_kinds.length) return null;
  const kinds = cfg.no_campaign_kinds.map((k) => `$kind === '${k}'`).join(' || ');
  return `($campaign === '${NO_CAMPAIGN_KEY}' && (${kinds}) && ${has('"campaign_id":null')})`;
}

/** The rules for one record node ($campaign/$kind/$id) under the live or the test root. */
function recordRules(campaigns: readonly RulesCampaign[], cfg: FirebaseIntakeConfig, test: boolean) {
  const open = [...campaigns.map((c) => campaignClause(c, test)), noCampaignClause(cfg)].filter((x): x is string => !!x);
  const write = open.length
    ? [
        `$id.matches(/${test ? TEST_ID_PATTERN : LIVE_ID_PATTERN}/)`,
        `$kind.matches(${KIND_RE})`,
        `(${open.join(' || ')})`,
        has(`"schema":"${SUBMISSION_SCHEMA}"`),
        `${BODY}.contains('"submission_id":"' + $id + '"')`,
        `${BODY}.contains('"kind":"' + $kind + '"')`,
        `(!data.exists() || data.child('body').val() === ${BODY})`,
      ].join(' && ')
    : null;
  return {
    $campaign: {
      $kind: {
        $id: {
          '.write': write ?? false,
          '.validate': "newData.hasChildren(['body', 'received_at']) && newData.getPriority() === null",
          body: { '.validate': `newData.isString() && newData.val().length <= ${cfg.max_body_chars} && newData.val().beginsWith('{')` },
          received_at: { '.validate': 'newData.isNumber() && newData.val() === now' },
          $other: { '.validate': false },
        },
      },
    },
  };
}

/**
 * The whole database's security rules. Nothing is readable; only the record nodes are writable, under the conditions
 * in the header. Draft and closed campaigns accept nothing live; the test root accepts SUB-TEST- ids for any campaign
 * that is not closed, so the intake can be tried before a round opens.
 */
export function buildFirebaseRules(campaigns: readonly RulesCampaign[], cfg: FirebaseIntakeConfig = DEFAULT_INTAKE_CONFIG) {
  const errors = validateIntakeInputs(campaigns, cfg);
  if (errors.length) throw new Error(`cannot build the Firebase rules: ${errors.join('; ')}`);
  const sorted = [...campaigns].sort((a, b) => a.campaign_id.localeCompare(b.campaign_id));
  return {
    rules: {
      '.read': false,
      '.write': false,
      [FIREBASE_ROOT]: recordRules(sorted, cfg, false),
      [FIREBASE_TEST_ROOT]: recordRules(sorted, cfg, true),
    },
  };
}

/** The rules as the text pasted into the console (and committed as docs/review_intake/database.rules.json). */
export function renderFirebaseRules(rules: ReturnType<typeof buildFirebaseRules>): string {
  return `${JSON.stringify(rules, null, 2)}\n`;
}

// ---- reading submissions back ------------------------------------------------------------------------------------

/** One stored record read back, with where it was filed. */
export interface StoredRecord {
  root: string;
  campaign: string;
  kind: string;
  id: string;
  received_at: number | null;
  /** The parsed submission, or null when the body is missing or not JSON. */
  submission: Submission | null;
  /** Filing problems: the body disagrees with its path, or cannot be read. Empty when the record is consistent. */
  problems: string[];
}

const isObj = (v: unknown): v is Record<string, unknown> => !!v && typeof v === 'object' && !Array.isArray(v);

/**
 * Every record in an export. Accepts the whole database ({review: ..., review_test: ...}) or the review node alone
 * (campaign keys at the top). The test root is left out unless includeTest.
 */
export function recordsFromExport(tree: unknown, opts: { includeTest?: boolean } = {}): StoredRecord[] {
  if (!isObj(tree)) return [];
  const roots: [string, unknown][] =
    FIREBASE_ROOT in tree || FIREBASE_TEST_ROOT in tree
      ? [[FIREBASE_ROOT, tree[FIREBASE_ROOT]], ...(opts.includeTest ? [[FIREBASE_TEST_ROOT, tree[FIREBASE_TEST_ROOT]] as [string, unknown]] : [])]
      : [[FIREBASE_ROOT, tree]];
  const out: StoredRecord[] = [];
  for (const [root, byCampaign] of roots) {
    if (!isObj(byCampaign)) continue;
    for (const campaign of Object.keys(byCampaign).sort()) {
      const byKind = byCampaign[campaign];
      if (!isObj(byKind)) continue;
      for (const kind of Object.keys(byKind).sort()) {
        const byId = byKind[kind];
        if (!isObj(byId)) continue;
        for (const id of Object.keys(byId).sort()) out.push(readRecord(root, campaign, kind, id, byId[id]));
      }
    }
  }
  return out;
}

function readRecord(root: string, campaign: string, kind: string, id: string, raw: unknown): StoredRecord {
  const problems: string[] = [];
  const rec = isObj(raw) ? raw : {};
  const received_at = typeof rec.received_at === 'number' ? rec.received_at : null;
  let submission: Submission | null = null;
  if (typeof rec.body !== 'string') problems.push('no body');
  else {
    try {
      const parsed: unknown = JSON.parse(rec.body);
      if (isObj(parsed)) submission = parsed as unknown as Submission;
      else problems.push('the body is not a JSON object');
    } catch {
      problems.push('the body is not JSON');
    }
  }
  if (submission) {
    if (submission.submission_id !== id) problems.push(`filed under ${id} but its submission_id is ${String(submission.submission_id)}`);
    if (submission.kind !== (kind as SubmissionKind)) problems.push(`filed under ${kind} but its kind is ${String(submission.kind)}`);
    if (campaignKey(submission) !== campaign) problems.push(`filed under ${campaign} but its campaign is ${String(submission.campaign_id)}`);
  }
  return { root, campaign, kind, id, received_at, submission, problems };
}
