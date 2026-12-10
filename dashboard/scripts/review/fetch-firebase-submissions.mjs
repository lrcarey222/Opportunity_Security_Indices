#!/usr/bin/env node
// Turn the reviewer submissions held in the Firebase Realtime Database (docs/QC_FIREBASE.md) into one JSON file per
// submission, ready for export-review.mjs. Nobody can read the database except its owners, so the input is either
// the console's export or a read with an owner's access token:
//
//   node scripts/review/fetch-firebase-submissions.mjs --from <export.json> --out <dir> [--campaign <id>] [--include-test]
//   node scripts/review/fetch-firebase-submissions.mjs --db <database-url> --out <dir> [--campaign <id>] [--include-test]
//
// --from          the file the Firebase console's "Export JSON" saved (of the whole database or of the review node).
// --db            read the review node over REST instead, with the access token in FIREBASE_ACCESS_TOKEN (never on
//                 the command line; docs/QC_FIREBASE.md "Export" says how to get one). Without --db, VITE_REVIEW_ENDPOINT
//                 is used. The token is never printed.
// --out           where the files go: outside any git work tree, or under the repository's git-ignored qc/private/
//                 (the same guard as export-review.mjs). Written as <out>/<campaign>/<kind>/<submission_id>.json, plus
//                 <out>/received.csv (where each record was filed, when it arrived, and any filing problem).
// --campaign      only this campaign ('_none' for submissions with no campaign).
// --include-test  also the test sender's records (review_test/); they are synthetic and never belong in an export.
//
// Re-running into the same --out replaces what an earlier run split out: a <campaign>/<kind>/SUB-*.json file (under the
// campaigns this run covers: --campaign, or every campaign) that is not in the current export is deleted, so records
// deleted in the console (junk, dry runs) leave the folder too. Other files there (packets, notes) are never touched.
//
// A record whose body cannot be read or disagrees with where it was filed, or that fails the app's validator, is
// listed in received.csv and NOT written, with a warning. Then: node scripts/review/export-review.mjs --submissions <out> --out <dir>.
// IO only here; the record logic is src/review/firebaseIntake.ts.

import { existsSync, mkdirSync, readdirSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

import { FIREBASE_ROOT, isDatabaseUrl, recordsFromExport } from '../../src/review/firebaseIntake.ts';
import { SUBMISSION_KINDS, validateSubmission } from '../../src/review/manifest.ts';
import { checkOutputDir } from './export-review.mjs';

const USAGE =
  'usage: node scripts/review/fetch-firebase-submissions.mjs (--from <export.json> | --db <database-url>) --out <dir> [--campaign <id>] [--include-test]\n' +
  '       (--db reads the access token from FIREBASE_ACCESS_TOKEN; without --from or --db, VITE_REVIEW_ENDPOINT is the database)';

/** Parse argv (after the script) into options; throws with the usage on a malformed command line. */
export function parseArgs(argv, env = {}) {
  const o = { from: null, db: null, out: null, campaign: null, includeTest: false };
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i];
    const value = () => {
      const v = argv[i + 1];
      if (v === undefined || v.startsWith('--')) throw new Error(`${a} needs a value\n${USAGE}`);
      i++;
      return v;
    };
    switch (a) {
      case '--from':
        o.from = value();
        break;
      case '--db':
        o.db = value();
        break;
      case '--out':
        o.out = value();
        break;
      case '--campaign':
        o.campaign = value();
        break;
      case '--include-test':
        o.includeTest = true;
        break;
      case '--help':
      case '-h':
        throw new Error(USAGE);
      default:
        throw new Error(`unknown argument ${a.replace(/(access_token|auth)=\S*/gi, '$1=***')}\n${USAGE}`);
    }
  }
  if (o.from && o.db) throw new Error(`give --from or --db, not both\n${USAGE}`);
  if (!o.from && !o.db && typeof env.VITE_REVIEW_ENDPOINT === 'string' && env.VITE_REVIEW_ENDPOINT) o.db = env.VITE_REVIEW_ENDPOINT;
  if (!o.from && !o.db) throw new Error(`no input: pass --from <export.json> or --db <database-url>\n${USAGE}`);
  if (o.db && !isDatabaseUrl(o.db)) throw new Error('--db must be the bare database URL (https://<name>.firebaseio.com or https://<name>.<region>.firebasedatabase.app)');
  if (!o.out) throw new Error(`--out is required\n${USAGE}`);
  return o;
}

const csvCell = (v) => {
  const s = v === null || v === undefined ? '' : String(v);
  return /[",\n\r]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
};

const SPLIT_FILE = /^SUB-[A-Za-z0-9-]+\.json$/;
const isDir = (p) => existsSync(p) && statSync(p).isDirectory();

/**
 * Files an earlier run split out that this run did not write: <base>/<campaign>/<kind>/SUB-*.json, for the given
 * campaign (or every campaign folder) under the live base and, with includeTest, the test base.
 */
export function staleSplitFiles(out, { campaign = null, includeTest = false, keep = new Set() } = {}) {
  const bases = [out, ...(includeTest ? [join(out, 'review_test')] : [])];
  const stale = [];
  for (const base of bases) {
    if (!isDir(base)) continue;
    const campaigns = campaign ? [campaign] : readdirSync(base).filter((c) => c !== 'review_test' && isDir(join(base, c)));
    for (const c of campaigns) {
      for (const kind of SUBMISSION_KINDS) {
        const dir = join(base, c, kind);
        if (!isDir(dir)) continue;
        for (const f of readdirSync(dir)) {
          const file = join(dir, f);
          if (SPLIT_FILE.test(f) && !keep.has(file)) stale.push(file);
        }
      }
    }
  }
  return stale.sort();
}

/** The export tree: read from the console file, or over REST with the owner's token (review node only). */
async function loadTree(o, env, fetcher) {
  if (o.from) return JSON.parse(readFileSync(resolve(o.from), 'utf8').replace(/^﻿/, ''));
  const token = env.FIREBASE_ACCESS_TOKEN;
  if (!token) throw new Error('--db needs an owner access token in FIREBASE_ACCESS_TOKEN (docs/QC_FIREBASE.md, "Export")');
  const url = `${o.db.replace(/\/+$/, '')}/${FIREBASE_ROOT}.json?access_token=${encodeURIComponent(token)}`;
  let res;
  try {
    res = await fetcher(url, { method: 'GET', redirect: 'manual' });
  } catch (e) {
    throw new Error(`the database could not be reached (${e instanceof Error ? e.message : String(e)})`);
  }
  if (res.status !== 200) throw new Error(`the database refused the read (HTTP ${res.status}): the token is missing the database scope, expired, or not an owner's`);
  const tree = await res.json();
  return tree === null ? {} : { [FIREBASE_ROOT]: tree };
}

/** Read, check and write. Returns the exit code: 0 done, 1 records were held back, 2 usage or input error. */
export async function run(argv, { env = process.env, fetcher = globalThis.fetch, log = console } = {}) {
  let o;
  try {
    o = parseArgs(argv, env);
  } catch (e) {
    log.error(e instanceof Error ? e.message : String(e));
    return 2;
  }
  const guard = checkOutputDir(o.out);
  if (!guard.ok) {
    log.error(guard.reason);
    return 2;
  }
  let tree;
  try {
    tree = await loadTree(o, env, fetcher);
  } catch (e) {
    log.error(e instanceof Error ? e.message : String(e));
    return 2;
  }
  if (o.db && o.includeTest) log.warn('--include-test has no effect with --db: only the review node is read');
  const records = recordsFromExport(tree, { includeTest: o.includeTest }).filter((r) => !o.campaign || r.campaign === o.campaign);
  const out = resolve(o.out);
  mkdirSync(out, { recursive: true });
  const rows = [['root', 'campaign', 'kind', 'submission_id', 'received_at', 'written', 'problems'].join(',')];
  let written = 0;
  let held = 0;
  const kept = new Set();
  for (const r of records) {
    const problems = [...r.problems];
    if (r.submission && !problems.length) {
      const v = validateSubmission(r.submission);
      if (!v.ok) problems.push(...v.errors.slice(0, 5));
    }
    const ok = !!r.submission && problems.length === 0;
    if (ok) {
      const file = join(out, ...(r.root === FIREBASE_ROOT ? [] : [r.root]), r.campaign, r.kind, `${r.id}.json`);
      mkdirSync(dirname(file), { recursive: true });
      writeFileSync(file, `${JSON.stringify(r.submission, null, 2)}\n`);
      kept.add(file);
      written++;
    } else {
      held++;
      log.warn(`held back ${r.root}/${r.campaign}/${r.kind}/${r.id}: ${problems.join('; ')}`);
    }
    const at = r.received_at === null ? '' : new Date(r.received_at).toISOString();
    rows.push([r.root, r.campaign, r.kind, r.id, at, ok ? 'yes' : 'no', problems.join('; ')].map(csvCell).join(','));
  }
  const stale = staleSplitFiles(out, { campaign: o.campaign, includeTest: o.includeTest, keep: kept });
  for (const f of stale) rmSync(f);
  if (stale.length) log.log(`removed ${stale.length} file(s) from an earlier run whose records are no longer in the database`);
  writeFileSync(join(out, 'received.csv'), `${rows.join('\n')}\n`);
  log.log(`${records.length} record(s) read, ${written} written to ${out}${held ? `, ${held} held back (see received.csv)` : ''}`);
  if (written) log.log(`next: node scripts/review/export-review.mjs --submissions ${out} --out <dir>`);
  return held ? 1 : 0;
}

if (process.argv[1] && import.meta.url === pathToFileURL(resolve(process.argv[1])).href) {
  process.exitCode = await run(process.argv.slice(2));
}
