#!/usr/bin/env node
// Generate the Firebase Realtime Database security rules for the review intake (docs/QC_FIREBASE.md) from the
// campaigns (config/review/campaigns/*.yml: status, opens, closes) and config/review/firebase.yml, into
// docs/review_intake/database.rules.json. Paste that file into the Firebase console (Realtime Database -> Rules ->
// Publish) after any change. The rule logic is src/review/firebaseIntake.ts (pure); IO only here.
//
//   node scripts/review/build-firebase-rules.mjs [--check]
//
// --check   write nothing; exit 1 if the committed rules differ from what the configs generate.

import { existsSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { parse } from 'yaml';

import { DEFAULT_INTAKE_CONFIG, buildFirebaseRules, campaignWindow, renderFirebaseRules } from '../../src/review/firebaseIntake.ts';

const HERE = dirname(fileURLToPath(import.meta.url));
export const REPO = resolve(HERE, '..', '..', '..');
export const RULES_PATH = join(REPO, 'docs', 'review_intake', 'database.rules.json');

/** The campaigns and the intake config as the rules need them. */
export function loadIntakeInputs(repo = REPO) {
  const dir = join(repo, 'config', 'review', 'campaigns');
  const campaigns = readdirSync(dir)
    .filter((f) => /\.ya?ml$/.test(f))
    .sort()
    .map((f) => {
      const c = parse(readFileSync(join(dir, f), 'utf8')) ?? {};
      const date = (v) => (v instanceof Date ? v.toISOString().slice(0, 10) : v == null ? null : String(v));
      return { campaign_id: String(c.campaign_id), status: String(c.status), opens: date(c.opens), closes: date(c.closes) };
    });
  const cfgPath = join(repo, 'config', 'review', 'firebase.yml');
  const raw = existsSync(cfgPath) ? (parse(readFileSync(cfgPath, 'utf8')) ?? {}) : {};
  const cfg = { ...DEFAULT_INTAKE_CONFIG, ...raw };
  return { campaigns, cfg };
}

/** The rules text the configs generate. */
export function rulesText(repo = REPO) {
  const { campaigns, cfg } = loadIntakeInputs(repo);
  return renderFirebaseRules(buildFirebaseRules(campaigns, cfg));
}

function main(argv) {
  const check = argv.includes('--check');
  let text;
  let inputs;
  try {
    inputs = loadIntakeInputs();
    text = rulesText();
  } catch (e) {
    console.error(e instanceof Error ? e.message : String(e));
    return 1;
  }
  const current = existsSync(RULES_PATH) ? readFileSync(RULES_PATH, 'utf8').replace(/\r\n/g, '\n') : null;
  if (check) {
    if (current === text) {
      console.log('docs/review_intake/database.rules.json is up to date');
      return 0;
    }
    console.error('docs/review_intake/database.rules.json is stale: run node scripts/review/build-firebase-rules.mjs, then paste it into the Firebase console');
    return 1;
  }
  writeFileSync(RULES_PATH, text);
  console.log(`wrote docs/review_intake/database.rules.json (${Buffer.byteLength(text)} bytes)${current === text ? ', unchanged' : ''}`);
  for (const c of inputs.campaigns) {
    const w = campaignWindow(c);
    const when = !w ? 'accepts nothing (test submissions only, unless closed)' : `accepts from ${w.from === null ? 'any time' : new Date(w.from).toISOString()} until ${w.until === null ? 'no end' : new Date(w.until).toISOString()}`;
    console.log(`  ${c.campaign_id} (${c.status}): ${when}`);
  }
  console.log(`  no campaign: ${inputs.cfg.accept_no_campaign ? `accepted (${inputs.cfg.no_campaign_kinds.join(', ')})` : 'refused'}`);
  if (current !== text) console.log('Paste it into the Firebase console: Realtime Database -> Rules -> Publish (docs/QC_FIREBASE.md).');
  return 0;
}

if (process.argv[1] && import.meta.url === pathToFileURL(resolve(process.argv[1])).href) {
  process.exitCode = main(process.argv.slice(2));
}
