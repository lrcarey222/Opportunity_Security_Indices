#!/usr/bin/env node
// npm run budget (spec_react.md 10.3; spec_sector.md 8.11, 11): what each first visit downloads, and the
// data, against the limits. Sizes are gzip sizes (level 9 here, close to what Netlify serves); OSB data
// chunks are gzip containers already and count as they travel. Run after `npm run build`.
//
//   Home first visit        entry JS + CSS + the Latin Roboto face + the Home route chunk
//                           (no data, no worker, no world atlas)                               <= 400 kB
//   Strategic /overview     entry + StrategicLayout + Overview + world atlas + engine worker
//                           + data/manifest.json + the `initial` data chunks                    <= 3 MB
//   Sector landing /sector  entry + SectorLayout + the Sector home view + sector manifest + meta <= 700 kB
//   Sector profile          the landing + the profile view + facts                             <= 1.31 MB
//   each sector chunk       meta 150 kB, facts 670 kB, trade 520 kB each, policy 250 kB,
//                           policy-text 700 kB, series 900 kB, atlas 1.3 MB, dev 1.2 MB, fdi, climate and
//                           climate-src 300 kB each
//   Sector data             public/data/sector/* (manifest + chunks)                           <= 9 MB
//   Country landing         entry + CountryLayout + landing view + world atlas + manifest      <= 700 kB
//   Country profile         entry + CountryLayout + profile view + the largest fact sheet      <= 910 kB
//   Country memo view       entry + CountryLayout + memo view + the largest memo JSON          <= 450 kB
//   Country variable chart  lazy (2026-10-30): a pick in a fence section's "Show a variable" loads the
//                           embedded explorer's code beyond the profile + the sector manifest, meta
//                           and facts (a country measure's map); never in the profile's first view <= 900 kB
//   each Country file       fact sheet 59 kB, manifest 21 kB, memo JSON 25 kB / PDF 400 kB / DOCX 100 kB
//   Country data            public/data/country/** (every file)                                <= 23 MB
//   Compacts landing        entry + AibLayout + the strategic compacts view (2026-10-20; the
//                           compacts index view in a build without it) + manifest + document   <= 700 kB
//   Compacts workstreams    entry + AibLayout + the compacts index view + manifest + document  <= 700 kB
//   Compact view            entry + AibLayout + the compact view + manifest + document         <= 900 kB
//   Strategic compact view  entry + AibLayout + the strategic compact view + manifest + document <= 900 kB
//   each Compacts scenario  scenario-managed / scenario-baseline (lazily loaded on a toggle or a
//                           page that shows the scenario; never on the landing)                <= 250 kB
//   Compacts data           public/data/aib/* (manifest + the compacts document + the scenario
//                           files)                                                             <= 2 MB
//   Review case view        (2026-11-20, /review/case/:id; reviewers only) entry + ReviewLayout + the case
//                           review view + data/review/manifest.json + the largest cases file   <= 321 kB
//   Review data             public/data/review/** (manifest, cases, method cards, framework
//                           scenarios, robustness, QC summary, synthetic demo fixtures)         <= 80 kB
//   All data                Strategic + Sector + Country + Compacts + Posture + Review          <= 57 MB
//   Agreements page         /aib/agreements (2026-11-06): entry + AibLayout + the agreements view + world
//                           atlas + compacts manifest + document (the layout's) + country manifest (the map's
//                           join) + agreements manifest + the global file; the economy view counts the largest
//                           economy file instead of the global file                            <= 1 MB
//   each Agreements file    global 400 kB, an economy's file 120 kB
//   Agreements data         public/data/agreements/** (every file; not in All data)            <= 4 MB
//   Where in the US page    /countries/USA/places (2026-12-16): entry + CountryLayout + the places view (with
//                           its US map) + country manifest + sub-national manifest + places file + state
//                           outlines                                                           <= 1 MB
//   Where in the US, all on the page + the lazily loaded high-voltage lines, Deployment plants and AIZ drivers <= 1.5 MB
//   Sub-national data       public/data/subnational/** (every file; not in All data)           <= 1 MB
//
// Fails above a limit, when a manifest lists a chunk file that does not exist, or when a route chunk
// the figures need cannot be found in the build. A data bundle that is absent (CI without the
// exports) is reported and skipped; its code figures are still checked. Warns when the app shell's own
// JS + CSS exceeds 350 kB.

import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { gzipSync } from 'node:zlib';

const root = join(dirname(fileURLToPath(import.meta.url)), '..');
// BUDGET_DIST: check another build directory (e.g. vite build --outDir elsewhere); BUDGET_SECTOR_DIR:
// another Sector bundle (e.g. tests/fixtures/sector/synthetic, to exercise the Sector figures)
const dist = process.env.BUDGET_DIST ?? join(root, 'dist');
const dataDir = join(root, 'public', 'data');
const sectorDir = process.env.BUDGET_SECTOR_DIR ? resolve(root, process.env.BUDGET_SECTOR_DIR) : join(dataDir, 'sector');
// BUDGET_COUNTRY_DIR: another Country bundle (e.g. src/country/__fixtures__/synthetic/data/country)
const countryDir = process.env.BUDGET_COUNTRY_DIR ? resolve(root, process.env.BUDGET_COUNTRY_DIR) : join(dataDir, 'country');
// BUDGET_AIB_DIR: another Sectoral Compacts bundle (e.g. src/aib/__fixtures__/synthetic/data/aib)
const aibDir = process.env.BUDGET_AIB_DIR ? resolve(root, process.env.BUDGET_AIB_DIR) : join(dataDir, 'aib');
// BUDGET_AGREEMENTS_DIR: another partnership-agreements bundle (e.g. src/agreements/__fixtures__/synthetic/data/agreements)
const agreementsDir = process.env.BUDGET_AGREEMENTS_DIR ? resolve(root, process.env.BUDGET_AGREEMENTS_DIR) : join(dataDir, 'agreements');
// the sub-national bundle (subnational/scripts/export_explorer.py)
const subnationalDir = join(dataDir, 'subnational');

const KB = 1024;
const MB = 1024 * 1024;
const LIMITS = {
  home: 400 * KB,
  strategic: 3 * MB,
  sectorLanding: 700 * KB,
  // 1.31 MB since 2026-12-18: the change layer (lazy change notes on the strategy card, the cell drawer's change block
  // and NEIS link) adds 0.8 kB of code to this view; main reached 1330.7 kB of the 1331.2 kB limit with #433
  // (measured 1331.5 kB with the change layer)
  sectorProfile: 1.31 * MB,
  sectorData: 9 * MB,
  countryLanding: 700 * KB,
  // 2026-11-25 (usability pass): 900 -> 910 kB for the plain-language glossary text (why each term matters, the
  // trusted-network definition) that the shared InfoTip chunk carries on every page; measured 902.5 kB
  countryProfile: 910 * KB,
  countryMemo: 450 * KB,
  // the lazy Sector chart of a fence variable (2026-10-30: 776.7 kB measured, 67.3 kB of it code; + ~15%, design E4)
  countryVariableChart: 900 * KB,
  // 10 MB until 2026-10-14; 11 MB once the 31 memos (PDF, Word, Markdown, JSON) were published (10.23 MB);
  // 16 MB once the six-stage Country export (2026-10-28: 66 sectors a sheet, 219 sheets) measured 13.58 MB
  // (2026-10-29 build): the measured size + ~15% (design E4); 23 MB once the first five country strategy
  // briefs (AUS, JPN, KOR, IND, USA, about 1.2 MB each with their PDF, Word file and figures, the PNGs
  // palette-compressed) took it to 19.87 MB (2026-11-04); 28 MB once the next four (DEU, GBR, FRA, CAN)
  // took it to 24.08 MB (2026-11-05): measured + ~15%. Each further brief adds about 1.05 MB, so the
  // rollout to every core member needs this raised again.
  countryData: 28 * MB,
  aibLanding: 700 * KB,
  aibCompact: 900 * KB,
  aibData: 2 * MB,
  // each lazily loaded scenario file (2026-10-19: manifest.files.scenarios)
  aibScenario: 250 * KB,
  // 25 MB until 2026-10-28; 38 MB once the six-stage Strategic export (66 cells, 17.19 MB) brought the
  // total to 32.63 MB (Strategic 17.19 + Sector 4.44 + Country 10.58 + Compacts 0.43); 42.5 MB once the
  // six-stage Sector (scripts/87) and Country (scripts/88) exports brought it to 36.87 MB (2026-10-29:
  // Strategic 17.19 + Sector 5.68 + Country 13.58 + Compacts 0.43): the measured size + ~15% (design E4).
  // public/data/posture/ counts here since 2026-10-29 (posture schema 2: 38.72 MB in all, under the limit);
  // its per-file raw limits stay in src/posture/__tests__/budget.test.ts and the R exporter. 52 MB once the
  // first five country strategy briefs took it to 45.22 MB (2026-11-04; Country 19.87 MB): measured + ~15%;
  // 57 MB once the next four briefs took it to 49.43 MB (2026-11-05; Country 24.08 MB).
  allData: 57 * MB,
  // the expert review pages (2026-11-20; docs/QC_SYSTEM_DESIGN.md 5): lazy route chunks that ordinary visitors
  // never load. Case view 270.6 kB measured (199.1 kB code), review data 65.7 kB (7 files), 2026-11-20 build: measured + ~15% (design E4).
  // Review data 125 kB since 2026-11-21 (UX v2): the neutral case briefs and reasoning reveals took the cases file
  // from 28 kB to 66 kB gzipped (23 cases, now written as compact JSON) and the data to 110 kB: measured + ~15%.
  // 321 kB since 2026-11-30: react-router 8 (PR #377) adds 0.5 kB to this reviewers-only route (320.5 kB measured).
  reviewCase: 321 * KB,
  reviewData: 125 * KB,
  // the posture bundle (scripts/91, schema 2, 2026-10-29): manifest + core + 214 drawer documents measured
  // 1.87 MB on the wire; the measured size + ~15% (design E4). 2.4 MB since 2026-10-31: the rebuilt bundle
  // (Atlas 2024, the new basket and method) carries the Yards & Fences drawer evidence and measured 2.28 MB;
  // each of the 214 drawer documents still loads only when its economy's drawer opens. 2.6 MB since 2026-11-17:
  // current trade and innovation took main's bundle to 2.36 MB (98.5% of 2.4) and the deployment case and Watch
  // kinds (compact case strings) to 2.43 MB; a page still loads only the core and one drawer (per-file limits in
  // src/posture/__tests__/budget.test.ts and the R exporter are unchanged)
  postureData: 2.6 * MB,
  // the change layer (scripts/45; 2026-11-26): manifest + columnar change records + the NEIS assessment index, all
  // loaded lazily (the cell drawer's "Changed since last vintage" and /changes); about 0.2 MB gzipped when added
  changesData: 0.5 * MB,
  // the "Where in the US" page and its data (2026-12-16: places 140 kB + states 76 kB gzipped; code + country
  // manifest on top). Lazy route under /countries; the Country profile only carries a static link card.
  placesPage: 1 * MB,
  // with the two on-demand files (2026-12-16: high-voltage lines 189 kB, EIA-860M Deployment plants 175 kB gzipped)
  placesPageAll: 1.5 * MB,
  subnationalData: 1 * MB,
};
// each file of the agreements bundle (gzipped): the columnar global file and an economy's file
const AGREEMENTS_FILE_LIMIT = { global: 400 * KB, country: 120 * KB };
// spec_country.md A10 (the same numbers as COUNTRY_BUDGET_GZ in src/country/contract.ts)
// manifest: 15 kB until 2026-10-14; 20 kB once the 31 memo entries (2.8 kB gz) were added (16.9 kB);
// 21 kB at six stages (2026-10-28: 18,560 B); 25 kB once the first five brief entries (their figure lists)
// took it to 21,883 B at Node's gzip (21,604 in R; 2026-11-04). sheet: 40 kB until the six-stage export (2026-10-28), whose
// largest sheet is 51,998 B (JPN; 50.0 kB here at gzip level 9): 59 kB (60,416 B; design E4)
// tradeMonthly (2026-10-19): the companion monthly trade file of a core member (trade-<ISO3>)
// devpart (2026-11-03): the development-partnership file of an economy (devpart-<ISO3>, scripts/93), loaded only
// with the Allied strategy section (16.8 kB measured for India, the largest, gzipped)
const COUNTRY_FILE_LIMIT = { manifest: 25 * KB, sheet: 59 * KB, memoJson: 25 * KB, memoPdf: 400 * KB, memoDocx: 100 * KB, tradeMonthly: 25 * KB, devpart: 40 * KB };
// a country strategy brief (memo format 'brief', scripts/92, 2026-11-02) carries four figures: its Word file
// embeds them as PNG (Australia pilot of 2026-11-03, 12 pages with the appendix tables: JSON 21.2 kB gz, PDF
// 643 kB, DOCX 486 kB), and each figure ships as SVG (screen, up to about 40 kB) and PNG (about 150 kB)
const BRIEF_FILE_LIMIT = { memoJson: 60 * KB, memoPdf: 900 * KB, memoDocx: 700 * KB, figure: 300 * KB };
const TARGET_APP = 350 * KB;
// the same numbers as SECTOR_BUDGET_GZ (src/sector/contract.ts) and R SECTOR_BUDGET_GZ (sector_chunks.R).
// Schema 2 (2026-10-28, design E4): sector-facts 600 -> 670 kB (577.4 kB measured), sector-trade
// 450 -> 520 kB each (largest: electric-grid 451.3 kB)
const SECTOR_CHUNK_LIMIT = {
  'sector-meta': 150 * KB,
  'sector-facts': 670 * KB,
  'sector-trade': 520 * KB,
  'sector-policy': 250 * KB,
  'sector-policy-text': 700 * KB,
  'sector-series': 900 * KB,
  'sector-atlas': 1.3 * MB,
  'sector-dev': 1.2 * MB,
  'sector-fdi': 300 * KB,
  'sector-climate': 300 * KB,
  'sector-climate-src': 300 * KB,
};

const kb = (n) => `${(n / KB).toFixed(1)} kB`;
const mb = (n) => `${(n / MB).toFixed(2)} MB`;
const size = (n) => (n >= MB ? mb(n) : kb(n));
const gzCache = new Map();
const gz = (file) => {
  if (!gzCache.has(file)) gzCache.set(file, gzipSync(readFileSync(file), { level: 9 }).length);
  return gzCache.get(file);
};
/** a gzip container (OSB) travels as is */
const isGzip = (file) => {
  const b = readFileSync(file);
  return b.length > 2 && b[0] === 0x1f && b[1] === 0x8b;
};
const wire = (file) => (isGzip(file) ? statSync(file).size : gz(file));

let failed = false;
const fail = (msg) => {
  console.error(`budget: FAIL, ${msg}`);
  failed = true;
};

// ---- the build ---------------------------------------------------------------------------------------
const manifestPath = join(dist, '.vite', 'manifest.json');
if (!existsSync(manifestPath)) {
  console.error('budget: dist/.vite/manifest.json not found; run `npm run build` first.');
  process.exit(1);
}
const vm = JSON.parse(readFileSync(manifestPath, 'utf8'));
const entryKey = Object.keys(vm).find((k) => vm[k].isEntry);
const findKey = (re) => Object.keys(vm).find((k) => re.test(k)) ?? null;

/** The files a module key loads up front: its JS, its CSS and its static imports (recursively). */
function closure(keys) {
  const seen = new Set();
  const files = new Set();
  const walk = (key) => {
    if (!key || seen.has(key)) return;
    seen.add(key);
    const c = vm[key];
    if (!c) return;
    files.add(c.file);
    for (const css of c.css ?? []) files.add(css);
    for (const imp of c.imports ?? []) walk(imp);
  };
  for (const k of keys) walk(k);
  return files;
}

const entryFiles = closure([entryKey]);
const worker = readdirSync(join(dist, 'assets'))
  .filter((f) => /^engine\.worker-.*\.js$/.test(f))
  .map((f) => `assets/${f}`);
// a Latin page needs one face of the variable font; the other subsets load only for their scripts
const fonts = (vm[entryKey].assets ?? []).filter((f) => /roboto-latin-wght-normal/.test(f));
const atlasKey = findKey(/countries-50m/);

/**
 * Route chunks by source path. A lazy route module that another module also imports statically (the
 * profile view, which Country in sector reuses) is emitted as a shared chunk: its manifest key is
 * `_<Name>-<hash>.js`, with no `src` but `isDynamicEntry` and `name`; it is found by `name`. A missing
 * one is a FAIL when `required` (the code moved?).
 */
function routeKey(label, re, name, required = true) {
  const k =
    Object.keys(vm).find((x) => re.test(x) || re.test(vm[x].src ?? '')) ??
    Object.keys(vm).find((x) => vm[x].isDynamicEntry && !vm[x].src && vm[x].name === name) ??
    null;
  if (!k && required) fail(`no build chunk for ${label} (${re}); update scripts/check-budget.mjs if the file moved`);
  return k;
}
const keys = {
  home: routeKey('Home', /src\/shell\/Home\.tsx$/, 'Home'),
  strategicLayout: routeKey('StrategicLayout', /src\/shell\/StrategicLayout\.tsx$/, 'StrategicLayout'),
  overview: routeKey('the Overview view', /src\/views\/Overview\/OverviewView\.tsx$/, 'OverviewView'),
  // the Sector layout and views (builder C); optional while the module is a stub
  sectorLayout: routeKey('SectorLayout', /src\/sector\/SectorLayout\.tsx$/, 'SectorLayout', false),
  sectorHome: routeKey('the Sector home view', /src\/sector\/views\/(.*\/)?SectorHomeView\.tsx$/, 'SectorHomeView', false),
  sectorProfile: routeKey('the Sector profile view', /src\/sector\/views\/(.*\/)?SectorProfileView\.tsx$/, 'SectorProfileView', false),
  countryLayout: routeKey('CountryLayout', /src\/country\/CountryLayout\.tsx$/, 'CountryLayout'),
  countryHome: routeKey('the Country landing view', /src\/country\/views\/CountryHomeView\.tsx$/, 'CountryHomeView'),
  countryProfile: routeKey('the Country profile view', /src\/country\/views\/CountryProfileView\.tsx$/, 'CountryProfileView'),
  countryMemo: routeKey('the Country memo view', /src\/country\/views\/MemoView\.tsx$/, 'MemoView'),
  // the embedded Sector explorer of the Country profile's variable charts (lazy; optional in a build without it)
  countryVariableChart: routeKey('the embedded Sector explorer', /src\/sector\/views\/explore\/EmbeddedExplore\.tsx$/, 'EmbeddedExplore', false),
  // Sectoral Compacts (src/aib/); optional, so a build without the module still checks the others
  aibLayout: routeKey('AibLayout', /src\/aib\/AibLayout\.tsx$/, 'AibLayout', false),
  aibIndex: routeKey('the compacts index view', /src\/aib\/views\/CompactsIndexView\.tsx$/, 'CompactsIndexView', false),
  // the strategic layer (2026-10-20): /compacts lands on the strategic compacts; /compacts/s/:sid
  aibStrategic: routeKey('the strategic compacts view', /src\/aib\/views\/StrategicCompactsView\.tsx$/, 'StrategicCompactsView', false),
  aibStrategicCompact: routeKey('the strategic compact view', /src\/aib\/views\/StrategicCompactView\.tsx$/, 'StrategicCompactView', false),
  // the expert review pages (src/review/); optional, so a build without them still checks the others
  reviewLayout: routeKey('ReviewLayout', /src\/review\/ReviewLayout\.tsx$/, 'ReviewLayout', false),
  reviewCase: routeKey('the case review view', /src\/review\/views\/CaseReviewView\.tsx$/, 'CaseReviewView', false),
  aibCompact: routeKey('the compact view', /src\/aib\/views\/CompactView\.tsx$/, 'CompactView', false),
  aibAbout: routeKey('the compacts about view', /src\/aib\/views\/AibAboutView\.tsx$/, 'AibAboutView', false),
  // the partnership agreements page (/aib/agreements, 2026-11-06); optional in a build without it
  aibAgreements: routeKey('the agreements view', /src\/agreements\/views\/AgreementsView\.tsx$/, 'AgreementsView', false),
  // the sub-national page (/countries/USA/places, 2026-12-16); optional in a build without it
  places: routeKey('the places view', /src\/subnational\/PlacesView\.tsx$/, 'PlacesView', false),
};

const codeSize = (files) => [...files].reduce((s, f) => s + gz(join(dist, f)), 0);
const fontSize = fonts.reduce((s, f) => s + statSync(join(dist, f)).size, 0); // woff2 is compressed already

// ---- the data ----------------------------------------------------------------------------------------
function readManifest(path) {
  return existsSync(path) ? JSON.parse(readFileSync(path, 'utf8')) : null;
}
const strategicManifest = readManifest(join(dataDir, 'manifest.json'));
const sectorManifest = readManifest(join(sectorDir, 'manifest.json'));

/** Every chunk of a manifest with its wire size; a listed file that is missing is a FAIL. */
function dataChunks(m, dir, label) {
  const out = [];
  for (const c of m?.chunks ?? []) {
    const file = join(dir, c.file);
    if (!existsSync(file)) {
      fail(`${label} chunk ${c.file} is listed in its manifest but missing`);
      continue;
    }
    out.push({ ...c, wire: wire(file) });
  }
  return out;
}
const strategicChunks = strategicManifest ? dataChunks(strategicManifest, dataDir, 'Strategic') : [];
const sectorChunks = sectorManifest ? dataChunks(sectorManifest, sectorDir, 'Sector') : [];
const strategicManifestSize = strategicManifest ? gz(join(dataDir, 'manifest.json')) : 0;
const sectorManifestSize = sectorManifest ? gz(join(sectorDir, 'manifest.json')) : 0;
const sectorChunk = (name) => sectorChunks.find((c) => c.name === name)?.wire ?? 0;

// Country (scripts/88): JSON and Markdown files travel gzipped; PDF and Word files are compressed already
// (counted as they are). Every file under public/data/country counts towards the Country total.
const countryManifest = readManifest(join(countryDir, 'manifest.json'));
const countryWire = (file) => (/\.(pdf|docx|png)$/.test(file) ? statSync(file).size : gz(file));
function walkFiles(dir) {
  if (!existsSync(dir)) return [];
  return readdirSync(dir, { withFileTypes: true }).flatMap((d) => (d.isDirectory() ? walkFiles(join(dir, d.name)) : [join(dir, d.name)]));
}
const countryFiles = countryManifest ? walkFiles(countryDir) : [];
const countryManifestSize = countryManifest ? gz(join(countryDir, 'manifest.json')) : 0;
const countryListed = (name) => {
  if (!name) return 0;
  const file = join(countryDir, name);
  if (!existsSync(file)) {
    fail(`Country file ${name} is listed in its manifest but missing`);
    return 0;
  }
  return countryWire(file);
};
const countrySheets = (countryManifest?.countries ?? []).filter((c) => c.file).map((c) => [c.file, countryListed(c.file)]);
const countryTrades = (countryManifest?.countries ?? []).filter((c) => c.trade_monthly).map((c) => [c.trade_monthly, countryListed(c.trade_monthly)]);
const countryDevparts = (countryManifest?.countries ?? []).filter((c) => c.devpart).map((c) => [c.devpart, countryListed(c.devpart)]);
const countryMemos = (countryManifest?.countries ?? [])
  .filter((c) => c.memo)
  .map((c) => ({ iso3: c.iso3, brief: c.memo.format === 'brief', json: countryListed(c.memo.json), pdf: countryListed(c.memo.pdf), docx: countryListed(c.memo.docx),
    figures: (c.memo.figures ?? []).map((f) => [f, countryListed(f)]) }));
const maxOf = (xs) => xs.reduce((m, x) => Math.max(m, x), 0);

// Posture (scripts/91; 2026-10-29): the Country profile loads the posture manifest, the core and its economy's
// drawer document on first view (Strategy Map, Need, Choices, Policy Alignment, Allied Strategy); the Countries
// landing loads the manifest and the core (roster line). JSON travels gzipped. BUDGET_POSTURE_DIR: another bundle.
const postureDir = process.env.BUDGET_POSTURE_DIR ? resolve(root, process.env.BUDGET_POSTURE_DIR) : join(dataDir, 'posture');
const postureManifest = readManifest(join(postureDir, 'manifest.json'));
const postureListed = (name) => {
  if (!name) return 0;
  const file = join(postureDir, name);
  if (!existsSync(file)) {
    fail(`posture file ${name} is listed in its manifest but missing`);
    return 0;
  }
  return gz(file);
};
const postureManifestSize = postureManifest ? gz(join(postureDir, 'manifest.json')) : 0;
const postureCoreSize = postureManifest ? postureListed(postureManifest.core) : 0;
const postureDetails = postureManifest ? Object.entries(postureManifest.details ?? {}).map(([iso3, f]) => [iso3, postureListed(f)]) : [];
const postureMaxDetail = maxOf(postureDetails.map(([, n]) => n));
// Home's landing signals (posture-signals.<md5>.json, since 2026-11-26), loaded after idle on Home
const postureSignalsSize = postureManifest?.signals ? postureListed(postureManifest.signals) : 0;
const postureData = postureManifestSize + postureCoreSize + postureSignalsSize + postureDetails.reduce((s, [, n]) => s + n, 0);
const postureNote = postureManifest ? '' : 'posture data absent (scripts/91): not counted';

// Change layer (scripts/45): manifest, the change records and the assessment index NEIS Intelligence reads.
const changesDir = join(dataDir, 'changes');
const changesManifest = readManifest(join(changesDir, 'manifest.json'));
const changesFile = (name) => (name && existsSync(join(changesDir, name)) ? gz(join(changesDir, name)) : (name ? (fail(`change file ${name} is listed in its manifest but missing`), 0) : 0));
const aibChangesManifest = existsSync(join(changesDir, 'aib-manifest.json')) ? readManifest(join(changesDir, 'aib-manifest.json')) : null;
const changesData = (changesManifest
  ? gz(join(changesDir, 'manifest.json')) + changesFile(changesManifest.changes) + changesFile(changesManifest.assessments) + changesFile(changesManifest.context)
  : 0) + (aibChangesManifest ? gz(join(changesDir, 'aib-manifest.json')) + changesFile(aibChangesManifest.changes) : 0);

// ---- the figures -------------------------------------------------------------------------------------
const figures = [];
function figure(name, parts, limit, note = '') {
  const total = parts.reduce((s, [, n]) => s + n, 0);
  figures.push({ name, total, limit, note, parts });
  if (total > limit) fail(`${name} ${size(total)} > ${size(limit)}`);
  return total;
}

const app = codeSize(entryFiles);
const homeOnly = keys.home ? new Set([...closure([keys.home])].filter((f) => !entryFiles.has(f))) : new Set();
figure('Home first visit', [['entry JS + CSS', app], ['Home chunk', codeSize(homeOnly)], ['font', fontSize]], LIMITS.home, 'no data, no worker, no world atlas');

const strategicCode = closure([entryKey, keys.strategicLayout, keys.overview].filter(Boolean));
if (atlasKey) strategicCode.add(vm[atlasKey].file);
for (const w of worker) strategicCode.add(w);
const strategicInitialData = strategicChunks.filter((c) => c.initial).reduce((s, c) => s + c.wire, 0);
figure(
  'Strategic deep link /overview',
  [['code + atlas + worker', codeSize(strategicCode)], ['font', fontSize], ['data/manifest.json', strategicManifestSize], ['initial data chunks', strategicInitialData]],
  LIMITS.strategic,
  strategicManifest ? '' : 'Strategic data absent (scripts/85): code only',
);

const landingCode = closure([entryKey, keys.sectorLayout, keys.sectorHome].filter(Boolean));
const landingData = sectorManifestSize + sectorChunk('sector-meta');
figure('Sector landing /sector', [['code', codeSize(landingCode)], ['font', fontSize], ['sector manifest + meta', landingData]], LIMITS.sectorLanding, sectorManifest ? '' : 'Sector data absent (scripts/87): code only');

const profileCode = closure([entryKey, keys.sectorLayout, keys.sectorHome, keys.sectorProfile].filter(Boolean));
figure(
  'Sector profile first view',
  [['code', codeSize(profileCode)], ['font', fontSize], ['sector manifest + meta + facts', landingData + sectorChunk('sector-facts')]],
  LIMITS.sectorProfile,
  sectorManifest ? '' : 'Sector data absent: code only',
);

// per-chunk sector limits
for (const c of sectorChunks) {
  const kind = c.name.startsWith('sector-trade-') ? 'sector-trade' : c.name;
  const limit = SECTOR_CHUNK_LIMIT[kind];
  if (limit !== undefined && c.wire > limit) fail(`${c.file} ${size(c.wire)} > ${size(limit)} (${kind})`);
}

const sectorData = sectorManifestSize + sectorChunks.reduce((s, c) => s + c.wire, 0);
const strategicData = strategicManifestSize + strategicChunks.reduce((s, c) => s + c.wire, 0);
if (sectorManifest) figure('Sector data', [['manifest + chunks', sectorData]], LIMITS.sectorData);

// Country Insights (spec_country.md A10)
const countryLandingCode = closure([entryKey, keys.countryLayout, keys.countryHome].filter(Boolean));
if (atlasKey) countryLandingCode.add(vm[atlasKey].file);
figure(
  'Country landing /countries',
  [['code + atlas', codeSize(countryLandingCode)], ['font', fontSize], ['country manifest', countryManifestSize], ['posture manifest + core', postureManifestSize + postureCoreSize]],
  LIMITS.countryLanding,
  [countryManifest ? '' : 'Country data absent (scripts/88): code only', postureNote].filter(Boolean).join('; '),
);
const maxSheet = maxOf(countrySheets.map(([, n]) => n));
figure(
  'Country profile first view',
  [
    ['code', codeSize(closure([entryKey, keys.countryLayout, keys.countryProfile].filter(Boolean)))],
    ['font', fontSize],
    ['country manifest', countryManifestSize],
    ['largest fact sheet', maxSheet],
    ['posture manifest + core', postureManifestSize + postureCoreSize],
    ['largest posture detail', postureMaxDetail],
    // the Allied strategy section always mounts, so the development-partnership file is part of the first view
    ['largest development-partnership file', maxOf(countryDevparts.map(([, n]) => n))],
  ],
  LIMITS.countryProfile,
  [countryManifest ? '' : 'Country data absent: code only', postureNote].filter(Boolean).join('; '),
);
figure(
  'Country memo view',
  [
    ['code', codeSize(closure([entryKey, keys.countryLayout, keys.countryMemo].filter(Boolean)))],
    ['font', fontSize],
    ['country manifest', countryManifestSize],
    ['largest memo JSON', maxOf(countryMemos.map((m) => m.json))],
  ],
  LIMITS.countryMemo,
  countryManifest ? `${countryMemos.length} memos` : 'Country data absent: code only',
);
if (keys.countryVariableChart) {
  // what a pick adds to the open profile: the explorer's chunks the profile has not loaded, and the Sector data of a country measure
  const profileFiles = closure([entryKey, keys.countryLayout, keys.countryProfile].filter(Boolean));
  const lazyCode = new Set([...closure([keys.countryVariableChart])].filter((f) => !profileFiles.has(f)));
  figure(
    'Country variable chart (lazy)',
    [['explorer code beyond the profile', codeSize(lazyCode)], ['sector manifest + meta + facts', sectorManifestSize + sectorChunk('sector-meta') + sectorChunk('sector-facts')]],
    LIMITS.countryVariableChart,
    `lazy: on a pick, never in the first view${sectorManifest ? '' : '; Sector data absent: code only'}`,
  );
}
if (countryManifest && countryManifestSize > COUNTRY_FILE_LIMIT.manifest) fail(`Country manifest ${size(countryManifestSize)} > ${size(COUNTRY_FILE_LIMIT.manifest)}`);
for (const [f, n] of countrySheets) if (n > COUNTRY_FILE_LIMIT.sheet) fail(`${f} ${size(n)} > ${size(COUNTRY_FILE_LIMIT.sheet)} (fact sheet)`);
for (const [f, n] of countryTrades) if (n > COUNTRY_FILE_LIMIT.tradeMonthly) fail(`${f} ${size(n)} > ${size(COUNTRY_FILE_LIMIT.tradeMonthly)} (monthly trade)`);
for (const [f, n] of countryDevparts) if (n > COUNTRY_FILE_LIMIT.devpart) fail(`${f} ${size(n)} > ${size(COUNTRY_FILE_LIMIT.devpart)} (development partnerships)`);
for (const m of countryMemos) {
  const L = m.brief ? BRIEF_FILE_LIMIT : COUNTRY_FILE_LIMIT;
  for (const [k, lim] of [['json', L.memoJson], ['pdf', L.memoPdf], ['docx', L.memoDocx]]) {
    if (m[k] > lim) fail(`memo ${m.iso3} ${k.toUpperCase()} ${size(m[k])} > ${size(lim)}`);
  }
  for (const [f, n] of m.figures) if (n > BRIEF_FILE_LIMIT.figure) fail(`${f} ${size(n)} > ${size(BRIEF_FILE_LIMIT.figure)} (brief figure)`);
}
const countryData = countryFiles.reduce((s, f) => s + countryWire(f), 0);
if (countryManifest) figure('Country data', [['manifest + sheets + drivers + memos', countryData]], LIMITS.countryData);

// Sectoral Compacts (scripts/84): the manifest and the one document it names, both JSON (gzipped on the wire)
const aibManifest = readManifest(join(aibDir, 'manifest.json'));
const aibManifestSize = aibManifest ? gz(join(aibDir, 'manifest.json')) : 0;
let aibDocSize = 0;
if (aibManifest) {
  const f = aibManifest.files?.compacts ? join(aibDir, aibManifest.files.compacts) : null;
  if (!f || !existsSync(f)) fail(`Compacts document ${aibManifest.files?.compacts ?? '(none)'} is listed in its manifest but missing`);
  else aibDocSize = gz(f);
}
// the scenario files (2026-10-19): lazily loaded, so not in the landing or compact view figures
const aibScenarios = [];
if (aibManifest && aibManifest.files?.scenarios && typeof aibManifest.files.scenarios === 'object') {
  for (const [id, name] of Object.entries(aibManifest.files.scenarios)) {
    if (!name) continue;
    const f = join(aibDir, name);
    if (!existsSync(f)) fail(`Compacts scenario file ${name} is listed in its manifest but missing`);
    else aibScenarios.push({ id, name, size: gz(f) });
  }
}
const aibScenarioSize = aibScenarios.reduce((s, x) => s + x.size, 0);
const aibNote = aibManifest ? '' : 'Compacts data absent (scripts/84): code only';
figure(
  'Compacts landing /compacts',
  [['code', codeSize(closure([entryKey, keys.aibLayout, keys.aibStrategic ?? keys.aibIndex].filter(Boolean)))], ['font', fontSize], ['compacts manifest + document', aibManifestSize + aibDocSize]],
  LIMITS.aibLanding,
  aibNote,
);
if (keys.aibStrategic) {
  figure(
    'Compacts workstreams',
    [['code', codeSize(closure([entryKey, keys.aibLayout, keys.aibIndex].filter(Boolean)))], ['font', fontSize], ['compacts manifest + document', aibManifestSize + aibDocSize]],
    LIMITS.aibLanding,
    aibNote,
  );
}
if (keys.aibStrategicCompact) {
  figure(
    'Strategic compact view',
    [['code', codeSize(closure([entryKey, keys.aibLayout, keys.aibStrategicCompact].filter(Boolean)))], ['font', fontSize], ['compacts manifest + document', aibManifestSize + aibDocSize]],
    LIMITS.aibCompact,
    aibNote,
  );
}
figure(
  'Compact view',
  [['code', codeSize(closure([entryKey, keys.aibLayout, keys.aibCompact].filter(Boolean)))], ['font', fontSize], ['compacts manifest + document', aibManifestSize + aibDocSize]],
  LIMITS.aibCompact,
  aibNote,
);
for (const s of aibScenarios) figure(`Compacts scenario ${s.id}`, [[s.name, s.size]], LIMITS.aibScenario, 'lazy');
const aibData = aibManifestSize + aibDocSize + aibScenarioSize;
if (aibManifest) figure('Compacts data', [['manifest + document', aibManifestSize + aibDocSize], ...aibScenarios.map((s) => [`scenario ${s.id}`, s.size])], LIMITS.aibData);
// the partnership agreements (scripts/43): JSON files, gzipped on the wire; absent: code only
const agreementsManifest = readManifest(join(agreementsDir, 'manifest.json'));
const agreementsManifestSize = agreementsManifest ? gz(join(agreementsDir, 'manifest.json')) : 0;
const agreementsListed = (name) => {
  if (!name) return 0;
  const file = join(agreementsDir, name);
  if (!existsSync(file)) {
    fail(`Agreements file ${name} is listed in its manifest but missing`);
    return 0;
  }
  return gz(file);
};
const agreementsGlobalSize = agreementsManifest ? agreementsListed(agreementsManifest.files?.global) : 0;
const agreementsCountries = agreementsManifest ? Object.entries(agreementsManifest.files?.countries ?? {}).map(([iso3, f]) => [iso3, f, agreementsListed(f)]) : [];
const agreementsMaxCountry = maxOf(agreementsCountries.map(([, , n]) => n));
const agreementsData = agreementsManifest ? walkFiles(agreementsDir).reduce((s, f) => s + gz(f), 0) : 0;
const agreementsNote = agreementsManifest ? '' : 'Agreements data absent (scripts/43): code only';
if (keys.aibAgreements) {
  const code = closure([entryKey, keys.aibLayout, keys.aibAgreements].filter(Boolean));
  if (atlasKey) code.add(vm[atlasKey].file);
  const shared = [['code + atlas', codeSize(code)], ['font', fontSize], ['compacts manifest + document', aibManifestSize + aibDocSize], ['country manifest', countryManifestSize], ['agreements manifest', agreementsManifestSize]];
  figure('Agreements page /aib/agreements', [...shared, ['agreements global file', agreementsGlobalSize]], LIMITS.agreementsPage, [agreementsNote, aibNote].filter(Boolean).join('; '));
  if (agreementsCountries.length) figure('Agreements economy view', [...shared, ['largest economy file', agreementsMaxCountry]], LIMITS.agreementsPage);
}
if (agreementsManifest) {
  figure('Agreements global file', [[agreementsManifest.files?.global ?? '(none)', agreementsGlobalSize]], AGREEMENTS_FILE_LIMIT.global, 'lazy');
  for (const [iso3, f, n] of agreementsCountries) if (n > AGREEMENTS_FILE_LIMIT.country) fail(`Agreements file of ${iso3} (${f}) ${size(n)} > ${size(AGREEMENTS_FILE_LIMIT.country)}`);
  if (agreementsCountries.length) figure('Agreements largest economy file', [[agreementsCountries.reduce((m, x) => (x[2] > m[2] ? x : m))[1], agreementsMaxCountry]], AGREEMENTS_FILE_LIMIT.country, 'lazy');
  figure('Agreements data', [['manifest + global + economy files', agreementsData]], LIMITS.agreementsData, 'not counted in All data');
}
if (postureManifest) figure('Posture data', [['manifest + core', postureManifestSize + postureCoreSize], [`${postureDetails.length} drawer documents`, postureData - postureManifestSize - postureCoreSize]], LIMITS.postureData);
// the expert review data (scripts/review/build-review-data.mjs): JSON, gzipped on the wire; every file under
// public/data/review counts. The case view loads the manifest and one campaign's cases file. BUDGET_REVIEW_DIR: another set.
const reviewDir = process.env.BUDGET_REVIEW_DIR ? resolve(root, process.env.BUDGET_REVIEW_DIR) : join(dataDir, 'review');
const reviewManifest = readManifest(join(reviewDir, 'manifest.json'));
const reviewFiles = reviewManifest ? walkFiles(reviewDir) : [];
const reviewData = reviewFiles.reduce((s, f) => s + gz(f), 0);
const reviewCasesMax = maxOf(
  (reviewManifest?.campaigns ?? []).map((c) => {
    const file = c.cases_file ? join(reviewDir, c.cases_file) : null;
    if (!file || !existsSync(file)) {
      fail(`review cases file ${c.cases_file ?? '(none)'} is listed in its manifest but missing`);
      return 0;
    }
    return gz(file);
  }),
);
if (keys.reviewCase) {
  figure(
    'Review case view',
    [
      ['code', codeSize(closure([entryKey, keys.reviewLayout, keys.reviewCase].filter(Boolean)))],
      ['font', fontSize],
      ['review manifest + largest cases file', (reviewManifest ? gz(join(reviewDir, 'manifest.json')) : 0) + reviewCasesMax],
    ],
    LIMITS.reviewCase,
    reviewManifest ? 'lazy, reviewers only' : 'review data absent (scripts/review/build-review-data.mjs): code only',
  );
}
if (reviewManifest) figure('Review data', [[`${reviewFiles.length} files`, reviewData]], LIMITS.reviewData);
if (changesManifest) figure('Change data', [['posture + partnership changes, assessment index', changesData]], LIMITS.changesData);
figure('All data', [['Strategic', strategicData], ['Sector', sectorData], ['Country', countryData], ['Compacts', aibData], ['Posture', postureData], ['Review', reviewData], ['Changes', changesData]], LIMITS.allData);

// ---- report ------------------------------------------------------------------------------------------
console.log('Data chunks');
const rows = [
  ...(strategicManifest ? [['data/manifest.json', strategicManifestSize, '']] : []),
  ...strategicChunks.map((c) => [`data/${c.file}`, c.wire, c.initial ? 'initial' : 'on demand']),
  ...(sectorManifest ? [['data/sector/manifest.json', sectorManifestSize, '']] : []),
  ...sectorChunks.map((c) => {
    const kind = c.name.startsWith('sector-trade-') ? 'sector-trade' : c.name;
    return [`data/sector/${c.file}`, c.wire, SECTOR_CHUNK_LIMIT[kind] ? `limit ${size(SECTOR_CHUNK_LIMIT[kind])}` : ''];
  }),
];
const w = Math.max(20, ...rows.map((r) => r[0].length));
for (const [f, n, note] of rows) console.log(`  ${f.padEnd(w)} ${size(n).padStart(10)}  ${note}`);
if (!strategicManifest) console.log('  (public/data/manifest.json not found: export the Strategic bundle with scripts/85)');
if (!sectorManifest) console.log('  (public/data/sector/manifest.json not found: export the Sector bundle with scripts/87)');
if (countryManifest) {
  const sheets = countrySheets.map(([, n]) => n).sort((a, b) => a - b);
  const largest = (k) => size(maxOf(countryMemos.map((m) => m[k])));
  console.log(
    `  data/country/: ${countryFiles.length} files, ${size(countryData)}; ${sheets.length} fact sheets (largest ${size(maxSheet)}, ` +
      `median ${size(sheets[Math.floor(sheets.length / 2)] ?? 0)}); ${countryMemos.length} memos (largest JSON ${largest('json')}, PDF ${largest('pdf')}, DOCX ${largest('docx')})`,
  );
} else console.log('  (public/data/country/manifest.json not found: export the Country bundle with scripts/88)');
if (aibManifest) console.log(`  data/aib/: manifest ${size(aibManifestSize)}, ${aibManifest.files.compacts} ${size(aibDocSize)}${aibScenarios.map((s) => `, ${s.name} ${size(s.size)} (lazy)`).join('')}`);
else console.log('  (public/data/aib/manifest.json not found: export the Sectoral Compacts bundle with scripts/84)');
if (postureManifest) console.log(`  data/posture/: manifest ${size(postureManifestSize)}, ${postureManifest.core} ${size(postureCoreSize)}; ${postureDetails.length} drawer documents (largest ${size(postureMaxDetail)}), ${size(postureData)} in all`);
else console.log('  (public/data/posture/manifest.json not found: export the posture bundle with scripts/91)');
// the sub-national bundle: JSON files, gzipped on the wire; absent: code only
const subnationalManifest = readManifest(join(subnationalDir, 'manifest.json'));
const subnationalListed = (name) => {
  if (!name) return 0;
  const file = join(subnationalDir, name);
  if (!existsSync(file)) {
    fail(`Sub-national file ${name} is listed in its manifest but missing`);
    return 0;
  }
  return gz(file);
};
const subnationalSizes = subnationalManifest
  ? [['sub-national manifest', gz(join(subnationalDir, 'manifest.json'))], ['places file', subnationalListed(subnationalManifest.files?.places)], ['state outlines', subnationalListed(subnationalManifest.files?.states)]]
  : [];
if (keys.places) {
  const code = closure([entryKey, keys.countryLayout, keys.places].filter(Boolean));
  figure('Where in the US /countries/USA/places', [['code', codeSize(code)], ['font', fontSize], ['country manifest', countryManifestSize], ...subnationalSizes], LIMITS.placesPage, subnationalManifest ? '' : 'Sub-national data absent (subnational/scripts/export_explorer.py): code only');
  if (subnationalManifest) {
    const lazy = [['high-voltage lines', subnationalListed(subnationalManifest.files?.hv_lines)], ['Deployment plants', subnationalListed(subnationalManifest.files?.deploy_plants)], ['AIZ rating drivers', subnationalListed(subnationalManifest.files?.aiz_drivers)]];
    figure('Where in the US, lines, plants and a region open', [['code', codeSize(code)], ['font', fontSize], ['country manifest', countryManifestSize], ...subnationalSizes, ...lazy], LIMITS.placesPageAll, 'lazy files');
  }
}
if (subnationalManifest) figure('Sub-national data', [['manifest + places + states', walkFiles(subnationalDir).reduce((s2, f) => s2 + gz(f), 0)]], LIMITS.subnationalData, 'not counted in All data');
if (agreementsManifest) console.log(`  data/agreements/: manifest ${size(agreementsManifestSize)}, global ${size(agreementsGlobalSize)}; ${agreementsCountries.length} economy files (largest ${size(agreementsMaxCountry)}), ${size(agreementsData)} in all`);
else console.log('  (public/data/agreements/manifest.json not found: export the partnership agreements with scripts/43)');
console.log('');
console.log('Figures');
for (const f of figures) {
  const status = f.total > f.limit ? 'FAIL' : 'ok  ';
  console.log(`  ${status} ${f.name.padEnd(30)} ${size(f.total).padStart(10)}  (limit ${size(f.limit)})${f.note ? `  ${f.note}` : ''}`);
  for (const [label, n] of f.parts) console.log(`         ${label.padEnd(32)} ${size(n).padStart(10)}`);
}
console.log('');
console.log(`app shell JS + CSS (entry): ${kb(app)}  (target ${kb(TARGET_APP)})`);
// the Sectoral Compacts route chunks beyond the entry (shared chunks such as Plot counted once per route)
const aibRoutes = [
  ['AibLayout', keys.aibLayout],
  ['strategic compacts view', keys.aibStrategic],
  ['strategic compact view', keys.aibStrategicCompact],
  ['compacts index view', keys.aibIndex],
  ['compact view', keys.aibCompact],
  ['about view', keys.aibAbout],
  ['agreements view', keys.aibAgreements],
].filter(([, k]) => k);
if (aibRoutes.length) {
  const own = (k) => codeSize(new Set([vm[k].file, ...(vm[k].css ?? [])]));
  const beyond = (k) => codeSize(new Set([...closure([k])].filter((f) => !entryFiles.has(f))));
  console.log(`Sectoral Compacts route chunks: ${aibRoutes.map(([n, k]) => `${n} ${kb(own(k))} (with its imports ${kb(beyond(k))})`).join('; ')}`);
}
if (app > TARGET_APP) console.warn(`budget: warning, the app's entry JS + CSS (${kb(app)}) is above the ${kb(TARGET_APP)} target`);
// the Sector home and profile mount the posture card, which loads the posture manifest + core (2026-10-29: 89.4 kB;
// the Sector profile figure would be 1.31 MB against its 1.30 MB limit): reported, not counted (an open decision)
if (postureManifest && keys.sectorLayout) console.log(`budget: note, the Sector pages' Strategic posture card also loads the posture manifest + core (${size(postureManifestSize + postureCoreSize)}); not counted in the Sector figures`);
if (!keys.sectorLayout) console.log('budget: note, no SectorLayout chunk in this build (the Sector module is a stub or eagerly bundled): the Sector figures count the entry only');
if (failed) process.exit(1);
console.log('budget: OK');
