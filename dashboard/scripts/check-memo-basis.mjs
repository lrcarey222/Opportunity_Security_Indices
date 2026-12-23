// Do the shipped country briefs and partnership, compact and group memos agree with the shipped posture bundle?
// (QC reconciliation 2026-12-10, issue 1; ported from the reconciliation's check_recs.mjs.) Read-only.
//
//   node scripts/check-memo-basis.mjs [<data dir>]      (default: dashboard/public/data)
//
// Checks, for every current brief (format "brief", not stale) and every published memo:
//   1. basis: the entry records posture_commit, and it equals the posture manifest's git_commit;
//   2. decisions: each stated choice ("phrase (Choice)" in prose, "| phrase | Choice |" in tables) equals the
//      bundle's choice for that cell;
//   3. Figure 1: the strategy-map alt text counts equal the bundle's counts for the economy;
//   4. Quad: the per-member Secure / Compete / Partner lists and counts equal the bundle's;
//   5. pair memos: each need code (H/L) of the position grids equals the bundle's need against its bar.
// A cell's choice follows the Explorer (dashboard/src/posture/grammar.ts): Secure (S), the compete mode (C), the
// deploy mode (D), and "n.a." for every not-assessed cell (N), whatever partial measures it carries.
// Exit status 1 when anything disagrees.
import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const D = resolve(process.argv[2] ?? resolve(dirname(fileURLToPath(import.meta.url)), '..', 'public', 'data'));
const J = (f) => JSON.parse(readFileSync(f, 'utf8'));
const pm = J(`${D}/posture/manifest.json`);
const core = J(`${D}/posture/${pm.core}`);
const { countries, meta, cells } = core;
const iso = countries.iso3 ?? countries;
const techs = meta.techs;
const stages = meta.stages;
const idx = new Map();
for (let i = 0; i < cells.c.length; i++) idx.set(`${iso[cells.c[i]]}|${techs[cells.t[i]]}|${stages[cells.s[i]]}`, i);
const LBL = {
  preserve: 'Preserve', catch_up: 'Catch Up', partner: 'Partner', watch: 'Watch',
  deploy_high: 'High deployment priority', deploy_medium: 'Medium deployment priority', deploy_low: 'Low deployment priority',
};
const choice = (I, T, S) => {
  const i = idx.get(`${I}|${T}|${S}`);
  if (i == null) return 'no cell';
  if (cells.p[i] === 'S') return 'Secure';
  if (cells.p[i] === 'C') return LBL[cells.m[i]] ?? String(cells.m[i]);
  if (cells.p[i] === 'D') return LBL[cells.dm[i]] ?? String(cells.dm[i]);
  return 'n.a.';
};
const CH = {
  secure: 'Secure', preserve: 'Preserve', 'catch up': 'Catch Up', partner: 'Partner', watch: 'Watch',
  'high deployment priority': 'High deployment priority', 'medium deployment priority': 'Medium deployment priority',
  'low deployment priority': 'Low deployment priority',
};
const CHOICE_RE = 'secure|preserve|catch up|partner|watch|high deployment priority|medium deployment priority|low deployment priority';
const phrases = Object.entries(meta.phrases).map(([k, v]) => [k.split('|'), v.toLowerCase()]).sort((a, b) => b[1].length - a[1].length);
const problems = [];
const basis = [];
let checked = 0;
const cmp = (memo, I, T, S, says, ctx) => {
  checked++;
  const b = choice(I, T, S);
  if (b !== says) problems.push(`decision | ${memo} | ${I} ${T} ${S} | memo ${says} | bundle ${b} | ${ctx}`);
};
const checkBasis = (kind, id, entry, doc) => {
  const ok = entry.posture_commit === pm.git_commit && doc.posture_commit === pm.git_commit;
  basis.push(`${kind} ${id}: entry ${entry.posture_commit ?? 'none'}, document ${doc.posture_commit ?? 'none'}${ok ? '' : '  MISMATCH'}`);
  if (!ok) problems.push(`basis | ${kind} ${id} | entry ${entry.posture_commit ?? 'none'} document ${doc.posture_commit ?? 'none'} | bundle ${pm.git_commit}`);
};

// ---- Country briefs
const cm = J(`${D}/country/manifest.json`);
const fig1 = [];
const stale = [];
for (const x of cm.countries.filter((c) => c.memo)) {
  const I = x.iso3;
  if (x.memo.stale || x.memo.format !== 'brief') { stale.push(I); continue; }
  const f = x.memo.md;
  checkBasis('brief', I, x.memo, J(`${D}/country/${x.memo.json}`));
  const md = readFileSync(`${D}/country/${f}`, 'utf8');
  const a = md.match(/(\d+) Secure, (\d+) Preserve, (\d+) Catch Up, (\d+) Partner, (\d+) Watch; deployment priority (\d+) High, (\d+) Medium and (\d+) Low; (\d+) not assessed/);
  const bc = { Secure: 0, Preserve: 0, 'Catch Up': 0, Partner: 0, Watch: 0, 'High deployment priority': 0, 'Medium deployment priority': 0, 'Low deployment priority': 0, 'n.a.': 0 };
  for (const T of techs) for (const S of stages) { const c = choice(I, T, S); if (c in bc) bc[c]++; }
  const memoCounts = a ? a.slice(1).join('/') : 'none';
  const bundleCounts = Object.values(bc).join('/');
  fig1.push(`${I} ${f} memo ${memoCounts} bundle ${bundleCounts}${memoCounts !== bundleCounts ? '  DIFF' : ''}`);
  if (memoCounts !== bundleCounts) problems.push(`figure 1 | ${f} | memo ${memoCounts} | bundle ${bundleCounts}`);
  const low = md.toLowerCase();
  for (const [[T, S], ph] of phrases) {
    const esc = ph.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    const re = new RegExp(`(?:[^a-z|]${esc}\\s*\\((${CHOICE_RE})\\)|\\n\\| ${esc}\\s*\\|\\s*(${CHOICE_RE})\\s*\\|)`, 'g');
    let m;
    while ((m = re.exec(low))) cmp(f, I, T, S, CH[m[1] || m[2]], low.slice(Math.max(0, m.index - 30), m.index + ph.length + 20).replace(/\n/g, ' '));
  }
}

// ---- Partnership, compact and group memos: basis
const pman = J(`${D}/partnerships/manifest.json`);
for (const grp of ['pairs', 'compacts', 'groups']) {
  for (const [k, e] of Object.entries(pman[grp] ?? {})) checkBasis(grp.replace(/s$/, ''), k, e, J(`${D}/partnerships/${e.json}`));
}

// ---- Quad group memo: per-member lists
const quadCounts = [];
if (pman.groups?.QUAD) {
  const NAME = { 'United States': 'USA', US: 'USA', Japan: 'JPN', India: 'IND', Australia: 'AUS' };
  const quadF = pman.groups.QUAD.md;
  let cur = null;
  for (const line of readFileSync(`${D}/partnerships/${quadF}`, 'utf8').split('\n')) {
    const h = line.match(/^### (.+)$/);
    if (h) { cur = NAME[h[1].trim()] ?? null; continue; }
    if (!cur) continue;
    const m = line.match(/^- \*\*(Secure|Compete|Partner)\*\* \((\d+)[^)]*\): (.*)$/);
    if (!m) { if (/^## /.test(line)) cur = null; continue; }
    const fam = m[1];
    const total = parseInt(m[2], 10);
    let bn = 0;
    for (const T of techs) for (const S of stages) {
      const c = choice(cur, T, S);
      if ((fam === 'Secure' && c === 'Secure') || (fam === 'Partner' && c === 'Partner') ||
          (fam === 'Compete' && ['Preserve', 'Catch Up'].includes(c) && S !== 'Deployment')) bn++;
    }
    quadCounts.push(`${cur} ${fam} memo ${total} bundle ${bn}${total !== bn ? '  DIFF' : ''}`);
    if (total !== bn) problems.push(`quad count | ${quadF} | ${cur} ${fam} | memo ${total} | bundle ${bn}`);
    for (const item of m[3].split(/; (?:and )?/)) {
      const it = item.replace(/\. \[\d+\]$/, '').replace(/^and /, '');
      const mm = it.match(/^(Batteries|Coal|Electric Grid|Electric Vehicles|Gas|Geothermal|Green Hydrogen|Nuclear|Oil|Solar|Wind) (extraction|refining|components|assembly|deployment|recovery)(?: \(([^)]*)\))?/);
      if (!mm) continue;
      const S = mm[2][0].toUpperCase() + mm[2].slice(1);
      cmp(quadF, cur, mm[1], S, fam === 'Compete' ? (CH[mm[3]] ?? 'Compete') : fam, it);
    }
  }
}

// ---- Pair memos: need codes of the position grids
const thr = meta.thresholds;
let gridChecked = 0;
for (const v of Object.values(pman.pairs ?? {})) {
  const A = v.country_a;
  const B = v.country_b;
  for (const line of readFileSync(`${D}/partnerships/${v.md}`, 'utf8').split('\n')) {
    const r = line.match(/^\| (Batteries|Coal|Electric Grid|Electric Vehicles|Gas|Geothermal|Green Hydrogen|Nuclear|Oil|Solar|Wind) \|((?: [SMW-]\/[HL-] · [SMW-]\/[HL-] \|){6})\s*$/);
    if (!r) continue;
    const T = r[1];
    r[2].split('|').map((s) => s.trim()).filter(Boolean).forEach((cc, si) => {
      const S = stages[si];
      cc.split(' · ').forEach((code, side) => {
        const I = side === 0 ? A : B;
        const i = idx.get(`${I}|${T}|${S}`);
        if (i == null) return;
        const nd = code.split('/')[1];
        const need = cells.need[i];
        if (nd === '-' || need == null) return;
        gridChecked++;
        const bl = need >= (S === 'Deployment' ? thr.deployment : thr.need) ? 'H' : 'L';
        if (bl !== nd) problems.push(`need code | ${v.md} | ${I} ${T} ${S} | memo ${nd} | bundle ${need}`);
      });
    });
  }
}

console.log(`posture bundle ${pm.git_commit} (${pm.created}), ${D}`);
console.log('BASIS'); basis.forEach((s) => console.log(' ', s));
console.log('FIGURE 1 COUNTS (Secure/Preserve/Catch Up/Partner/Watch/High/Medium/Low deployment priority/n.a.)'); fig1.forEach((s) => console.log(' ', s));
console.log('QUAD FAMILY COUNTS'); quadCounts.forEach((s) => console.log(' ', s));
console.log(`stated decisions checked ${checked}; pair need codes checked ${gridChecked}`);
console.log(`stale legacy briefs not checked (hidden in the Explorer): ${stale.length} (${stale.join(' ')})`);
console.log(`problems ${problems.length}`);
problems.forEach((s) => console.log(' ', s));
process.exit(problems.length ? 1 : 0);
