// Tests of the rapid-fire statements (qc/rapidFire.ts, review/manifest.ts validateRapidFireFile, data/store.ts
// rapidFire()): an assertion is resolved from the bundles with a basis written from their values; a false assertion,
// a statement on a review case's subject (a cell, a product inside a case's compact, a pair in either order), a
// statement over 140 characters, a model word, a banned word or a bare acronym stop the build; the build is
// deterministic and hashed; the validator rejects a tampered file. On the shipped bundles: config/review/rapid_fire.yml
// builds with no error, keeps the designed mix, and public/data/review/rapid_fire.json is exactly what it builds.

import { createHash } from 'node:crypto';
import { existsSync, readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { parse } from 'yaml';
import { describe, expect, it } from 'vitest';
import { bareAcronymsInText } from '../../components/testing/acronyms.ts';
import { AVOID_RE } from '../../content/vocabulary.ts';
import { validateRapidFireFile } from './rapidFireValidate.ts';
import type { CaseDefinition, RapidFireFile, RapidFireStatement } from '../model.ts';
import { checkRapidFireFile, memoryReviewSource, ReviewStore } from '../data/store.ts';
import { HAVE_REAL, loadReal, mkAibDoc, mkDecoded, mkNode, mkPosture, triageTrace } from './__tests__/fixtures.ts';
import {
  AGGREGATE_METRICS, assertionHolds, plainWords, bareAcronyms, buildRapidFire, caseOverlaps, explorerPathOf, RAPID_FIRE_SCHEMA, rapidFireTextErrors, resolveAssertion, secureAnalogues,
  setSha256, snapshotContextOf, statementSha256, subjectIdsOfStatement, type RapidFireAuthored,
} from './rapidFire.ts';
import { runShippedQc } from './run.ts';

// ---- a synthetic release ---------------------------------------------------------------------------------------------

function release() {
  const p = mkPosture([
    { iso3: 'USA', tech: 'Solar', stage: 'Components', choice: 'watch', need: 0.21, prize: 0.59, cp: 0.91, share: 0.08, pathway: 'yes', trace: triageTrace({ need: 0.21, prize: 0.59, cp: 0.91, pos: 'high', choice: 'watch' }) },
    { iso3: 'JPN', tech: 'Batteries', stage: 'Refining', choice: 'catch_up', need: 0.8, prize: 0.8, cp: 0.5, share: 0.02, pathway: 'yes', trace: triageTrace({ need: 0.8, prize: 0.8, cp: 0.5, pos: 'not_top_quarter', pathway: 'yes', choice: 'catch_up' }) },
    { iso3: 'KOR', tech: 'Batteries', stage: 'Components', choice: 'preserve', need: 0.5, prize: 0.8, cp: 0.8, share: 0.06, trace: triageTrace({ need: 0.5, prize: 0.8, cp: 0.8, pos: 'high', choice: 'preserve' }) },
    { iso3: 'DEU', tech: 'Solar', stage: 'Components', choice: 'not_assessed', need: null, prize: null },
  ]);
  p.details.USA.country = 'United States';
  p.details.JPN.country = 'Japan';
  p.details.KOR.country = 'South Korea';
  p.details.DEU.country = 'Germany';
  const doc = mkAibDoc([mkNode({ id: 'magnets' }), mkNode({ id: 'motors', cls: 'LOW INTERVENTION' })], {
    strategic: { compacts: [{ id: 'SC-MAG', name: 'Magnets', steps: [{ order: 1, label: 'Magnets', nodes: ['magnets', 'motors'], functions: ['magnets', 'motors'] }], scenarios: {} }], theses: [], countries: [], compactRoles: [], workstreams: [], roleDefs: [], scenarios: [] },
  });
  const d = mkDecoded({ posture: p, aib: doc });
  d.files = ['posture/manifest.json', 'aib/manifest.json'].map((file) => ({ file, sha256: createHash('sha256').update(file).digest('hex'), created: null, git_commit: null }));
  return d;
}

const st = (o: Partial<RapidFireAuthored> & Pick<RapidFireAuthored, 'id'>): RapidFireAuthored => ({
  text: 'The United States does not need to make solar wafers and cells at home.',
  product: 'country',
  polarity: 'restraint',
  assertion: { kind: 'posture_cell', key: { iso3: 'USA', tech: 'Solar', stage: 'Components' }, field: 'choice', equals: 'watch' },
  ...o,
});
const caseOf = (case_id: string, kind: CaseDefinition['kind'], key: CaseDefinition['key']) => ({ case_id, kind, key });
const CASES = [caseOf('CASE_001', 'posture_cell', { iso3: 'KOR', tech: 'Batteries', stage: 'Components' }), caseOf('CASE_002', 'aib_node', { node: 'magnets', scenario: 'decoupling' })];

const build = (statements: RapidFireAuthored[], cases = CASES) => buildRapidFire({ authored: { statements }, decoded: release(), cases, releaseId: 'rel-000000000001', builtAt: '2026-11-21T00:00:00Z' });

describe('resolveAssertion and buildRapidFire', () => {
  it('resolves a posture cell from the bundle, with a basis written from its values and a deep link', () => {
    const r = build([st({ id: 'RF_001' })]);
    expect(r.errors).toEqual([]);
    const s = r.file!.statements[0];
    expect(s).toMatchObject({ observed: 'watch', explorer_path: '/countries/USA?node=Solar|Components', subject_label: 'United States, solar, component manufacturing' });
    expect(s.basis).toMatch(/^Explorer call: Watch/);
    expect(s.basis).toContain('supply-chain vulnerability 0.21 (bar 0.67)');
    expect(s.basis).toContain('holds 8.0% of world supply');
    expect(s.bundle_stamps).toEqual({ 'posture/manifest.json': createHash('sha256').update('posture/manifest.json').digest('hex') });
    expect(s.statement_sha256).toBe(statementSha256(s));
    expect(r.file!.set_sha256).toBe(setSha256(r.file!.statements));
  });

  it('fails when the assertion is false for the release, or the subject is not in it', () => {
    const r = build([
      st({ id: 'RF_001', assertion: { kind: 'posture_cell', key: { iso3: 'USA', tech: 'Solar', stage: 'Components' }, field: 'choice', equals: 'secure' } }),
      st({ id: 'RF_002', text: 'Germany should do something about solar cells.', assertion: { kind: 'posture_cell', key: { iso3: 'FRA', tech: 'Solar', stage: 'Components' }, field: 'choice', equals: 'watch' } }),
    ]);
    expect(r.file).toBeNull();
    expect(r.errors.join('\n')).toMatch(/RF_001: the assertion is false for this release: choice is "watch", expected "secure"/);
    expect(r.errors.join('\n')).toMatch(/RF_002: posture_cell .* is not in this release/);
  });

  it('refuses a statement on the subject of any review case (blind-first)', () => {
    const r = build([
      st({ id: 'RF_001', text: 'South Korea should keep its battery component industry.', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'KOR', tech: 'Batteries', stage: 'Components' }, field: 'choice', equals: 'preserve' } }),
    ]);
    expect(r.errors.join('\n')).toMatch(/RF_001: concerns the subject of review case CASE_001/);
  });

  it('checks the wording: length, model words, banned words, bare acronyms, the full stop, duplicates and the product', () => {
    expect(rapidFireTextErrors(`${'x'.repeat(141)}.`, 'statement').join()).toMatch(/142 characters/);
    expect(rapidFireTextErrors('Japan has a high prize in batteries.', 'statement').join()).toMatch(/model word "prize"/);
    expect(rapidFireTextErrors('Japan should leverage its battery base.', 'statement').join()).toMatch(/banned word/);
    expect(rapidFireTextErrors('Japan should build EV plants.', 'statement').join()).toMatch(/bare acronym "EV"/);
    expect(rapidFireTextErrors('Japan should build plants', 'statement').join()).toMatch(/full stop/);
    expect(rapidFireTextErrors('In the decoupling case Japan should Catch Up.', 'statement').join()).toMatch(/decoupling.*Catch Up|Catch Up.*decoupling/s);
    expect(rapidFireTextErrors('The allied economies would lose US$5.0bn of supply (Herfindahl-Hirschman Index (HHI) 0.4).', 'basis')).toEqual([]);
    expect(bareAcronyms('The EU and the UN, US$5bn, 3 GW, NATO and G7')).toEqual([]);
    // the export's compact statements are paraphrased in plain words in a basis, never quoted with its jargon
    expect(plainWords('Monitor: no intervention class reaches the materiality floor; the model could not test 2 nodes')).toBe('no kind of action reaches the bar for joint action; the analysis could not test 2 products');
    const r = build([
      st({ id: 'RF_001' }),
      st({ id: 'RF_001', text: 'The United States does not need to make solar wafers and cells at home.' }),
      st({ id: 'RF_003', text: 'A different claim about the United States and solar cells.', product: 'sector' }),
    ]);
    const all = r.errors.join('\n');
    expect(all).toMatch(/RF_001: id used more than once/);
    expect(all).toMatch(/the same statement as RF_001/);
    expect(all).toMatch(/RF_003: product: sector, but a posture_cell statement belongs to country/);
  });

  it('computes an aggregate over the bundle', () => {
    const r = build([
      st({ id: 'RF_001', text: 'Most supply-chain steps need no special industrial policy.', product: 'framework', assertion: { kind: 'aggregate', key: null, field: 'share_watch_of_assessed_supply_cells', at_least: 0.3 } }),
    ]);
    expect(r.errors).toEqual([]);
    const s = r.file!.statements[0];
    expect(s.observed).toBe(0.3333); // 1 watch of 3 assessed cells (the fourth is not assessed)
    expect(s.basis).toMatch(/^Of the 3 calls the Explorer makes .* 1 \(33\.3%\) are Watch/);
    expect(s.basis.split(/(?<=\.)\s+(?=[A-Z])/)).toHaveLength(2);
    expect(s.explorer_path).toBe('/countries');
    expect(Object.keys(AGGREGATE_METRICS).length).toBeGreaterThanOrEqual(5);
  });

  it('is deterministic, and a changed statement changes its hash and the set hash', () => {
    const a = build([st({ id: 'RF_001' }), st({ id: 'RF_002', text: 'Japan has a credible base to build up battery refining.', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'JPN', tech: 'Batteries', stage: 'Refining' }, field: 'choice', equals: 'catch_up' } })]);
    const b = build([st({ id: 'RF_002', text: 'Japan has a credible base to build up battery refining.', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'JPN', tech: 'Batteries', stage: 'Refining' }, field: 'choice', equals: 'catch_up' } }), st({ id: 'RF_001' })]);
    expect(JSON.stringify(a.file)).toBe(JSON.stringify(b.file));
    expect(a.file!.statements.map((s) => s.id)).toEqual(['RF_001', 'RF_002']);
    const c = build([st({ id: 'RF_001', text: 'The United States need not make solar wafers and cells at home.' }), st({ id: 'RF_002', text: 'Japan has a credible base to build up battery refining.', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'JPN', tech: 'Batteries', stage: 'Refining' }, field: 'choice', equals: 'catch_up' } })]);
    expect(c.file!.statements[0].statement_sha256).not.toBe(a.file!.statements[0].statement_sha256);
    expect(c.file!.statements[1].statement_sha256).toBe(a.file!.statements[1].statement_sha256);
    expect(c.file!.set_sha256).not.toBe(a.file!.set_sha256);
  });
});

describe('subjects and overlaps', () => {
  const doc = release().aib!.doc;
  it('expands a compact to its products on both sides, and a pair in either order', () => {
    expect(subjectIdsOfStatement({ kind: 'compact', key: { sid: 'SC-MAG', scenario: 'managed' } }, doc)).toEqual(['compact:SC-MAG', 'node:magnets', 'node:motors']);
    // a compact statement collides with a node case on one of its products (CASE_002: magnets)
    expect(caseOverlaps({ kind: 'sector_chain', key: { sid: 'SC-MAG', scenario: 'managed' } }, CASES, doc)).toEqual(['CASE_002 (node:magnets)']);
    // a node statement collides with a compact case holding it, in any scenario
    expect(caseOverlaps({ kind: 'aib_node', key: { node: 'motors', scenario: 'managed' } }, [caseOf('CASE_009', 'compact', { sid: 'SC-MAG', scenario: 'decoupling' })], doc)).toEqual(['CASE_009 (node:motors)']);
    expect(caseOverlaps({ kind: 'partnership', key: { pair: 'JPN_USA' } }, [caseOf('CASE_021', 'partnership', { pair: 'USA_JPN' })], doc)).toEqual(['CASE_021 (pair:JPN|USA)']);
    // a technology-wide case covers every cell of the technology
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'USA', tech: 'Solar', stage: 'Assembly' } }, [caseOf('CASE_030', 'sector', { tech: 'Solar' })], doc)).toEqual(['CASE_030 (tech:Solar)']);
    expect(caseOverlaps({ kind: 'aggregate', key: null }, CASES, doc)).toEqual([]);
    // a producing-step case covers the same technology and step in every country; deployment need is national
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'USA', tech: 'Batteries', stage: 'Components' } }, CASES, doc)).toEqual(['CASE_001 (tech:Batteries|Components)']);
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'USA', tech: 'Batteries', stage: 'Refining' } }, CASES, doc)).toEqual([]);
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'USA', tech: 'Nuclear', stage: 'Deployment' } }, [caseOf('CASE_012', 'posture_cell', { iso3: 'DEU', tech: 'Nuclear', stage: 'Deployment' })], doc)).toEqual([]);
  });

  it('a product case covers the technology-and-step cells its product is (node.yfCells), in every country', () => {
    const d = mkAibDoc([mkNode({ id: 'polysilicon', yfCells: ['solar-refining', 'semiconductors-refining'] }), mkNode({ id: 'wafers' })]);
    const poly = [caseOf('CASE_015', 'aib_node', { node: 'polysilicon', scenario: 'decoupling' })];
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'IND', tech: 'Solar', stage: 'Refining' } }, poly, d)).toEqual(['CASE_015 (yfcell:solar-refining)']);
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'IND', tech: 'Electric Vehicles', stage: 'Refining' } }, [caseOf('CASE_016', 'aib_node', { node: 'x', scenario: 'managed' })], mkAibDoc([mkNode({ id: 'x', yfCells: ['electric-vehicles-refining'] })]))).toEqual(['CASE_016 (yfcell:electric-vehicles-refining)']);
    // another step of the same technology, and a product without the cell map, stay allowed
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'IND', tech: 'Solar', stage: 'Extraction' } }, poly, d)).toEqual([]);
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'IND', tech: 'Solar', stage: 'Refining' } }, [caseOf('CASE_017', 'aib_node', { node: 'wafers', scenario: 'decoupling' })], d)).toEqual([]);
  });

  it('writes the Explorer route of each kind', () => {
    const b = release();
    expect(explorerPathOf({ kind: 'posture_cell', key: { iso3: 'JPN', tech: 'Electric Vehicles', stage: 'Refining' }, field: 'choice' }, b)).toBe('/countries/JPN?node=Electric%20Vehicles|Refining');
    expect(explorerPathOf({ kind: 'aib_node', key: { node: 'magnets', scenario: 'decoupling' }, field: 'class' }, b)).toBe('/compacts/workstreams?scn=decoupling#nodes');
    expect(explorerPathOf({ kind: 'aib_node', key: { node: 'magnets', scenario: 'managed' }, field: 'class' }, b)).toBe('/aib/diversification');
    expect(explorerPathOf({ kind: 'compact', key: { sid: 'SC-MAG', scenario: 'managed' }, field: 'decision' }, b)).toBe('/compacts/s/SC-MAG');
    expect(explorerPathOf({ kind: 'sector_chain', key: { sid: 'SC-MAG', scenario: 'decoupling' }, field: 'lead_stage' }, b)).toBe('/compacts/s/SC-MAG?scn=decoupling');
    expect(explorerPathOf({ kind: 'compact', key: { sid: 'AIB-C30', scenario: 'decoupling' }, field: 'decision' }, b)).toBe('/compacts/AIB-C30?scn=decoupling');
    expect(explorerPathOf({ kind: 'partnership', key: { pair: 'GBR_NOR' }, field: 'state' }, b)).toBe('/aib/partnerships?country=GBR&partner=NOR');
  });

  it('assertionHolds: equality and inclusive bounds', () => {
    expect(assertionHolds({ equals: 'watch' }, 'watch')).toBe(true);
    expect(assertionHolds({ equals: 'watch' }, 'partner')).toBe(false);
    expect(assertionHolds({ at_least: 0.5 }, 0.5)).toBe(true);
    expect(assertionHolds({ at_most: 0.0333 }, 0.04)).toBe(false);
    expect(assertionHolds({ at_least: 0.5 }, '0.6')).toBe(false);
    expect(assertionHolds({}, 'x')).toBe(false);
  });
});

describe('validateRapidFireFile and the store', () => {
  const good = (): RapidFireFile => structuredClone(build([st({ id: 'RF_001' }), st({ id: 'RF_002', text: 'Japan has a credible base to build up battery refining.', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'JPN', tech: 'Batteries', stage: 'Refining' }, field: 'choice', equals: 'catch_up' } })]).file!);
  const rehash = (f: RapidFireFile): RapidFireFile => {
    for (const s of f.statements) s.statement_sha256 = statementSha256(s);
    f.set_sha256 = setSha256(f.statements);
    return f;
  };

  it('accepts the built file', () => {
    expect(validateRapidFireFile(good(), { cases: CASES })).toMatchObject({ ok: true, errors: [] });
    expect(checkRapidFireFile(good())).toEqual([]);
  });

  it('rejects a statement over 140 characters, a duplicate id, a case-subject overlap and a bad hash', () => {
    const long = good();
    long.statements[0].text = `The United States ${'really '.repeat(20)}does not need solar plants.`;
    expect(validateRapidFireFile(rehash(long)).errors.join()).toMatch(/characters \(at most 140\)/);

    const dup = good();
    dup.statements[1].id = 'RF_001';
    expect(validateRapidFireFile(rehash(dup)).errors.join()).toMatch(/id RF_001: used more than once/);

    const overlap = good();
    overlap.statements[1].assertion = { kind: 'posture_cell', key: { iso3: 'KOR', tech: 'Batteries', stage: 'Components' }, field: 'choice', equals: 'catch_up' };
    expect(validateRapidFireFile(rehash(overlap), { cases: CASES }).errors.join()).toMatch(/RF_002: concerns the subject of review case CASE_001/);

    const tampered = good();
    tampered.statements[0].basis = 'Explorer call: Secure.';
    const e = validateRapidFireFile(tampered).errors.join('\n');
    expect(e).toMatch(/RF_001.statement_sha256: does not match/);
    const badSet = good();
    badSet.set_sha256 = 'a'.repeat(64);
    expect(validateRapidFireFile(badSet).errors.join()).toMatch(/set_sha256: does not match/);

    const falseObs = good();
    falseObs.statements[0].observed = 'secure';
    expect(validateRapidFireFile(rehash(falseObs)).errors.join()).toMatch(/does not satisfy the assertion/);
    expect(validateRapidFireFile({ ...good(), schema: 'x' }).errors.join()).toMatch(/schema: expected aibx-review-rapid-fire/);
  });

  it('the store loads rapid_fire.json and refuses a malformed one', async () => {
    const rs = new ReviewStore(memoryReviewSource({ 'rapid_fire.json': good() }));
    expect((await rs.rapidFire()).statements).toHaveLength(2);
    expect(rs.calls).toEqual(['rapid_fire.json']);
    const bad = new ReviewStore(memoryReviewSource({ 'rapid_fire.json': { schema: RAPID_FIRE_SCHEMA, set_sha256: 'x', statements: [] } }));
    await expect(bad.rapidFire()).rejects.toMatchObject({ code: 'CONTRACT' });
    const none = new ReviewStore(memoryReviewSource({}));
    await expect(none.rapidFire()).rejects.toMatchObject({ code: 'NETWORK' });
  });
});

// ---- the shipped set on the shipped bundles ---------------------------------------------------------------------------

const REPO = fileURLToPath(new URL('../../../../', import.meta.url));
const YML = `${REPO}config/review/rapid_fire.yml`;
const SHIPPED = `${REPO}dashboard/public/data/review/rapid_fire.json`;

describe.skipIf(!HAVE_REAL || !existsSync(YML))('config/review/rapid_fire.yml on the shipped bundles', () => {
  const { decoded } = HAVE_REAL ? loadReal() : ({} as ReturnType<typeof loadReal>);
  const cases = (parse(readFileSync(`${REPO}config/review/review_cases.yml`, 'utf8')) as { cases: CaseDefinition[] }).cases;
  const authored = parse(readFileSync(YML, 'utf8')) as { statements: RapidFireAuthored[] };
  const run = runShippedQc({ decoded, releaseId: null, golden: null });
  const built = buildRapidFire({ authored, decoded, cases, releaseId: 'rel-9c8f1877b5c6', builtAt: '2026-11-21T00:00:00Z', ctx: snapshotContextOf(run) });

  it('builds with no error: every assertion holds, no statement touches a case subject', () => {
    expect(built.errors).toEqual([]);
    expect(validateRapidFireFile(built.file, { cases, doc: decoded.aib?.doc ?? null }).errors).toEqual([]);
  });

  it('blind-first on the real catalogue: near-duplicates of a case fail the build (the reviewed first draft)', () => {
    // statements of the first draft that the strict rule refuses: a producing step shared with a case in another
    // country (Solar Components has one prize in every economy; CASE_005/CASE_006 hide it until the reveal), a pair
    // whose priority compacts are case subjects (SC-GRID; SC-INDUSTRY holds the graphite-electrodes case product)
    const draft: RapidFireAuthored[] = [
      { id: 'RF_901', text: 'The United States does not need to make solar wafers and cells at home.', product: 'country', polarity: 'restraint', assertion: { kind: 'posture_cell', key: { iso3: 'USA', tech: 'Solar', stage: 'Components' }, field: 'choice', equals: 'watch' } },
      { id: 'RF_902', text: 'The Netherlands should build up solar module making.', product: 'country', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'NLD', tech: 'Solar', stage: 'Assembly' }, field: 'choice', equals: 'catch_up' } },
      { id: 'RF_903', text: 'The United States and South Korea should lead with grid equipment, wind and chips.', product: 'partnership', polarity: 'action', assertion: { kind: 'partnership', key: { pair: 'USA_KOR' }, field: 'priority_compacts', equals: 'SC-GRID;SC-WIND;SC-SEMIS' } },
      { id: 'RF_904', text: 'The United States and Saudi Arabia should centre on industrial electrification and wind.', product: 'partnership', polarity: 'action', assertion: { kind: 'partnership', key: { pair: 'USA_SAU' }, field: 'priority_compacts', equals: 'SC-INDUSTRY;SC-WIND' } },
      { id: 'RF_905', text: 'The United Kingdom and Norway need only a narrow partnership on trade and backup supply.', product: 'partnership', polarity: 'restraint', assertion: { kind: 'partnership', key: { pair: 'GBR_NOR' }, field: 'logic', equals: 'trade;resilience / second sourcing' } },
      { id: 'RF_906', text: 'India should keep and strengthen its polysilicon refining rather than leave it to partners.', product: 'country', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'IND', tech: 'Solar', stage: 'Refining' }, field: 'choice', equals: 'preserve' } },
    ];
    const r = buildRapidFire({ authored: { statements: draft }, decoded, cases, releaseId: 'rel-9c8f1877b5c6', builtAt: '2026-11-21T00:00:00Z', ctx: snapshotContextOf(run) });
    const all = r.errors.join('\n');
    expect(r.file).toBeNull();
    expect(all).toMatch(/RF_901: concerns the subject of review case CASE_005 \(tech:Solar\|Components\)/);
    expect(all).toMatch(/RF_901: concerns the subject of review case CASE_006/);
    expect(all).toMatch(/RF_902: concerns the subject of review case CASE_007 \(tech:Solar\|Assembly\)/);
    expect(all).toMatch(/RF_903: concerns the subject of review case \w+ \(compact:SC-GRID\)/);
    expect(all).toMatch(/RF_904: concerns the subject of review case \w+ \(node:graphite-electrodes\)/);
    expect(all).toMatch(/RF_905: concerns the subject of review case \w+ \(compact:SC-BATTERIES\)/);
    // the polysilicon product case covers Solar Refining in every country (the same product under another name)
    expect(all).toMatch(/RF_906: concerns the subject of review case \w+ \(yfcell:solar-refining\)/);
    // deployment need is national: the same technology at deployment in another country is allowed
    expect(caseOverlaps({ kind: 'posture_cell', key: { iso3: 'DEU', tech: 'Nuclear', stage: 'Deployment' } }, cases, decoded.aib?.doc ?? null)).toEqual([]);
  });

  it('keeps the designed mix: 29 statements (RF_008 and RF_003 retired, RF_034 added), every product, at least 10 calling for restraint', () => {
    const s = built.file!.statements;
    expect(s).toHaveLength(29);
    const by = (p: string) => s.filter((x) => x.product === p).length;
    expect(by('country')).toBeGreaterThanOrEqual(8);
    expect(by('sector')).toBeGreaterThanOrEqual(5);
    expect(by('partnership')).toBeGreaterThanOrEqual(3);
    expect(by('compact')).toBeGreaterThanOrEqual(3);
    expect(by('framework')).toBeGreaterThanOrEqual(4);
    expect(s.filter((x) => x.polarity === 'restraint').length).toBeGreaterThanOrEqual(10);
    expect(s.some((x) => x.assertion.kind === 'posture_cell' && x.assertion.key?.iso3 === 'USA')).toBe(true);
    // both stresses among the sector statements
    const scn = new Set(s.filter((x) => x.product === 'sector').map((x) => x.assertion.key?.scenario));
    expect([...scn].sort()).toEqual(['decoupling', 'managed']);
  });

  it('reads plainly: no bare acronym (the app-wide checker too), no banned word, short sentences', () => {
    for (const x of built.file!.statements) {
      for (const t of [x.text, x.basis, x.subject_label]) {
        expect(bareAcronymsInText(t), `${x.id}: ${t}`).toEqual([]);
        expect(AVOID_RE.test(t), `${x.id}: ${t}`).toBe(false);
      }
      expect(x.text.length).toBeLessThanOrEqual(140);
      expect(x.basis.split(/(?<=\.)\s+(?=[A-Z])/).length, `${x.id}: ${x.basis}`).toBeLessThanOrEqual(2);
      expect(x.basis).toMatch(/\d/);
    }
  });

  it('blind-first by analogy (rapid fire comes first): no Secure statement at the stage of a Secure case; RF_008 stays retired', () => {
    // RF_008 (Germany's gas supply, Secure as a risk to the whole energy system) mirrored CASE_010 (Belgium's crude oil,
    // Secure by the same route at the same stage): the build now refuses it
    const rf008: RapidFireAuthored = { id: 'RF_908', text: 'Germany must treat its gas supply as an acute vulnerability to protect, not leave it to the market.', product: 'country', polarity: 'action', assertion: { kind: 'posture_cell', key: { iso3: 'DEU', tech: 'Gas', stage: 'Extraction' }, field: 'choice', equals: 'secure' } };
    const r = buildRapidFire({ authored: { statements: [rf008] }, decoded, cases, releaseId: 'rel-9c8f1877b5c6', builtAt: '2026-11-21T00:00:00Z', ctx: snapshotContextOf(run) });
    expect(r.file).toBeNull();
    expect(r.errors.join(' | ')).toMatch(/RF_908: a Secure call at the same stage as review case CASE_010 \(BEL Oil Extraction\)/);
    // refining: the three Secure refining cases (Japan, the United States, South Korea)
    const refining = secureAnalogues({ kind: 'posture_cell', key: { iso3: 'DEU', tech: 'Gas', stage: 'Refining' } }, 'secure', cases, decoded);
    expect(refining.map((x) => x.slice(0, 8)).sort()).toEqual(['CASE_002', 'CASE_004', 'CASE_009']);
    // not Secure, or a stage with no Secure case: allowed
    expect(secureAnalogues({ kind: 'posture_cell', key: { iso3: 'DEU', tech: 'Gas', stage: 'Extraction' } }, 'watch', cases, decoded)).toEqual([]);
    expect(secureAnalogues({ kind: 'posture_cell', key: { iso3: 'OMN', tech: 'Electric Grid', stage: 'Assembly' } }, 'secure', cases, decoded)).toEqual([]);
    // the shipped set has no Secure country statement left at extraction or refining
    for (const x of built.file!.statements) expect(secureAnalogues(x.assertion, x.observed, cases, decoded), x.id).toEqual([]);
  });

  it('blind-first in the basis (rapid fire comes first): no supply pattern for a whole-energy-system Secure call, no lead-stage rule unless the statement is about the lead stage', () => {
    const s = built.file!.statements;
    // a whole-energy-system Secure call (as RF_008 was) gives the route and the own share of world supply only
    const sys = resolveAssertion({ kind: 'posture_cell', key: { iso3: 'DEU', tech: 'Gas', stage: 'Extraction' }, field: 'choice', equals: 'secure' }, decoded, snapshotContextOf(run));
    expect(sys.observed).toBe('secure');
    expect(sys.basis).toMatch(/^Explorer call: Secure .*a risk to the whole energy system/);
    expect(sys.basis).toMatch(/holds [\d.]+% of world supply/);
    expect(sys.basis).not.toMatch(/largest supplier|first partner/);
    // other calls keep their supply context
    // (RF_003, the example here until it was retired on 2026-12-11)
    const supplyCalls = s.filter((x) => x.assertion.kind === 'posture_cell' && (x.assertion.key as { stage?: string } | null)?.stage !== 'Deployment' && x.observed !== 'secure');
    expect(supplyCalls.some((x) => x.basis.includes('largest supplier'))).toBe(true);
    for (const x of s.filter((y) => y.assertion.kind === 'sector_chain' && y.assertion.field !== 'lead_stage')) expect(x.basis, x.id).not.toMatch(/lead mission/);
    expect(s.find((x) => x.id === 'RF_016')!.basis).toMatch(/Explorer call: allied action at component manufacturing and final assembly & equipment\.$/);
  });

  it('links each statement to an Explorer route that exists', () => {
    const routes = [/^\/countries\/[A-Z]{3}\?node=[^|]+\|[A-Za-z]+$/, /^\/compacts\/(AIB-C\d{2}|workstreams)(\?scn=decoupling)?#nodes$/, /^\/compacts\/s\/SC-[A-Z]+(\?scn=decoupling)?$/, /^\/compacts\/AIB-C\d{2}(\?scn=decoupling)?$/, /^\/aib\/diversification$/, /^\/aib\/partnerships\?country=[A-Z]{3}&partner=[A-Z]{3}$/, /^\/aib(\?scn=decoupling)?$/, /^\/countries$/];
    for (const x of built.file!.statements) expect(routes.some((re) => re.test(x.explorer_path)), `${x.id}: ${x.explorer_path}`).toBe(true);
    for (const x of built.file!.statements.filter((y) => y.assertion.kind === 'aib_node' && y.assertion.key?.scenario === 'decoupling')) {
      const n = decoded.aib!.doc.nodes.find((y) => y.id === x.assertion.key?.node)!;
      expect(x.explorer_path).toBe(n.compact ? `/compacts/${n.compact}?scn=decoupling#nodes` : '/compacts/workstreams?scn=decoupling#nodes');
    }
  });

  it('every statement resolves to its own observed value again (no drift between resolver and file)', () => {
    for (const x of built.file!.statements) expect(resolveAssertion(x.assertion, decoded, snapshotContextOf(run)).observed, x.id).toEqual(x.observed);
  });

  it.skipIf(!existsSync(SHIPPED))('public/data/review/rapid_fire.json is exactly what the YAML builds, and the manifest lists it', () => {
    const text = readFileSync(SHIPPED, 'utf8');
    const shipped = JSON.parse(text) as RapidFireFile;
    expect(shipped.statements).toEqual(built.file!.statements as RapidFireStatement[]);
    expect(shipped.set_sha256).toBe(built.file!.set_sha256);
    expect(validateRapidFireFile(shipped, { cases, doc: decoded.aib?.doc ?? null }).errors).toEqual([]);
    const m = JSON.parse(readFileSync(`${REPO}dashboard/public/data/review/manifest.json`, 'utf8')) as { files: { file: string; sha256: string }[] };
    expect(m.files.find((f) => f.file === 'rapid_fire.json')?.sha256).toBe(createHash('sha256').update(text, 'utf8').digest('hex'));
  });
});
