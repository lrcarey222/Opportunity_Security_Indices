// The rapid-fire statements (docs/QC_SYSTEM_DESIGN.md; model.ts "Rapid fire"): about 30 short, sharp claims, each
// a conclusion the shipped Explorer draws, which a reviewer rates from strongly disagree to strongly agree. They are
// authored in config/review/rapid_fire.yml, each bound to an assertion the build checks against the decoded shipped
// bundles; this module resolves the assertions and writes public/data/review/rapid_fire.json (RapidFireFile).
//
// For every statement:
//   - the assertion is resolved with the case snapshot builder (qc/snapshot.ts buildCaseSnapshot: the same reading
//     of the bundles a review case gets) for posture cells, AIB nodes, compacts and sector chains; partnership
//     statements read the bilateral relationship thesis (partnerships/thesis.ts pairThesis, the Explorer's own
//     derivation); aggregate statements read one of the named metrics below (counts and shares over the bundles);
//   - `observed` is the value found, and the build fails when the assertion does not hold for this release;
//   - `basis` (one or two sentences, shown to the reviewer only after the round) is generated from the bundle
//     values, so it cannot drift from the data;
//   - `explorer_path` is the Explorer deep link of the claim (the route patterns of config/review/review_cases.yml);
//   - `bundle_stamps` maps each bundle file the statement was checked against to its sha256;
//   - `statement_sha256` = sha256 of canonicalJson(the statement without it); the file's `set_sha256` = sha256 of
//     canonicalJson(the list of statement_sha256 values in id order). The page seeds each reviewer's order with it.
// Blind-first: no statement may concern the subject of any review case, in any scenario. Subjects are compared as
// ids (subjectIdsOfStatement / subjectIdsOfCase): a posture cell, an AIB node, a compact or sector chain together
// with every product (node) in it, a partnership pair in either order. A compact or chain statement therefore
// collides with a case on any of its products, and a node statement with a case on the compact that holds it. A
// producing-step case also covers that technology and step in every other country (deployment is national), a
// product case covers the technology-and-step cells its product is (node.yfCells: the polysilicon case covers Solar
// Refining), and a pair statement covers its priority compacts.
// Aggregates touch no single subject. The wording lint (rapidFireTextErrors) reuses the review module's checks:
// content/vocabulary.ts AVOID_RE, the model score field ids of qc/briefLint.ts, the canonical class codes, plus model
// words a statement must not use (prize, percentile, posture, fence ...) and any bare acronym.
// Pure: no IO (dashboard/scripts/review/build-review-data.mjs reads and writes the files).

import { AIB_CLASS_DEFINITION, AIB_CLASS_NAME, AVOID_RE, CHOICE_ACTION, CHOICE_NAME } from '../../content/vocabulary.ts';
import { thesisOf } from '../../aib/derive/strategic.ts';
import { compactTypeInfo } from '../../aib/derive/types.ts';
import type { AibClass, AibDoc, AibStrategicCompactScenario } from '../../aib/contract.ts';
import { proseName } from '../../country/derive/text.ts';
import { DEPLOYMENT_STAGE, STAGE_DISPLAY, SUPPLY_STAGES, type SupplyStage } from '../../lib/stages.ts';
import type { Verb } from '../../posture/contract.ts';
import { pairThesis } from '../../partnerships/thesis.ts';
import {
  CASE_KINDS,
  REVIEW_PRODUCT_OF_KIND,
  type AibScenarioKey,
  type CaseDefinition,
  type CaseKey,
  type CaseKind,
  type CaseSnapshot,
  type RapidFireAssertion,
  type RapidFireFile,
  type RapidFirePolarity,
  type RapidFireProduct,
  type RapidFireStatement,
  type RobustnessRecord,
} from '../model.ts';
import { canonicalJson, sha256HexSync } from '../privacy.ts';
import { isStrategicCompactId, NO_STAGE, STRATEGIC_COMPACT_DECISION_LABEL, strategicCompactDecision } from './answerOptions.ts';
import { MODEL_SCORE_IDS } from './briefLint.ts';
import { cellKey, isObj, type DecodedBundles } from './bundles.ts';
import { shippedChoice } from './choiceRule.ts';
import type { ShippedQcRun } from './run.ts';
import { chainAnalysis } from './sectorChain.ts';
import { buildCaseSnapshot, FACT_IDS, fmtShare, fmtUsd, snapshotFound, type SnapshotContext } from './snapshot.ts';

export const RAPID_FIRE_SCHEMA = 'aibx-review-rapid-fire' as const;
export const RAPID_FIRE_FILE = 'rapid_fire.json';
export const RAPID_FIRE_MAX_CHARS = 140;
export const RF_ID_RE = /^RF_\d{3,}$/;
export const RAPID_FIRE_PRODUCTS: readonly RapidFireProduct[] = ['country', 'sector', 'partnership', 'compact', 'framework'];
export const RAPID_FIRE_POLARITIES: readonly RapidFirePolarity[] = ['action', 'restraint'];
/** The assertion kinds a statement may use ('sector', a technology-wide case kind, has no single conclusion to assert). */
export const RAPID_FIRE_KINDS: readonly (CaseKind | 'aggregate')[] = ['posture_cell', 'aib_node', 'compact', 'sector_chain', 'partnership', 'aggregate'];
/** A set this size is the design target (about 30); outside the band the build warns. */
export const RAPID_FIRE_TARGET = { min: 20, max: 40 } as const;

/** One statement as authored in config/review/rapid_fire.yml (`why_selected` is the author's note: never shipped). */
export interface RapidFireAuthored {
  id: string;
  text: string;
  product: RapidFireProduct;
  polarity: RapidFirePolarity;
  /** optional override of the generated subject label */
  subject_label?: string | null;
  assertion: RapidFireAssertion;
  why_selected?: string | null;
}

const isStr = (x: unknown): x is string => typeof x === 'string' && x.trim().length > 0;
const cap = (s: string): string => (s ? s[0].toUpperCase() + s.slice(1) : s);
const lowerFirst = (s: string): string => (s && !/^[A-Z]{2}/.test(s) ? s[0].toLowerCase() + s.slice(1) : s);
const noStop = (s: string): string => s.replace(/[.\s]+$/, '');
const firstSentence = (s: string): string => s.split(/(?<=\.)\s+/)[0] ?? s;
/** What a class asks for, as the object of "still needs". */
const CLASS_NEED: Partial<Record<AibClass, string>> = { BUILD: 'new capacity', COORDINATE: 'coordinated trade', 'MANAGE SPECIALIZATION': 'managed specialization', 'LOW INTERVENTION': 'little intervention' };
const num2 =(v: number | null | undefined): string => (typeof v === 'number' && Number.isFinite(v) ? v.toFixed(2) : 'not reported');
const shareOr = (v: unknown): string => (typeof v === 'number' && Number.isFinite(v) ? fmtShare(v) : 'not reported');
const usdOr = (v: unknown): string => (typeof v === 'number' && Number.isFinite(v) ? fmtUsd(v) : 'not reported');
const listWords = (xs: readonly string[]): string => (xs.length <= 1 ? (xs[0] ?? '') : `${xs.slice(0, -1).join(', ')} and ${xs[xs.length - 1]}`);

// ---- wording lint ------------------------------------------------------------------------------------------------

/** Acronyms a reviewer is expected to know (content rules: EU, UN, GDP, USD, NATO, G7) and the currency prefix. */
const ALLOWED_CAPS = new Set(['EU', 'UN', 'GDP', 'USD', 'NATO', 'G7', 'GW']);
/** Model words a statement never uses (it states the conclusion as a policy brief would, not the model's terms). */
const STATEMENT_MODEL_WORDS: readonly (readonly [string, RegExp])[] = (
  [
    ['prize', /\bprizes?\b/i],
    ['percentile', /\bpercentiles?\b/i],
    ['posture', /\bpostures?\b/i],
    ['fence', /\bfences?\b/i],
    ['yard', /\byards?\b/i],
    ['node', /\bnodes?\b/i],
    ['scenario', /\bscenarios?\b/i],
    ['score', /\bscores?\b/i],
    ['threshold', /\bthresholds?\b/i],
    ['materiality', /\bmateriality\b/i],
    ['Strategic Need', /\b(strategic|supply-chain|deployment) need\b/i],
    ['Strategic Industrial Value', /\bstrategic industrial value\b/i],
    ['Competitive Position', /\bcompetitive position\b/i],
    ['Managed Interdependence', /\bmanaged interdependence\b/i],
    ['decoupling', /\bdecoupl(?:e|es|ed|ing)\b/i],
    ['the Explorer', /\b(the explorer|the model|the tool|the analysis)\b/i],
    ['Catch Up label', /\bCatch Up\b/],
    ['Low intervention label', /\blow intervention\b/i],
    ['Manage specialization label', /\bmanage speciali[sz]ation\b/i],
    ['Not assessed label', /\bnot assessed\b/i],
  ] as const
).map(([w, re]) => [w, re] as const);
const SNAKE_IDS = MODEL_SCORE_IDS.filter((id) => id.includes('_'));

/** Bare acronyms in a text: runs of two or more capitals (digits allowed) not in ALLOWED_CAPS and not in parentheses
 * ("US$" is a currency prefix, not an acronym: a capital run followed by "$" is skipped). */
export function bareAcronyms(text: string): string[] {
  const out: string[] = [];
  for (const m of text.matchAll(/(?<![\w$-])([A-Z][A-Z0-9]+)(?![\w$-])/g)) {
    const tok = m[1];
    if (ALLOWED_CAPS.has(tok)) continue;
    // an expansion in parentheses right after the full name is allowed ("Herfindahl-Hirschman Index (HHI)")
    const i = m.index ?? 0;
    if (text[i - 1] === '(' && text[i + tok.length] === ')') continue;
    out.push(tok);
  }
  return out;
}

/**
 * The wording problems of a reviewer-facing text. `statement` adds the statement rules (length, model words, no
 * class codes or internal labels); the basis gets the shared checks only (banned words, snake_case model ids, bare
 * acronyms), since it explains the Explorer's call in the Explorer's terms after the rating.
 */
export function rapidFireTextErrors(text: string, kind: 'statement' | 'basis' | 'label'): string[] {
  const e: string[] = [];
  if (!isStr(text)) return ['empty'];
  if (kind === 'statement' && text.length > RAPID_FIRE_MAX_CHARS) e.push(`${text.length} characters (at most ${RAPID_FIRE_MAX_CHARS})`);
  if (text !== text.trim() || /\s{2,}/.test(text)) e.push('stray whitespace');
  if (AVOID_RE.test(text)) e.push('uses a banned word (content/vocabulary.ts AVOID_RE)');
  for (const id of SNAKE_IDS) if (new RegExp(`(^|[^A-Za-z_])${id}([^A-Za-z_]|$)`).test(text)) e.push(`names the model field "${id}"`);
  for (const a of bareAcronyms(text)) e.push(`bare acronym "${a}"`);
  if (kind === 'statement') {
    for (const [w, re] of STATEMENT_MODEL_WORDS) if (re.test(text)) e.push(`uses the model word "${w}"`);
    if (!/[.!?]$/.test(text)) e.push('does not end with a full stop');
  }
  return e;
}

// ---- assertions --------------------------------------------------------------------------------------------------

/** The fields an assertion may check, by kind (the conclusion first). */
export const ASSERTION_FIELDS: Readonly<Record<string, readonly string[]>> = {
  posture_cell: ['choice', 'robustness', ...FACT_IDS.posture_cell.filter((f) => f !== 'choice')],
  aib_node: ['class', 'robustness', ...FACT_IDS.aib_node.filter((f) => f !== 'class')],
  compact: ['decision', ...FACT_IDS.compact.filter((f) => f !== 'decision')],
  sector_chain: ['lead_stage', ...FACT_IDS.sector_chain.filter((f) => f !== 'lead_stage')],
  partnership: ['state', 'priority_compacts', 'logic'],
};

/** True when the observed value satisfies the assertion (equality, or inclusive numeric bounds). */
export function assertionHolds(a: Pick<RapidFireAssertion, 'equals' | 'at_least' | 'at_most'>, observed: unknown): boolean {
  const hasEq = a.equals !== undefined;
  const lo = typeof a.at_least === 'number' ? a.at_least : null;
  const hi = typeof a.at_most === 'number' ? a.at_most : null;
  if (!hasEq && lo === null && hi === null) return false;
  if (hasEq && observed !== a.equals) return false;
  if (lo !== null || hi !== null) {
    if (typeof observed !== 'number' || !Number.isFinite(observed)) return false;
    if (lo !== null && observed < lo) return false;
    if (hi !== null && observed > hi) return false;
  }
  return true;
}

/** Shape problems of an assertion (kind, key, field, a check). */
export function assertionShapeErrors(a: unknown): string[] {
  const e: string[] = [];
  if (!isObj(a)) return ['assertion: an object {kind, key, field, equals | at_least | at_most}'];
  const kind = a.kind as string;
  if (!(RAPID_FIRE_KINDS as readonly string[]).includes(kind)) e.push(`assertion.kind: one of ${RAPID_FIRE_KINDS.join(', ')}`);
  if (kind === 'aggregate') {
    if (a.key !== null && a.key !== undefined) e.push('assertion.key: null for an aggregate');
    if (!isStr(a.field) || !AGGREGATE_METRICS[a.field]) e.push(`assertion.field: one of the aggregate metrics (${Object.keys(AGGREGATE_METRICS).join(', ')})`);
  } else if ((CASE_KINDS as readonly string[]).includes(kind)) {
    if (!isObj(a.key)) e.push('assertion.key: an object');
    else {
      const need: Record<string, string[]> = { posture_cell: ['iso3', 'tech', 'stage'], aib_node: ['node', 'scenario'], compact: ['sid', 'scenario'], sector_chain: ['sid', 'scenario'], partnership: ['pair'] };
      for (const f of need[kind] ?? []) if (!isStr(a.key[f])) e.push(`assertion.key.${f}: required for ${kind}`);
      if (a.key.scenario !== undefined && !['decoupling', 'managed', 'baseline'].includes(String(a.key.scenario))) e.push('assertion.key.scenario: decoupling, managed or baseline');
      if (a.key.pair !== undefined && !/^[A-Z]{3}_[A-Z]{3}$/.test(String(a.key.pair))) e.push('assertion.key.pair: AAA_BBB (ISO3 codes)');
    }
    if (!isStr(a.field) || !(ASSERTION_FIELDS[kind] ?? []).includes(a.field)) e.push(`assertion.field: one of ${(ASSERTION_FIELDS[kind] ?? []).join(', ')}`);
  }
  const hasEq = a.equals !== undefined;
  const hasB = typeof a.at_least === 'number' || typeof a.at_most === 'number';
  if (!hasEq && !hasB) e.push('assertion: equals, at_least or at_most required');
  if (hasEq && !['string', 'number', 'boolean'].includes(typeof a.equals) && a.equals !== null) e.push('assertion.equals: a string, number, boolean or null');
  for (const f of ['at_least', 'at_most'] as const) if (a[f] !== undefined && a[f] !== null && typeof a[f] !== 'number') e.push(`assertion.${f}: a number`);
  return e;
}

// ---- subjects (blind-first) --------------------------------------------------------------------------------------

/** The product ids of a compact (strategic: every step's products; operational: its products). */
function compactNodeIds(doc: AibDoc | null | undefined, sid: string): string[] {
  if (!doc) return [];
  const S = sid.toUpperCase();
  const sc = doc.strategic?.compacts.find((c) => c.id.toUpperCase() === S);
  if (sc) return sc.steps.flatMap((s) => s.nodes);
  const op = doc.compacts.find((c) => c.id.toUpperCase() === S);
  return op ? [...op.nodes] : [];
}

const pairId = (pair: string): string => `pair:${pair.toUpperCase().split('_').sort().join('|')}`;

/** A technology-and-step cell as the AIB export names it in node.yfCells ("electric-vehicles-components"). */
const cellSlug = (tech: string, stage: string): string => `${String(tech).toLowerCase().replace(/[^a-z0-9]+/g, '-')}-${String(stage).toLowerCase()}`;

/** The technology-and-step cells a product case's product is (node.yfCells: polysilicon is Solar Refining), so a
 *  country statement on that step, in any economy, is the same product under another name. Only a product case
 *  is expanded this way: a compact spans many products and its cell map is too loose to block on. */
function nodeCellIds(doc: AibDoc | null | undefined, node: string): string[] {
  const n = doc?.nodes.find((x) => x.id === node);
  return (n?.yfCells ?? []).map((c) => `yfcell:${c}`);
}

/** The subject ids a review case concerns (with the products of a compact or chain when the AIB doc is given). */
export function subjectIdsOfCase(def: Pick<CaseDefinition, 'kind' | 'key'>, doc?: AibDoc | null): string[] {
  const k = def.key ?? {};
  switch (def.kind) {
    case 'posture_cell':
      // a producing step's prize and large-yard tests are set per technology and step, not per country (Solar
      // Components has one prize in every economy), so a statement on the same technology and step in another
      // country could reveal a case's hidden reasons; deployment need is national, so Deployment is exempt
      return k.stage === DEPLOYMENT_STAGE ? [`cell:${k.iso3}|${k.tech}|${k.stage}`] : [`cell:${k.iso3}|${k.tech}|${k.stage}`, `tech:${k.tech}|${k.stage}`];
    case 'sector':
      return [k.stage ? `tech:${k.tech}|${k.stage}` : `tech:${k.tech}`];
    case 'aib_node':
      return [`node:${k.node}`, ...nodeCellIds(doc, String(k.node))];
    case 'compact':
    case 'sector_chain':
      return [`compact:${String(k.sid).toUpperCase()}`, ...compactNodeIds(doc, String(k.sid)).map((n) => `node:${n}`)];
    case 'partnership':
      return k.pair ? [pairId(k.pair)] : [];
  }
}

/** The subject ids a statement touches (aggregates: none). */
export function subjectIdsOfStatement(a: Pick<RapidFireAssertion, 'kind' | 'key'>, doc?: AibDoc | null): string[] {
  const k = (a.key ?? {}) as CaseKey;
  switch (a.kind) {
    case 'posture_cell':
      return [`cell:${k.iso3}|${k.tech}|${k.stage}`, `tech:${k.tech}`, `tech:${k.tech}|${k.stage}`, `yfcell:${cellSlug(String(k.tech), String(k.stage))}`];
    case 'aib_node':
      return [`node:${k.node}`];
    case 'compact':
    case 'sector_chain':
      return [`compact:${String(k.sid).toUpperCase()}`, ...compactNodeIds(doc, String(k.sid)).map((n) => `node:${n}`)];
    case 'partnership': {
      // a pair's thesis is read from its priority compacts: it concerns them (and their products) too
      if (!k.pair) return [];
      const [x, y] = String(k.pair).toUpperCase().split('_');
      const t = doc?.strategic ? thesisOf(doc.strategic, x, y) : null;
      const sids = (t?.compacts ?? []).map((c) => c.id);
      return [pairId(k.pair), ...sids.flatMap((sid) => [`compact:${sid.toUpperCase()}`, ...compactNodeIds(doc, sid).map((n) => `node:${n}`)])];
    }
    default:
      return [];
  }
}

/** The review cases a statement collides with (empty when it is safe to show before they are answered). */
export function caseOverlaps(a: Pick<RapidFireAssertion, 'kind' | 'key'>, cases: readonly Pick<CaseDefinition, 'case_id' | 'kind' | 'key'>[], doc?: AibDoc | null): string[] {
  const mine = new Set(subjectIdsOfStatement(a, doc));
  // both sides are expanded to the products of a compact or chain, so a node statement collides with a compact case
  // that holds the node, and a compact statement with a node case on any of its products
  const out: string[] = [];
  for (const c of cases) {
    const hit = subjectIdsOfCase(c, doc).find((id) => mine.has(id));
    if (hit) out.push(`${c.case_id} (${hit})`);
  }
  return out;
}

/**
 * The Secure country cases a posture statement mirrors: the statement's call is Secure and a posture case at the same
 * stage is Secure too, in any technology, country or route (Secure is rare, under 3% of supply-chain calls, so one
 * Secure example at a stage is a strong hint for every Secure case there). The subject rule (caseOverlaps) cannot see
 * this: Germany's gas supply and Belgium's crude oil are different cells, but a reviewer told that the first is Secure
 * has been told the answer to the second.
 */
export function secureAnalogues(a: Pick<RapidFireAssertion, 'kind' | 'key'>, observed: unknown, cases: readonly Pick<CaseDefinition, 'case_id' | 'kind' | 'key'>[], b: DecodedBundles): string[] {
  if (a.kind !== 'posture_cell' || observed !== 'secure' || !b.posture) return [];
  const stage = (a.key as Record<string, unknown> | null)?.stage;
  const cells = b.posture.core.cells;
  const out: string[] = [];
  for (const c of cases) {
    if (c.kind !== 'posture_cell') continue;
    const k = (c.key ?? {}) as Record<string, unknown>;
    if (k.stage !== stage) continue;
    const theirs = cells.find((x) => x.iso3 === k.iso3 && x.tech === k.tech && x.stage === k.stage);
    if (theirs?.posture === 'S') out.push(`${c.case_id} (${theirs.iso3} ${theirs.tech} ${theirs.stage})`);
  }
  return out;
}

// ---- hashes ------------------------------------------------------------------------------------------------------

/** sha256 of canonicalJson(the statement without statement_sha256). */
export function statementSha256(s: Omit<RapidFireStatement, 'statement_sha256'> | RapidFireStatement): string {
  const { statement_sha256: _drop, ...rest } = s as RapidFireStatement;
  void _drop;
  return sha256HexSync(canonicalJson(rest));
}

/** sha256 of canonicalJson(the statement_sha256 values in id order). */
export function setSha256(statements: readonly Pick<RapidFireStatement, 'id' | 'statement_sha256'>[]): string {
  const ids = [...statements].sort((a, b) => (a.id < b.id ? -1 : a.id > b.id ? 1 : 0));
  return sha256HexSync(canonicalJson(ids.map((s) => s.statement_sha256)));
}

// ---- names and paths ---------------------------------------------------------------------------------------------

/** An economy's display name (the posture detail's), ISO3 when the bundle has none. */
export function economyName(b: DecodedBundles, iso3: string): string {
  return b.posture?.details[iso3]?.country ?? iso3;
}
/** The name in running text ("the United States"). */
const prose = (b: DecodedBundles, iso3: string): string => proseName(economyName(b, iso3));

/** The acronyms of the posture core's stage phrases, spelled out (reviewer text has no bare acronym). */
const PHRASE_WORDS: readonly (readonly [RegExp, string])[] = [
  [/\bPV\b/g, 'solar'],
  [/\bEVs?\b/g, 'electric vehicle'],
  [/\bLNG\b/g, 'liquefied natural gas'],
  [/\bPGMs?\b/g, 'platinum-group metal'],
];

/** "wafers and solar cells": plain words for a tech x stage (the posture core's phrases), else "tech, stage". */
export function stagePhrase(b: DecodedBundles, tech: string, stage: string): string {
  const p = b.posture?.core.meta.phrases?.[`${tech}|${stage}`] ?? `${tech.toLowerCase()}, ${(STAGE_DISPLAY[stage as SupplyStage] ?? stage).toLowerCase()}`;
  return PHRASE_WORDS.reduce((t, [re, w]) => t.replace(re, w), p);
}

const SCENARIO_IF: Readonly<Record<AibScenarioKey, string>> = {
  decoupling: 'If China stopped supplying the allied economies',
  managed: 'If no supplier may hold more of the allied market than is normal for comparable products',
  baseline: 'In trade as it is today',
};
const SCENARIO_SHORT: Readonly<Record<AibScenarioKey, string>> = {
  decoupling: 'if China stops supplying',
  managed: 'if no supplier may dominate',
  baseline: 'today',
};
const scnQuery = (s: AibScenarioKey | undefined): string => (s === 'decoupling' ? '?scn=decoupling' : '');

/** The Explorer deep link of an assertion's subject (review_cases.yml route patterns). */
export function explorerPathOf(a: Pick<RapidFireAssertion, 'kind' | 'key' | 'field'>, b: DecodedBundles): string {
  const k = (a.key ?? {}) as CaseKey;
  switch (a.kind) {
    case 'posture_cell':
      return `/countries/${String(k.iso3).toUpperCase()}?node=${encodeURIComponent(String(k.tech))}|${encodeURIComponent(String(k.stage))}`;
    case 'aib_node': {
      // Managed Interdependence lists its products on /aib/diversification (CASE_017); a Decoupling product opens its
      // workstream's product list, or the Workstreams list for a product without one (AibOverviewView's links)
      if (k.scenario === 'managed') return '/aib/diversification';
      const n = b.aib?.doc.nodes.find((x) => x.id === k.node);
      return n?.compact ? `/compacts/${n.compact}${scnQuery(k.scenario)}#nodes` : `/compacts/workstreams${scnQuery(k.scenario)}#nodes`;
    }
    case 'compact':
    case 'sector_chain':
      return isStrategicCompactId(k.sid) ? `/compacts/s/${String(k.sid).toUpperCase()}${scnQuery(k.scenario)}` : `/compacts/${String(k.sid).toUpperCase()}${scnQuery(k.scenario)}`;
    case 'partnership': {
      const [x, y] = String(k.pair).toUpperCase().split('_');
      return `/aib/partnerships?country=${encodeURIComponent(x)}&partner=${encodeURIComponent(y)}`;
    }
    case 'aggregate':
      return AGGREGATE_METRICS[a.field]?.path ?? '/';
    default:
      return '/';
  }
}

/** The bundle files (paths relative to public/data) a statement is checked against. */
export function bundleFilesOf(a: Pick<RapidFireAssertion, 'kind' | 'key' | 'field'>, b: DecodedBundles): string[] {
  const k = (a.key ?? {}) as CaseKey;
  const pm = b.posture?.manifest ?? null;
  const am = b.aib?.manifest ?? null;
  const afiles = am && isObj(am.files) ? am.files : {};
  const scen = isObj(afiles.scenarios) ? afiles.scenarios : {};
  const posture = (iso?: string) => {
    const out = ['posture/manifest.json'];
    if (pm && typeof pm.core === 'string') out.push(`posture/${pm.core}`);
    const det = iso && pm && isObj(pm.details) ? pm.details[iso] : null;
    if (typeof det === 'string') out.push(`posture/${det}`);
    return out;
  };
  const aib = (managed: boolean) => {
    const out = ['aib/manifest.json'];
    if (typeof afiles.compacts === 'string') out.push(`aib/${afiles.compacts}`);
    if (managed && typeof scen.managed === 'string') out.push(`aib/${scen.managed}`);
    return out;
  };
  switch (a.kind) {
    case 'posture_cell':
      return posture(k.iso3);
    case 'aib_node':
    case 'compact':
    case 'sector_chain':
      return aib(k.scenario === 'managed');
    case 'partnership':
      // the thesis reads the AIB strategic layer; the economies' names come from the posture details
      return [...aib(false), ...posture()];
    case 'aggregate':
      return AGGREGATE_METRICS[a.field]?.bundle === 'aib' ? aib(false) : posture();
    default:
      return [];
  }
}

// ---- resolution --------------------------------------------------------------------------------------------------

export interface Resolved {
  observed: string | number | boolean | null;
  subject_label: string;
  basis: string;
  errors: string[];
}

const PLAIN_TEST: Readonly<Record<string, string>> = {
  supply_chain_need: 'supply-chain vulnerability',
  strategic_industrial_value: 'strategic industrial value',
  cp_contender_pct: 'standing among producers',
  deployment_need: 'need for faster deployment',
};
const RATIONALE_WORDS: Readonly<Record<string, string>> = {
  coercive_chokepoint: 'a chokepoint held by a coercive supplier',
  systemic_resilience: 'a risk to the whole energy system',
  operational_control: 'a risk to control systems',
};

function robustWords(r: RobustnessRecord | null | undefined): string {
  if (!r) return '';
  if (r.class === 'fragile') return '; the call sits close to a bar, and a small change in method changes it';
  if (r.class === 'sensitive') return '; some alternative methods change the call';
  return '';
}

function postureResolve(a: RapidFireAssertion, s: CaseSnapshot, b: DecodedBundles): Omit<Resolved, 'observed' | 'errors'> {
  const k = a.key as CaseKey;
  const iso = String(k.iso3);
  const tech = String(k.tech);
  const stage = String(k.stage);
  const phrase = stagePhrase(b, tech, stage);
  const label = `${economyName(b, iso)}, ${phrase}`;
  const v = s.conclusion.value as Verb | 'not_assessed';
  const call = v in CHOICE_NAME ? `${CHOICE_NAME[v as Verb]} (${lowerFirst(noStop(CHOICE_ACTION[v as Verb]))})` : s.conclusion.label;
  const f = s.facts;
  const parts: string[] = [];
  const cell = b.posture?.core.cells.find((c) => c.iso3 === iso && c.tech === tech && c.stage === stage);
  if (v === 'secure' && cell?.rationale) parts.push(`an acute vulnerability (${RATIONALE_WORDS[cell.rationale] ?? cell.rationale})`);
  for (const t of s.trace ?? []) {
    const w = PLAIN_TEST[t.test];
    if (w && typeof t.value === 'number' && typeof t.threshold === 'number') parts.push(`${w} ${num2(t.value)} (bar ${num2(t.threshold)})`);
    // the large-yard case: a mature, commodity-like step is Watch whatever its market unless the country is already
    // a top-quarter producer (content/methods.md); the trace gives the signals that hold and the count that decides
    else if (t.test === 'large_yard_case' && t.result === 'yes' && typeof t.value === 'number' && typeof t.threshold === 'number')
      parts.push(`the step judged mature and commodity-like (${t.value} of 8 commodity signals hold; ${t.threshold} are enough)`);
  }
  // the deployment priority (schema 3) reads the security, demand and climate cases; deployment need is shown as context
  if (stage === 'Deployment' && typeof f.deployment_need?.value === 'number') parts.push(`deployment need ${num2(f.deployment_need.value)} as context (the priority reads the security, demand and climate cases)`);
  const ctx: string[] = [];
  // Blind-first (docs/QC_UX_REVIEW.md "Rapid fire comes first"): a Secure call by the whole-energy-system route rests
  // on the country's dependence on imports, not on who supplies them, so its basis gives the route and the country's
  // own share of world supply only. The largest supplier (an ally dominating imports) and the partner named would let
  // a reviewer carry the call by close analogy to a review case with the same route at the same stage (RF_008,
  // Germany's gas supply, beside CASE_010, Belgium's crude oil, where the largest supplier is the review's question;
  // RF_008 itself has since been retired, and secureAnalogues refuses a Secure statement at a Secure case's stage).
  const systemic = v === 'secure' && cell?.rationale === 'systemic_resilience';
  if (typeof f.home_share?.value === 'number') ctx.push(`${cap(prose(b, iso))} holds ${fmtShare(f.home_share.value)} of world supply`);
  if (!systemic && typeof f.top_supplier?.value === 'string' && typeof f.top_supplier_share?.value === 'number')
    ctx.push(`its largest supplier, ${prose(b, f.top_supplier.value)}, provides ${fmtShare(f.top_supplier_share.value)} of its imports`);
  if (typeof f.benchmark_share?.value === 'number' && ['Components', 'Assembly'].includes(stage)) ctx.push(`it has ${fmtShare(f.benchmark_share.value)} of world exports`);
  if (typeof f.deployment_trend?.value === 'string') ctx.push(`installed capacity ${f.deployment_trend.value.replace('->', 'to')}`);
  if (typeof f.partner?.value === 'string' && (v === 'partner' || (v === 'secure' && !systemic))) ctx.push(`the first partner named is ${prose(b, f.partner.value)}`);
  const s1 = `Explorer call: ${call}${parts.length ? `, with ${parts.join(', ')}` : ''}.`;
  const s2 = ctx.length || s.robustness ? `${cap([ctx.join('; '), robustWords(s.robustness).replace(/^; /, '')].filter(Boolean).join('; '))}.` : '';
  return { subject_label: label, basis: [s1, s2].filter((x) => x && x !== '.').join(' ') };
}

function nodeResolve(a: RapidFireAssertion, s: CaseSnapshot, b: DecodedBundles): Omit<Resolved, 'observed' | 'errors'> {
  const k = a.key as CaseKey;
  const scn = (k.scenario ?? 'decoupling') as AibScenarioKey;
  const n = b.aib?.doc.nodes.find((x) => x.id === k.node);
  const nodeLabel = n?.label ?? String(k.node);
  const label = `${nodeLabel}, ${SCENARIO_SHORT[scn]}`;
  const f = s.facts;
  const cls = s.conclusion.value as AibClass;
  const lost = scn === 'managed' ? 'must shift to other suppliers' : 'would be lost';
  const largest = n?.baseline?.largest ?? n?.baseLargest ?? null;
  const largestShare = n?.baseline?.largestShare ?? n?.baseLargestShare ?? null;
  const s1 =
    `${SCENARIO_IF[scn]}, ${shareOr(f.exposure?.value)} of allied demand for ${lowerFirst(nodeLabel)} (${usdOr(f.lost_usd?.value)}) ${lost}; ` +
    `existing trade links would cover ${shareOr(f.existing?.value)} and coordinated trade ${shareOr(f.optimized?.value)}, leaving ${shareOr(f.residual?.value)} for new capacity` +
    `${largest && typeof largestShare === 'number' ? ` (today the largest supplier is ${prose(b, largest)}, with ${fmtShare(largestShare)})` : ''}.`;
  const def = AIB_CLASS_DEFINITION[cls] ? ` (${lowerFirst(noStop(firstSentence(AIB_CLASS_DEFINITION[cls])))})` : '';
  const s2 = `Explorer call: ${AIB_CLASS_NAME[cls] ?? s.conclusion.label}${def}${robustWords(s.robustness)}.`;
  return { subject_label: label, basis: `${s1} ${s2}` };
}

const lostWord = (scn: AibScenarioKey) => (scn === 'managed' ? 'must shift to other suppliers' : 'would be lost');

/** The AIB export's compact statement in plain words (it is paraphrased, not quoted: the export says "node", "the
 *  model" and "materiality floor", which a reviewer is not expected to know). */
const PLAIN_EXPORT_WORDS: readonly (readonly [RegExp, string])[] = [
  [/^Monitor: /, ''],
  [/\bthe model\b/g, 'the analysis'],
  [/\bno intervention class reaches\b/g, 'no kind of action reaches'],
  [/\bthe materiality floor\b/g, 'the bar for joint action'],
  [/\bnodes\b/g, 'products'],
  [/\bnode\b/g, 'product'],
];
export const plainWords = (s: string): string => PLAIN_EXPORT_WORDS.reduce((t, [re, w]) => t.replace(re, w), s);

function strategicCompactResolve(a: RapidFireAssertion, b: DecodedBundles): Omit<Resolved, 'observed' | 'errors'> | null {
  const k = a.key as CaseKey;
  const scn = (k.scenario ?? 'decoupling') as AibScenarioKey;
  const sc = b.aib?.doc.strategic?.compacts.find((c) => c.id.toUpperCase() === String(k.sid).toUpperCase());
  if (!sc) return null;
  const rec = (sc.scenarios as Record<string, AibStrategicCompactScenario | undefined>)[scn] ?? null;
  const dec = strategicCompactDecision(rec);
  const label = `${sc.name}, ${SCENARIO_SHORT[scn]}`;
  if (!rec || !dec) return { subject_label: label, basis: `The compact has no record ${SCENARIO_SHORT[scn]}.` };
  const s1 = `${SCENARIO_IF[scn]}, ${shareOr(rec.exposure)} of allied demand across the ${sc.name.toLowerCase()} chain (${usdOr(rec.lostUsd)}) ${lostWord(scn)}; coordinated trade would restore ${shareOr(rec.coverage?.coordinated)} of it.`;
  const s2 = `Explorer call: ${STRATEGIC_COMPACT_DECISION_LABEL[dec]}: ${plainWords(noStop(rec.statement ?? ''))}.`;
  return { subject_label: label, basis: `${s1} ${s2}` };
}

function operationalCompactResolve(a: RapidFireAssertion, b: DecodedBundles): Omit<Resolved, 'observed' | 'errors'> | null {
  const k = a.key as CaseKey;
  const scn = (k.scenario ?? 'decoupling') as AibScenarioKey;
  const doc = b.aib?.doc;
  const c = doc?.compacts.find((x) => x.id.toUpperCase() === String(k.sid).toUpperCase());
  if (!doc || !c) return null;
  const labels = c.nodes.map((id) => doc.nodes.find((n) => n.id === id)?.label ?? id);
  const t = compactTypeInfo(c.type);
  const members = (c.coalition?.members ?? []).map((iso) => economyName(b, iso));
  const classes = c.nodes.map((id) => doc.nodes.find((n) => n.id === id)?.cls).filter((x): x is AibClass => !!x && !!AIB_CLASS_NAME[x as AibClass]);
  // the numbers are the Decoupling headline (an operational compact's type is its Decoupling result in every scenario)
  const m = c.metrics;
  const lost = m && typeof m.lostUsd === 'number' ? `, ${usdOr(m.lostUsd)} of supply${typeof m.exposure === 'number' ? ` (${fmtShare(m.exposure)} of allied demand)` : ''} would be lost` : '';
  const s1 = `${SCENARIO_IF.decoupling}${lost}; the smallest group that restores supply of ${lowerFirst(listWords(labels))} is ${members.length ? listWords(members) : 'not reported'}${classes.length ? `; the ${labels.length > 1 ? 'products themselves still need' : 'product itself still needs'} ${listWords([...new Set(classes.map((x) => CLASS_NEED[x] ?? AIB_CLASS_NAME[x].toLowerCase()))])}` : ''}.`;
  const s2 = `Explorer call: ${t.short} (${lowerFirst(noStop(t.explanation))}).`;
  return { subject_label: `${listWords(labels)}, ${SCENARIO_SHORT[scn]}`, basis: `${s1} ${s2}` };
}

function chainResolve(a: RapidFireAssertion, b: DecodedBundles): Omit<Resolved, 'observed' | 'errors'> | null {
  const k = a.key as CaseKey;
  const scn = (k.scenario ?? 'decoupling') as AibScenarioKey;
  const doc = b.aib?.doc;
  const an = doc ? chainAnalysis(doc, String(k.sid), scn) : null;
  if (!an) return null;
  const rec = an.rec;
  const label = `${an.compact.name} chain, ${SCENARIO_SHORT[scn]}`;
  if (!rec) return { subject_label: label, basis: `The chain has no record ${SCENARIO_SHORT[scn]}.` };
  const stages = an.explorerStages.map((s) => STAGE_DISPLAY[s].toLowerCase());
  const s1 = `${SCENARIO_IF[scn]}, ${shareOr(rec.exposure)} of allied demand across the ${an.compact.name.toLowerCase()} chain (${usdOr(rec.lostUsd)} of ${usdOr(rec.demandUsd)}) ${lostWord(scn)}.`;
  // Blind-first (docs/QC_UX_REVIEW.md "Rapid fire comes first"): the rule that picks the lead stage (the largest gap
  // in the lead mission) answers the "which stage first" half of every sector-chain review case, so a basis states it
  // only when the statement is about the lead stage itself; a statement about which stages need action gets the stages.
  const lead = a.field === 'lead_stage';
  const s2 = an.leadStage
    ? `Explorer call: allied action at ${listWords(stages)}${lead ? `; the largest gap in the lead mission is at ${STAGE_DISPLAY[an.leadStage].toLowerCase()}${an.leadNode ? ` (${lowerFirst(an.leadNode.label)}, ${usdOr(an.leadNode.lostUsd)} ${lostWord(scn)})` : ''}` : ''}.`
    : `Explorer call: no stage needs allied action; ${lowerFirst(plainWords(noStop(rec.statement ?? '')))}.`;
  return { subject_label: label, basis: `${s1} ${s2}` };
}

function partnershipResolve(a: RapidFireAssertion, b: DecodedBundles): (Omit<Resolved, 'errors'> & { found: boolean }) | null {
  const s = b.aib?.doc.strategic;
  const k = a.key as CaseKey;
  const [x, y] = String(k.pair).toUpperCase().split('_');
  if (!s) return null;
  const name = (iso: string) => economyName(b, iso);
  const t = pairThesis(s, x, y, name);
  if (!t) return null;
  const A = cap(prose(b, x));
  const B = prose(b, y);
  const label = `${economyName(b, x)} and ${economyName(b, y)}`;
  const compacts = t.compacts.map((r) => r.compact);
  let observed: string | null;
  switch (a.field) {
    case 'state':
      observed = t.state;
      break;
    case 'priority_compacts':
      observed = t.state === 'thesis' ? compacts.map((c) => c.id).join(';') : '';
      break;
    case 'logic':
      observed = t.logic.map((l) => l.label).join(';');
      break;
    default:
      observed = null;
  }
  const cn = compacts.map((c) => c.name.toLowerCase());
  // what each side brings to the first priority compact: its lead compact role and the share behind it
  const roleOf = (r: (typeof t.compacts)[number]['a']): string => {
    if (!r) return 'has no role';
    const role = r.role.replace(/ \(non-allied supplier\)$/, '').toLowerCase();
    const share = typeof r.leadShare === 'number' && Number.isFinite(r.leadShare) ? ` (${fmtShare(r.leadShare)} of ${(r.leadBasis ?? 'supply').replace(/^share of /, '')}${r.leadStep ? ` in ${r.leadStep.toLowerCase()}` : ''})` : '';
    return `is ${/^[aeiou]/.test(role) ? 'an' : 'a'} ${role}${share}`;
  };
  const first = t.compacts[0];
  const nShared = compacts.length + t.moreShared.length;
  // with a digit, as every basis has one (the count is the figure here)
  const sharedWords = nShared === 0 ? 'Both take part in 0 compacts.' : nShared === 1 ? `Both take part in 1 compact, ${listWords(cn)}.` : `Both take part in ${nShared} compacts, among them ${listWords(cn)}.`;
  const links = t.logic.map((l) => l.title.toLowerCase());
  const basis =
    t.state === 'thesis'
      ? `${A} and ${B}: ${cn.length === 1 ? 'the priority compact is' : 'the priority compacts are'} ${listWords(cn)}, and ${links.length === 1 ? 'the only link the analysis finds between them is' : 'the links the analysis finds between them are'} ${listWords(links)}.` +
        (first ? ` In ${first.compact.name.toLowerCase()}, ${prose(b, x)} ${roleOf(first.a)} and ${B} ${roleOf(first.b)}.` : '')
      : t.state === 'no-relationship'
        ? `The analysis finds no trade or investment link between ${B} and ${prose(b, x)} either if China stops supplying or if no supplier may dominate, so it writes no partnership case for them. ${sharedWords}`
        : `Partnership cases are written for pairs of allied economies only, and ${listWords([t.a, t.b].filter((side) => !side.allied).map((side) => prose(b, side.iso3)))} is not one of them.`;
  return { observed, subject_label: label, basis, found: true };
}

// ---- aggregate metrics -------------------------------------------------------------------------------------------

export interface AggregateMetric {
  bundle: 'posture' | 'aib';
  path: string;
  label: string;
  compute(b: DecodedBundles): { value: number | null; basis: string };
}

const pct = (n: number, d: number): string => (d > 0 ? fmtShare(n / d) : 'not reported');
const fmtInt = (n: number): string => n.toLocaleString('en-US');

/** The choices over the cells at one stage, or (stage 'supply') at every stage but Deployment. */
function choiceCounts(b: DecodedBundles, stage: string): { counts: Record<string, number>; total: number; assessed: number } {
  const counts: Record<string, number> = {};
  let total = 0;
  for (const c of b.posture?.core.cells ?? []) {
    if (stage === 'supply' ? c.stage === DEPLOYMENT_STAGE : c.stage !== stage) continue;
    const v = shippedChoice(c) ?? 'not_assessed';
    counts[v] = (counts[v] ?? 0) + 1;
    total++;
  }
  return { counts, total, assessed: total - (counts.not_assessed ?? 0) };
}

/** The named aggregate metrics an `aggregate` assertion may check (field = the metric id). */
export const AGGREGATE_METRICS: Readonly<Record<string, AggregateMetric>> = {
  share_watch_of_assessed_supply_cells: {
    bundle: 'posture',
    path: '/countries',
    label: 'Every country, technology and supply-chain stage (deployment aside)',
    compute(b) {
      const { counts, total, assessed } = choiceCounts(b, 'supply');
      const w = counts.watch ?? 0;
      return {
        value: assessed ? w / assessed : null,
        basis: `Of the ${fmtInt(assessed)} calls the Explorer makes on a country's supply chain for one technology and stage, from mining to recycling, coal, oil and gas included (deployment aside; ${fmtInt(total - assessed)} more of ${fmtInt(total)} are not assessed for lack of data), ${fmtInt(w)} (${pct(w, assessed)}) are Watch: keep the market open and buy competitively. Partner is ${pct(counts.partner ?? 0, assessed)}, Catch Up ${pct(counts.catch_up ?? 0, assessed)}, Secure ${pct(counts.secure ?? 0, assessed)} and Preserve ${pct(counts.preserve ?? 0, assessed)}.`,
      };
    },
  },
  share_secure_of_assessed_supply_cells: {
    bundle: 'posture',
    path: '/countries',
    label: 'Every country, technology and supply-chain stage (deployment aside)',
    compute(b) {
      const { counts, assessed } = choiceCounts(b, 'supply');
      const s = counts.secure ?? 0;
      const byStage = SUPPLY_STAGES.map((st) => [st, b.posture?.core.cells.filter((c) => c.stage === st && shippedChoice(c) === 'secure').length ?? 0] as const).filter(([, n]) => n > 0);
      return {
        value: assessed ? s / assessed : null,
        basis: `${fmtInt(s)} of the ${fmtInt(assessed)} supply-chain calls the Explorer makes (deployment aside, coal, oil and gas included; ${pct(s, assessed)}) are Secure, an acute vulnerability to protect. They sit mostly upstream: ${listWords(byStage.map(([st, n]) => `${fmtInt(n)} at ${STAGE_DISPLAY[st].toLowerCase()}`))}.`,
      };
    },
  },
  share_deploy_high_of_assessed_deployment_cells: {
    bundle: 'posture',
    path: '/countries',
    label: 'Every country and technology, deployment',
    compute(b) {
      const { counts, total, assessed } = choiceCounts(b, DEPLOYMENT_STAGE);
      const acc = counts.deploy_high ?? 0;
      return {
        value: assessed ? acc / assessed : null,
        basis: `At deployment, ${fmtInt(acc)} of ${fmtInt(assessed)} assessed country and technology calls (${pct(acc, assessed)}) are a high deployment priority: at least two strong cases among security, demand and climate. ${fmtInt(counts.deploy_medium ?? 0)} are medium (one strong case), ${fmtInt(counts.deploy_low ?? 0)} low (none), and ${fmtInt(total - assessed)} are not assessed.`,
      };
    },
  },
  share_build_of_classified_nodes_decoupling: {
    bundle: 'aib',
    path: '/aib?scn=decoupling',
    label: 'Every traced clean-energy product, if China stops supplying',
    compute(b) {
      const nodes = b.aib?.doc.nodes ?? [];
      const classified = nodes.filter((n) => n.cls && n.cls !== 'INSUFFICIENT DATA');
      const k = (c: string) => classified.filter((n) => n.cls === c).length;
      const nb = k('BUILD');
      return {
        value: classified.length ? nb / classified.length : null,
        basis: `If China stopped supplying the allied economies, ${nb} of the ${classified.length} products the Explorer can classify (${pct(nb, classified.length)}) need new capacity; ${k('COORDINATE')} need coordinated trade, ${k('MANAGE SPECIALIZATION')} managed specialization and ${k('LOW INTERVENTION')} little or no intervention (${nodes.length - classified.length} more have too little data).`,
      };
    },
  },
  share_lost_supply_in_build_nodes_decoupling: {
    bundle: 'aib',
    path: '/aib?scn=decoupling',
    label: 'Every traced clean-energy product, if China stops supplying',
    compute(b) {
      const nodes = b.aib?.doc.nodes ?? [];
      const lost = (ns: typeof nodes) => ns.reduce((s, n) => s + (typeof n.lostUsd === 'number' && Number.isFinite(n.lostUsd) ? n.lostUsd : 0), 0);
      const total = lost(nodes);
      const build = lost(nodes.filter((n) => n.cls === 'BUILD'));
      const nBuild = nodes.filter((n) => n.cls === 'BUILD').length;
      return {
        value: total > 0 ? build / total : null,
        basis: `If China stopped supplying, the allied economies would lose ${fmtUsd(total)} of traded supply across the traced products; ${fmtUsd(build)} (${pct(build, total)}) of it is in the ${nBuild} products where even coordinated trade leaves a material gap.`,
      };
    },
  },
};

/** Resolve one assertion against the decoded bundles. */
export function resolveAssertion(a: RapidFireAssertion, b: DecodedBundles, ctx: SnapshotContext = {}): Resolved {
  const errors: string[] = [];
  if (a.kind === 'aggregate') {
    const m = AGGREGATE_METRICS[a.field];
    if (!m) return { observed: null, subject_label: a.field, basis: '', errors: [`unknown aggregate metric ${a.field}`] };
    const r = m.compute(b);
    if (r.value === null) errors.push(`aggregate ${a.field} could not be computed from this release`);
    return { observed: r.value === null ? null : Math.round(r.value * 10000) / 10000, subject_label: m.label, basis: r.basis, errors };
  }
  if (a.kind === 'partnership') {
    const r = partnershipResolve(a, b);
    if (!r) return { observed: null, subject_label: String(a.key?.pair), basis: '', errors: [`no strategic layer or pair ${String(a.key?.pair)} in this release`] };
    return { observed: r.observed, subject_label: r.subject_label, basis: r.basis, errors };
  }
  const kind = a.kind as CaseKind;
  const key = (a.key ?? {}) as CaseKey;
  const s = buildCaseSnapshot({ kind, key }, b, ctx);
  if (!snapshotFound(s)) return { observed: null, subject_label: canonicalJson(key), basis: '', errors: [`${kind} ${canonicalJson(key)} is not in this release (${s.conclusion.reason ?? 'not found'})`] };
  const conclusionField = ASSERTION_FIELDS[kind]?.[0];
  let observed: Resolved['observed'];
  if (a.field === conclusionField) observed = s.conclusion.value;
  else if (a.field === 'robustness') observed = s.robustness?.class ?? null;
  else {
    const f = s.facts[a.field];
    observed = f ? f.value : null;
  }
  let r: Omit<Resolved, 'observed' | 'errors'> | null = null;
  if (kind === 'posture_cell') r = postureResolve(a, s, b);
  else if (kind === 'aib_node') r = nodeResolve(a, s, b);
  else if (kind === 'compact') r = isStrategicCompactId(key.sid) ? strategicCompactResolve(a, b) : operationalCompactResolve(a, b);
  else if (kind === 'sector_chain') r = chainResolve(a, b);
  if (!r) return { observed, subject_label: canonicalJson(key), basis: '', errors: [`no basis could be written for ${kind} ${canonicalJson(key)}`] };
  return { observed, ...r, errors };
}

/** The snapshot context (robustness maps) of one shipped-bundle QC run, as reviewData.ts builds it for the cases. */
export function snapshotContextOf(run: Pick<ShippedQcRun, 'posture' | 'aib'> | null | undefined): SnapshotContext {
  return {
    postureRobustness: new Map<string, RobustnessRecord>((run?.posture?.records ?? []).map((r) => [cellKey(r.case_key.iso3 ?? '', r.case_key.tech ?? '', r.case_key.stage ?? ''), r])),
    aibRobustness: new Map<string, RobustnessRecord>((run?.aib ?? []).map((r) => [r.case_key.node ?? '', r])),
  };
}

// ---- polarity sanity ---------------------------------------------------------------------------------------------

const RESTRAINT_VALUES = new Set(['watch', 'partner', 'LOW INTERVENTION', 'none', 'narrower', NO_STAGE, 'no-relationship', 'outside', 'bilateral arrangement sufficient']);
const ACTION_VALUES = new Set(['secure', 'preserve', 'catch_up', 'deploy_high', 'BUILD', 'COORDINATE', 'MANAGE SPECIALIZATION', 'sectoral', 'candidate compact', 'thesis']);

// ---- the build ---------------------------------------------------------------------------------------------------

export interface RapidFireBuildInput {
  /** config/review/rapid_fire.yml, parsed ({statements: [...]} or a list) */
  authored: unknown;
  decoded: DecodedBundles;
  /** every case of the catalogue (any campaign, any scenario): their subjects are off limits */
  cases: readonly Pick<CaseDefinition, 'case_id' | 'kind' | 'key'>[];
  releaseId: string | null;
  builtAt: string;
  ctx?: SnapshotContext;
}

/** Validate the authored statements, resolve and check every assertion, and write the RapidFireFile. */
export function buildRapidFire(input: RapidFireBuildInput): { file: RapidFireFile | null; errors: string[]; warnings: string[] } {
  const { decoded: b, cases, ctx = {} } = input;
  const errors: string[] = [];
  const warnings: string[] = [];
  const list = isObj(input.authored) && Array.isArray(input.authored.statements) ? input.authored.statements : input.authored;
  if (!Array.isArray(list)) return { file: null, errors: ['config/review/rapid_fire.yml: a list of statements ({statements: [...]})'], warnings };
  const stampOf = new Map(b.files.map((f) => [f.file, f.sha256]));
  const doc = b.aib?.doc ?? null;
  const seen = new Set<string>();
  const texts = new Map<string, string>();
  const out: RapidFireStatement[] = [];
  list.forEach((raw, i) => {
    const at = isObj(raw) && isStr(raw.id) ? String(raw.id) : `statements[${i}]`;
    const e = (m: string) => errors.push(`${at}: ${m}`);
    if (!isObj(raw)) return e('not an object');
    const x = raw as unknown as RapidFireAuthored;
    if (!isStr(x.id) || !RF_ID_RE.test(x.id)) e('id: RF_### required');
    else if (seen.has(x.id)) e('id used more than once (ids are stable and never reused)');
    else seen.add(x.id);
    if (!isStr(x.text)) e('text: required');
    else {
      for (const m of rapidFireTextErrors(x.text, 'statement')) e(`text: ${m}`);
      const norm = x.text.toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();
      const dup = texts.get(norm);
      if (dup) e(`text: the same statement as ${dup}`);
      texts.set(norm, at);
    }
    if (!RAPID_FIRE_PRODUCTS.includes(x.product)) e(`product: one of ${RAPID_FIRE_PRODUCTS.join(', ')}`);
    if (!RAPID_FIRE_POLARITIES.includes(x.polarity)) e(`polarity: one of ${RAPID_FIRE_POLARITIES.join(', ')}`);
    if (x.subject_label !== undefined && x.subject_label !== null && !isStr(x.subject_label)) e('subject_label: a string');
    const shape = assertionShapeErrors(x.assertion);
    for (const m of shape) e(m);
    if (shape.length) return;
    const a = x.assertion;
    const wantProduct: RapidFireProduct = a.kind === 'aggregate' ? 'framework' : REVIEW_PRODUCT_OF_KIND[a.kind as CaseKind];
    if (x.product !== wantProduct) e(`product: ${x.product}, but a ${a.kind} statement belongs to ${wantProduct}`);
    // blind-first: no case subject, in any scenario
    for (const c of caseOverlaps(a, cases, doc)) e(`concerns the subject of review case ${c}: the cases must stay unanswered`);
    const r = resolveAssertion(a, b, ctx);
    for (const m of r.errors) e(m);
    if (r.errors.length) return;
    if (!assertionHolds(a, r.observed)) e(`the assertion is false for this release: ${a.field} is ${JSON.stringify(r.observed)}, expected ${a.equals !== undefined ? JSON.stringify(a.equals) : `${a.at_least ?? '-inf'}..${a.at_most ?? 'inf'}`}`);
    // blind-first by analogy (rapid fire comes first, docs/QC_UX_REVIEW.md): a Secure call at the same stage as a
    // Secure review case would hand the reviewer that case's answer
    for (const c of secureAnalogues(a, r.observed, cases, b)) e(`a Secure call at the same stage as review case ${c}, which is Secure too: the cases must stay unanswered`);
    for (const m of rapidFireTextErrors(r.basis, 'basis')) e(`basis: ${m} ("${r.basis.slice(0, 100)}")`);
    const subject = isStr(x.subject_label) ? x.subject_label.trim() : r.subject_label;
    for (const m of rapidFireTextErrors(subject, 'label')) e(`subject_label: ${m}`);
    if (typeof r.observed === 'string') {
      if (x.polarity === 'restraint' && ACTION_VALUES.has(r.observed)) warnings.push(`${at}: polarity restraint, but the Explorer's call is ${r.observed}`);
      if (x.polarity === 'action' && RESTRAINT_VALUES.has(r.observed)) warnings.push(`${at}: polarity action, but the Explorer's call is ${r.observed}`);
    }
    const files = [...new Set(bundleFilesOf(a, b))].sort();
    const stamps: Record<string, string | null> = {};
    for (const f of files) {
      if (!stampOf.has(f)) e(`bundle file ${f} was not read (no stamp)`);
      stamps[f] = stampOf.get(f) ?? null;
    }
    const assertion: RapidFireAssertion = {
      kind: a.kind,
      key: a.kind === 'aggregate' ? null : { ...(a.key as Record<string, string | number>) },
      field: a.field,
      ...(a.equals !== undefined ? { equals: a.equals } : {}),
      ...(typeof a.at_least === 'number' ? { at_least: a.at_least } : {}),
      ...(typeof a.at_most === 'number' ? { at_most: a.at_most } : {}),
    };
    const st: Omit<RapidFireStatement, 'statement_sha256'> = {
      id: x.id,
      text: x.text,
      product: x.product,
      polarity: x.polarity,
      subject_label: subject,
      assertion,
      observed: r.observed,
      basis: r.basis,
      explorer_path: explorerPathOf(a, b),
      bundle_stamps: stamps,
    };
    out.push({ ...st, statement_sha256: statementSha256(st) });
  });
  if (!errors.length) {
    if (out.length < RAPID_FIRE_TARGET.min || out.length > RAPID_FIRE_TARGET.max) warnings.push(`${out.length} statements (the design aims for about 30)`);
    const nRestraint = out.filter((s) => s.polarity === 'restraint').length;
    if (out.length && (nRestraint < out.length / 4 || nRestraint > (3 * out.length) / 4)) warnings.push(`${nRestraint} of ${out.length} statements call for restraint (mix action and restraint)`);
  }
  if (errors.length) return { file: null, errors, warnings };
  out.sort((p, q) => (p.id < q.id ? -1 : p.id > q.id ? 1 : 0));
  const file: RapidFireFile = { schema: RAPID_FIRE_SCHEMA, schema_version: 1, set_sha256: setSha256(out), data_release: input.releaseId, built_at: input.builtAt, statements: out };
  return { file, errors, warnings };
}
