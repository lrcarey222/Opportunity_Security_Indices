// The rapid-fire file validator (public/data/review/rapid_fire.json), kept out of review/manifest.ts: it needs
// qc/rapidFire.ts's assertion checks, which read the bundles, and manifest.ts is imported by the reviewers' case
// view (its first-view budget, dashboard/scripts/check-budget.mjs). The build and the tests import it from here.

import type { AibDoc } from '../../aib/contract.ts';
import { dupes, isObj, isStr, RELEASE_RE, result, SHA_RE, type ValidationResult } from '../manifest.ts';
import { REVIEW_PRODUCT_OF_KIND, type CaseDefinition, type CaseKind, type RapidFireAssertion, type RapidFireProduct, type RapidFireStatement } from '../model.ts';
import {
  assertionHolds, assertionShapeErrors, caseOverlaps, RAPID_FIRE_POLARITIES, RAPID_FIRE_PRODUCTS, RAPID_FIRE_SCHEMA, rapidFireTextErrors, RF_ID_RE, setSha256, statementSha256,
} from './rapidFire.ts';

// ---- rapid fire ---------------------------------------------------------------------------------------------

/**
 * The built rapid-fire statements (public/data/review/rapid_fire.json, qc/rapidFire.ts buildRapidFire). Rejects a
 * file the page must not show: a wrong schema, a duplicate or malformed id, a statement over 140 characters or with
 * a model word, banned word or bare acronym, a product that does not match its assertion kind, an assertion its own
 * observed value does not satisfy, a statement_sha256 or set_sha256 that does not match the content, and, with
 * `cases` (and the AIB doc to expand compacts to their products), a statement on the subject of a review case.
 */
export function validateRapidFireFile(obj: unknown, opts: { cases?: readonly Pick<CaseDefinition, 'case_id' | 'kind' | 'key'>[]; doc?: AibDoc | null } = {}): ValidationResult {
  const e: string[] = [];
  const w: string[] = [];
  if (!isObj(obj)) return result(['rapid fire: not an object']);
  if (obj.schema !== RAPID_FIRE_SCHEMA) e.push(`schema: expected ${RAPID_FIRE_SCHEMA}`);
  if (obj.schema_version !== 1) e.push('schema_version: expected 1');
  if (!isStr(obj.built_at)) e.push('built_at: required');
  if (obj.data_release !== null && !(isStr(obj.data_release) && RELEASE_RE.test(obj.data_release))) e.push('data_release: rel-<12 hex> or null');
  if (!isStr(obj.set_sha256) || !SHA_RE.test(obj.set_sha256)) e.push('set_sha256: 64 hex required');
  if (!Array.isArray(obj.statements) || obj.statements.length === 0) return result([...e, 'statements: a non-empty list'], w);
  const ids: string[] = [];
  const texts = new Map<string, string>();
  let shasOk = true;
  obj.statements.forEach((x, i) => {
    if (!isObj(x)) {
      e.push(`statements[${i}]: not an object`);
      shasOk = false;
      return;
    }
    const at = isStr(x.id) ? String(x.id) : `statements[${i}]`;
    if (!isStr(x.id) || !RF_ID_RE.test(x.id)) e.push(`${at}.id: RF_### required`);
    else ids.push(x.id);
    if (!isStr(x.text)) e.push(`${at}.text: required`);
    else {
      for (const m of rapidFireTextErrors(x.text, 'statement')) e.push(`${at}.text: ${m}`);
      const norm = x.text.toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();
      if (texts.has(norm)) e.push(`${at}.text: the same statement as ${texts.get(norm)}`);
      texts.set(norm, at);
    }
    if (!(RAPID_FIRE_PRODUCTS as readonly unknown[]).includes(x.product)) e.push(`${at}.product: one of ${RAPID_FIRE_PRODUCTS.join(', ')}`);
    if (!(RAPID_FIRE_POLARITIES as readonly unknown[]).includes(x.polarity)) e.push(`${at}.polarity: one of ${RAPID_FIRE_POLARITIES.join(', ')}`);
    if (!isStr(x.subject_label)) e.push(`${at}.subject_label: required`);
    const shape = assertionShapeErrors(x.assertion);
    e.push(...shape.map((m) => `${at}.${m}`));
    if (!shape.length) {
      const a = x.assertion as RapidFireAssertion;
      const want: RapidFireProduct = a.kind === 'aggregate' ? 'framework' : REVIEW_PRODUCT_OF_KIND[a.kind as CaseKind];
      if (x.product !== want) e.push(`${at}.product: a ${a.kind} statement belongs to ${want}`);
      if (!assertionHolds(a, x.observed)) e.push(`${at}.observed: ${JSON.stringify(x.observed)} does not satisfy the assertion (the statement is false for this release)`);
      if (opts.cases) for (const c of caseOverlaps(a, opts.cases, opts.doc ?? null)) e.push(`${at}: concerns the subject of review case ${c} (blind-first)`);
    }
    if (!['string', 'number', 'boolean'].includes(typeof x.observed) && x.observed !== null) e.push(`${at}.observed: a string, number, boolean or null`);
    if (!isStr(x.basis)) e.push(`${at}.basis: required`);
    else for (const m of rapidFireTextErrors(x.basis, 'basis')) e.push(`${at}.basis: ${m}`);
    if (!isStr(x.explorer_path) || !x.explorer_path.startsWith('/') || /^\/\//.test(x.explorer_path)) e.push(`${at}.explorer_path: an Explorer path starting with /`);
    if (!isObj(x.bundle_stamps) || Object.values(x.bundle_stamps).some((v) => v !== null && !(isStr(v) && SHA_RE.test(v)))) e.push(`${at}.bundle_stamps: {file: sha256 | null}`);
    else if (Object.values(x.bundle_stamps).some((v) => v === null)) w.push(`${at}.bundle_stamps: a bundle file without a hash`);
    if (!isStr(x.statement_sha256) || !SHA_RE.test(x.statement_sha256)) {
      e.push(`${at}.statement_sha256: 64 hex required`);
      shasOk = false;
    } else if (statementSha256(x as unknown as RapidFireStatement) !== x.statement_sha256) {
      e.push(`${at}.statement_sha256: does not match the statement (edited after the build?)`);
    }
  });
  for (const d of dupes(ids)) e.push(`id ${d}: used more than once`);
  if (shasOk && isStr(obj.set_sha256) && setSha256(obj.statements as RapidFireStatement[]) !== obj.set_sha256) e.push('set_sha256: does not match the statements');
  return result(e, w);
}
