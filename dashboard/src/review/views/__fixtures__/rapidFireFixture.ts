// A small synthetic rapid-fire statement set for the rapid-fire tests (test-only; not the shipped statements and
// not checked against any bundle). The basis of each statement carries a distinctive string ("zqx-basis") so a test
// can prove the Explorer's reasons are absent from the page while the round is under way.

import { canonicalJson, sha256HexSync } from '../../privacy.ts';
import { setSha256 } from '../../qc/rapidFire.ts';
import type { RapidFireFile, RapidFirePolarity, RapidFireProduct, RapidFireStatement } from '../../model.ts';

type Spec = [id: string, text: string, product: RapidFireProduct, polarity: RapidFirePolarity, subject: string, key: Record<string, string> | null];

const SPECS: readonly Spec[] = [
  ['RF_001', 'Japan should secure its own supply of grid transformers.', 'country', 'action', 'Japan, grid equipment', { iso3: 'JPN', tech: 'Electric Grid', stage: 'Assembly' }],
  ['RF_002', 'Germany can leave solar module assembly open to trade.', 'country', 'restraint', 'Germany, solar modules', { iso3: 'DEU', tech: 'Solar', stage: 'Assembly' }],
  ['RF_003', 'Battery refining is the most concentrated stage of the battery chain.', 'sector', 'action', 'Batteries, refining', { tech: 'Batteries', stage: 'Refining' }],
  ['RF_004', 'Korea and Australia complement each other in battery minerals.', 'partnership', 'action', 'Korea and Australia', { pair: 'KOR-AUS', tech: 'Batteries' }],
  ['RF_005', 'Most of the clean-energy chain needs no special action from the United States.', 'framework', 'restraint', 'All results', null],
  ['RF_006', 'A shared stockpile of critical minerals is enough without new capacity.', 'compact', 'restraint', 'Critical minerals compact', { sid: 'SC-CM' }],
];

function statement([id, text, product, polarity, subject_label, key]: Spec): RapidFireStatement {
  const base: Omit<RapidFireStatement, 'statement_sha256'> = {
    id,
    text,
    product,
    polarity,
    subject_label,
    assertion: { kind: key ? (product === 'partnership' ? 'partnership' : product === 'sector' ? 'sector' : product === 'compact' ? 'compact' : 'posture_cell') : 'aggregate', key, field: 'choice', equals: 'x' },
    observed: 'x',
    basis: `Because zqx-basis ${id}: the share is 64% and the threshold is 50%.`,
    explorer_path: key?.iso3 ? `/countries/${key.iso3}` : '/sector',
    bundle_stamps: { posture: 'p' },
  };
  return { ...base, statement_sha256: sha256HexSync(canonicalJson(base)) };
}

export const RF_STATEMENTS: RapidFireStatement[] = SPECS.map(statement);

export function rapidFireFile(statements: RapidFireStatement[] = RF_STATEMENTS): RapidFireFile {
  return {
    schema: 'aibx-review-rapid-fire',
    schema_version: 1,
    set_sha256: setSha256(statements),
    data_release: 'rel-0123456789ab',
    built_at: '2026-11-20T00:00:00Z',
    statements,
  };
}
