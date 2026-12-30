// The methodology and its editable ontology, as the build used them: the 100-point score, caps, the constraint
// taxonomy, instrument archetypes, the three fit matrices, need profiles, sequencing rules and the review queue.

import { useMemo, useState } from 'react';
import { MATURITY_IDS, type PolicyStrengthBundle, type Row } from '../data.ts';
import { RowsTable, Section } from '../parts.tsx';

function FitGrid({ rows, cols, testId }: { rows: Row[]; cols: readonly string[]; testId: string }) {
  const cls = (v: unknown) => (v == null ? 'text-alert' : v === 3 ? 'text-paper' : v === 0 ? 'text-paper-mute' : 'text-paper-dim');
  return (
    <div className="overflow-x-auto">
      <table className="data-table w-full text-xs" data-testid={testId}>
        <thead>
          <tr>
            <th className="text-left">Instrument</th>
            {cols.map((c) => <th key={c}>{c}</th>)}
            <th className="text-left">Rationale</th>
          </tr>
        </thead>
        <tbody>
          {rows.map((r) => (
            <tr key={String(r.instrument_id)}>
              <td className="text-paper">{String(r.instrument_id)}</td>
              {cols.map((c) => <td key={c} className={`tabular text-center ${cls(r[c])}`}>{r[c] == null ? '?' : String(r[c])}</td>)}
              <td className="max-w-md text-paper-dim">
                {String(r.rationale)}
                <span className="ml-1 text-paper-mute">({String(r.confidence)}; {String(r.review_status)})</span>
              </td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

export function MethodologyDebug({ bundle }: { bundle: PolicyStrengthBundle }) {
  const [inst, setInst] = useState<string>('');
  const m = bundle.methodology;
  const subs = Object.entries(m.subscores).map(([id, s]) => ({ id, pillar: s.pillar, label: s.label, max: s.max, question: s.question }));
  const caps = Object.entries(m.caps).map(([id, c]) => ({ id, label: c.label, max_score: c.max_score }));
  const constraintRows = useMemo(
    () => bundle.matrices.constraint.filter((r) => !inst || r.instrument_id === inst),
    [bundle.matrices.constraint, inst],
  );
  return (
    <div className="space-y-6" data-testid="methodology-debug">
      <Section title={`Methodology ${bundle.methodology_version}`} note={`Config fingerprint ${bundle.config_fingerprint}. Changing any file in config/industrial_policy/ requires a new version record.`}>
        <RowsTable rows={subs} testId="subscore-defs" />
      </Section>
      <Section title="Hard caps">
        <RowsTable rows={caps} />
      </Section>
      <Section title="Aggregation parameters">
        <RowsTable rows={Object.entries(m.aggregation).map(([k, v]) => ({ parameter: k, value: v }))} />
      </Section>
      <Section title="Constraint taxonomy" note="Families -> constraints (derived from the 21 problems of the Indian Handbook of Energy Transition Policies and CATF's bankability risks).">
        <RowsTable rows={bundle.ontology.families} columns={['family_id', 'label', 'description']} />
        <div className="mt-3">
          <RowsTable rows={bundle.ontology.constraints} columns={['constraint_id', 'family_id', 'label', 'problem_type', 'handbook_chapter', 'catf_risk']} testId="constraints" />
        </div>
      </Section>
      <Section title="Instrument archetypes">
        <RowsTable rows={bundle.ontology.instruments} columns={['instrument_id', 'name', 'primary_mechanism', 'primary_constraints', 'secondary_constraints', 'typical_maturity_fit', 'typical_supply_chain_fit', 'conditionality_relevant']} testId="instruments" />
      </Section>
      <Section title="Matrix: instrument × maturity" note="0 poor · 1 weak · 2 useful · 3 strong · ? open judgement (in the review queue). Shown for reference: not scored since 0.10.0.">
        <FitGrid rows={bundle.matrices.maturity} cols={MATURITY_IDS} testId="matrix-maturity" />
      </Section>
      <Section title="Matrix: instrument × supply-chain stage">
        <FitGrid rows={bundle.matrices.stage} cols={bundle.ontology.stages} testId="matrix-stage" />
      </Section>
      <Section title="Matrix: instrument × constraint" note="Only judged pairs are listed; an unlisted pair is not assessed (unknown), not zero.">
        <label className="field mb-2 block text-sm">
          <span className="mr-2 text-paper-dim">Instrument</span>
          <select className="max-w-full" value={inst} onChange={(e) => setInst(e.target.value)} aria-label="Filter the constraint matrix by instrument">
            <option value="">All</option>
            {bundle.ontology.instruments.map((r) => (
              <option key={String(r.instrument_id)} value={String(r.instrument_id)}>{String(r.instrument_id)}</option>
            ))}
          </select>
        </label>
        <RowsTable rows={constraintRows} testId="matrix-constraint" />
      </Section>
      <Section title="Need profiles (draft)">
        <RowsTable rows={bundle.need_profiles} columns={['profile_id', 'tech', 'stage', 'constraint_id', 'weight', 'gateway', 'confidence', 'rationale', 'sources']} />
      </Section>
      <Section title="Sequencing rules" note="Shown for reference: replaced by gateway requirements in 0.10.0, which are reported in the build outputs and not scored.">
        <RowsTable rows={bundle.ontology.sequencing} />
      </Section>
      <Section title={`Review queue (${bundle.review_queue.length})`} note="Open judgements NEIS should settle before the US pilot.">
        <RowsTable rows={bundle.review_queue} testId="review-queue" />
      </Section>
    </div>
  );
}
