// One policy in one cell: the record as the source gives it, the 13 sub-scores with their reasoning and missing
// evidence, the caps, the score and its range, and the evidence items behind it.

import { fmt, pct, type CellResult, type PolicyRecord, type PolicyScore } from '../data.ts';
import { Bar, ConfidenceTag, RowsTable, Section, StatusBadge, SubscoreTable } from '../parts.tsx';

export function PolicyInspector({ score, cell, record }: { score: PolicyScore; cell: CellResult; record: PolicyRecord | undefined }) {
  const binding = score.subscores.find((s) => s.id === 'binding_constraint');
  return (
    <div className="space-y-6" data-testid="policy-inspector">
      <Section title={`${score.policy_id} in ${cell.tech} | ${cell.stage}`}>
        {record && (
          <div className="space-y-1 text-sm">
            <div className="text-base text-paper">{record.policy_name}</div>
            <div className="text-paper-dim">
              Instrument: <span className="text-paper">{record.instrument_archetype ?? 'unknown'}</span>
              {record.instrument_type_raw && <span className="text-paper-mute"> (source: {record.instrument_type_raw})</span>}
              {!record.operational && <span className="ml-2 text-alert">not an operational instrument</span>}
            </div>
            <div className="text-paper-dim">
              Status {record.status ?? '–'} · announced {record.announcement_date ?? '–'} · implemented {record.implementation_date ?? '–'}
              {record.financial_value_usd != null && <> · value ${(record.financial_value_usd / 1e6).toLocaleString('en-US', { maximumFractionDigits: 0 })}m</>}
            </div>
            <div className="text-paper-dim">
              Reaches:{' '}
              {record.mappings.map((m) => `${m.tech} | ${m.stage} (${m.reach})`).join('; ')}
            </div>
            <div className="text-paper-dim">Objectives: {record.stated_objectives.join(', ') || '–'}</div>
            <div className="text-xs text-paper-mute">
              Source {record.source_database ?? '–'}: {record.source_ids.join(', ')}{' '}
              {record.source_url && (
                <a className="link" href={record.source_url} target="_blank" rel="noreferrer">link</a>
              )}
              {record.record_status && <> · {record.record_status}</>}
            </div>
            {record.analyst_notes && <div className="text-xs text-paper-mute">Note: {record.analyst_notes}</div>}
          </div>
        )}
      </Section>

      <Section title="Score">
        <div className="flex flex-wrap items-baseline gap-4">
          <div>
            <div className="text-xs text-paper-mute">Final score (observed evidence)</div>
            <div className="tabular text-3xl text-paper" data-testid="policy-final">{fmt(score.final_score)}</div>
            <div className="tabular text-xs text-paper-mute">
              range {fmt(score.final_lower)}-{fmt(score.final_upper)} · before caps {fmt(score.pre_cap_score)}
            </div>
          </div>
          <div className="space-y-1">
            <StatusBadge status={score.display_status} />
            <div>
              <ConfidenceTag value={score.confidence} />
              <span className="ml-2 text-xs text-paper-mute">completeness {pct(score.completeness)}</span>
            </div>
          </div>
        </div>
        <table className="data-table mt-4 text-sm">
          <tbody>
            {score.pillars.map((p) => (
              <tr key={p.pillar}>
                <td className="text-paper-dim">{p.label}</td>
                <td className="tabular">{fmt(p.points, 1)} of {p.observed_max} observed (max {p.max})</td>
                <td><Bar value={p.points} max={p.max} lower={p.points} upper={p.points + p.max - p.observed_max} /></td>
              </tr>
            ))}
          </tbody>
        </table>
        {score.caps_triggered.length > 0 && (
          <ul className="mt-3 space-y-1 text-sm" data-testid="policy-caps">
            {score.caps_triggered.map((c) => (
              <li key={c.cap_id} className="text-alert">
                Cap {c.max_score}: {c.label}. <span className="text-paper-dim">{c.reason}</span>
              </li>
            ))}
          </ul>
        )}
        <p className="mt-3 text-sm text-paper-dim">{score.explanation}</p>
      </Section>

      <Section title="Sub-scores">
        <SubscoreTable subs={score.subscores} />
      </Section>

      {binding?.detail && binding.detail.length > 0 && (
        <Section title="Binding-constraint detail" note="Value = (need weight / largest weight) × fit / 3; the sub-score takes the best constraint.">
          <RowsTable rows={binding.detail} testId="binding-detail" />
        </Section>
      )}

      {record && (
        <Section title="Evidence items" note="Absent fields are unknown, not zero.">
          <RowsTable
            rows={Object.entries(record.evidence).map(([field, e]) => ({
              field,
              value: Array.isArray(e.value) ? (e.value as unknown[]).join(', ') : String(e.value),
              confidence: e.confidence ?? null,
              source: e.source ?? null,
              evidence: e.evidence ?? null,
            }))}
            testId="evidence-table"
          />
          {record.spillovers.length > 0 && (
            <div className="mt-3">
              <div className="text-xs text-paper-mute">Recorded spillovers</div>
              <RowsTable rows={record.spillovers as unknown as Record<string, unknown>[]} />
            </div>
          )}
        </Section>
      )}
    </div>
  );
}
