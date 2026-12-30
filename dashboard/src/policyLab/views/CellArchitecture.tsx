// The policy architecture of one country x technology x stage cell: strength (with its unknown-evidence range),
// Fit / Force / Delivery, the need vector against coverage, uncovered and gateway constraints, duplication and
// other flags, the strongest policies, the exact contributions behind each coverage figure, and the policy gap.

import { Link } from 'react-router';
import { fmt, pct, STATUS_LABEL, type CellResult, type PolicyRecord } from '../data.ts';
import { Bar, ConfidenceTag, RowsTable, Section, StatusBadge } from '../parts.tsx';

export function CellArchitecture({ cell, records, policyHref }: { cell: CellResult; records: PolicyRecord[]; policyHref: (policyId: string) => string }) {
  const s = cell.summary;
  const recs = records.filter((r) => cell.policy_scores.some((p) => p.policy_id === r.policy_id));
  const critical = new Set(cell.flags.filter((f) => f.flag === 'critical_uncovered').map((f) => f.item));
  return (
    <div className="space-y-6" data-testid="cell-architecture">
      <Section title={`${cell.country} | ${cell.tech} | ${cell.stage}`}>
        <div className="flex flex-wrap items-baseline gap-4">
          <div>
            <div className="text-xs text-paper-mute">Policy strength (0-100)</div>
            <div className="tabular text-3xl text-paper" data-testid="cell-strength">{fmt(s.strength)}</div>
            {s.strength_lower != null && (
              <div className="tabular text-xs text-paper-mute" data-testid="cell-range">
                range {fmt(s.strength_lower)}-{fmt(s.strength_upper)} if unknown evidence were 0 or full
              </div>
            )}
          </div>
          {s.intensity != null && (
            <div>
              <div className="text-xs text-paper-mute">Support intensity (0-100)</div>
              <div className="tabular text-3xl text-paper" data-testid="cell-intensity">{fmt(s.intensity)}</div>
              <div className="text-xs text-paper-mute" data-testid="cell-pattern">{s.support_pattern_label ?? ''}</div>
            </div>
          )}
          <div className="space-y-1">
            <StatusBadge status={s.display_status} />
            <div>
              <ConfidenceTag value={s.confidence} />
              {s.completeness != null && <span className="ml-2 text-xs text-paper-mute">completeness {pct(s.completeness)}</span>}
            </div>
            <div className="text-xs text-paper-mute">
              Maturity: {cell.maturity ?? 'not set'} ({cell.maturity_confidence ?? '–'} confidence) · competitive position:{' '}
              {cell.competitive_position ?? 'not applied'} · demand base: {cell.demand_base ?? 'not set'} · objectives: {cell.objectives.join(', ') || 'not set'}
            </div>
          </div>
        </div>
        {s.gateway_capped && (
          <p className="mt-3 text-sm text-alert">
            Capped: a gateway constraint is barely covered (score before the cap {fmt(s.strength_before_gateway_cap)}).
          </p>
        )}
        {cell.status === 'no_need_profile' && (
          <p className="mt-3 text-sm text-alert">No need profile exists for this technology and stage, so constraint coverage cannot be computed.</p>
        )}
        {s.pillars && (
          <table className="data-table mt-4 text-sm">
            <tbody>
              {s.pillars.map((p) => (
                <tr key={p.pillar}>
                  <td className="text-paper-dim">{p.label}</td>
                  <td className="tabular">{fmt(p.value, 1)} / {p.max}</td>
                  <td><Bar value={p.value} max={p.max} /></td>
                </tr>
              ))}
            </tbody>
          </table>
        )}
        <p className="mt-2 text-xs text-paper-mute">
          Fit / Force / Delivery here are the contribution-weighted averages of the cell's policies; the strength itself is the need-weighted coverage below, not an average of policy scores.
        </p>
      </Section>

      <Section title="Policy gap" note="Gap = strategic need (AIB) × (1 − strength / 100). Need comes from the AIB analysis; this module never computes it.">
        <p className="text-sm text-paper-dim" data-testid="cell-gap">
          Need {fmt(cell.gap.need, 2)} · gap {fmt(cell.gap.gap, 2)} · {cell.gap.quadrant_label ?? 'need not joined for this cell'}
          {cell.gap.required_strength != null && (
            <>
              {' '}· competitiveness: needs about {fmt(cell.gap.required_strength, 0)}, gap {fmt(cell.gap.competitiveness_gap, 0)} ·{' '}
              {cell.gap.competitiveness_label}
            </>
          )}
        </p>
      </Section>

      {cell.intensity && cell.intensity.length > 0 && (
        <Section
          title="Support intensity"
          note="How much active support reaches the cell, whatever its fit to the needs: reach x mapping confidence x coverage x legal form x status. Only the strongest record per mechanism counts; mechanisms combine with diminishing returns. Dollar values are not scored."
        >
          <div className="overflow-x-auto">
            <table className="data-table w-full text-sm" data-testid="intensity-table">
              <thead>
                <tr>
                  <th className="text-left">Policy</th>
                  <th className="text-left">Mechanism</th>
                  <th className="text-left">Reach</th>
                  <th className="text-left">Coverage</th>
                  <th className="text-left">Legal form</th>
                  <th className="text-left">Status</th>
                  <th className="text-left">Contribution</th>
                </tr>
              </thead>
              <tbody>
                {cell.intensity.map((r) => (
                  <tr key={r.policy_id}>
                    <td><Link className="link" to={policyHref(r.policy_id)}>{r.policy_id}</Link></td>
                    <td className="text-xs text-paper-mute">{r.mechanism}</td>
                    <td className="text-xs">{r.reach}, {r.mapping_confidence}</td>
                    <td className="tabular">{fmt(r.coverage_factor, 2)}</td>
                    <td className="tabular">{fmt(r.legal_factor, 2)}</td>
                    <td className="tabular">{fmt(r.status_factor, 2)}</td>
                    <td className="tabular">{fmt(100 * r.i)} <Bar value={r.i} max={1} /></td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
          {s.known_value_usd != null && (
            <p className="mt-2 text-xs text-paper-mute">
              Known value of these records: USD {fmt(s.known_value_usd / 1e6)}m (whole records, not split across the cells they reach; not scored).
            </p>
          )}
        </Section>
      )}

      {cell.coverage.length > 0 && (
        <Section title="Constraint need vs coverage" note="Need weights sum to 1. A constraint's coverage is its best single policy; several policies on the same constraint do not add up.">
          <div className="overflow-x-auto">
            <table className="data-table w-full text-sm" data-testid="coverage-table">
              <thead>
                <tr>
                  <th className="text-left">Constraint</th>
                  <th className="text-left">Need weight</th>
                  <th className="text-left">Coverage (range)</th>
                  <th className="text-left">Best policy</th>
                  <th className="text-left">Mechanisms</th>
                </tr>
              </thead>
              <tbody>
                {cell.coverage.map((c) => (
                  <tr key={c.constraint_id} className={critical.has(c.constraint_id) ? 'text-alert' : undefined}>
                    <td>
                      {c.label}
                      {c.gateway && <span className="ml-2 text-xs text-signal">gateway</span>}
                      {critical.has(c.constraint_id) && <span className="ml-2 text-xs">critical, uncovered</span>}
                      {c.weight === 0 && <div className="text-xs text-paper-mute">not in this cell's need vector</div>}
                    </td>
                    <td className="tabular">{fmt(c.weight, 2)} <Bar value={c.weight} max={1} /></td>
                    <td className="tabular">
                      {pct(c.coverage)} <span className="text-xs text-paper-mute">({pct(c.coverage_lower)}-{pct(c.coverage_upper)})</span>{' '}
                      <Bar value={c.coverage} max={1} lower={c.coverage_lower} upper={c.coverage_upper} />
                    </td>
                    <td>{c.best_policy ? <Link className="link" to={policyHref(c.best_policy)}>{c.best_policy}</Link> : '–'}</td>
                    <td className="text-xs text-paper-mute">{c.mechanisms || '–'}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </Section>
      )}

      <Section title="Flags">
        {cell.flags.length ? (
          <ul className="space-y-1 text-sm" data-testid="cell-flags">
            {cell.flags.map((f, i) => (
              <li key={i}>
                <span className={f.severity === 'high' ? 'text-alert' : 'text-paper'}>{f.flag.replace(/_/g, ' ')}</span>
                <span className="text-paper-dim"> · {f.message}</span>
              </li>
            ))}
          </ul>
        ) : (
          <p className="text-sm text-paper-mute">{s.display_status === 'no_records' ? STATUS_LABEL.no_records : 'No flags.'}</p>
        )}
      </Section>

      {cell.strongest.length > 0 && (
        <Section title="Policies in this cell, by need-weighted contribution">
          <table className="data-table w-full text-sm">
            <thead>
              <tr>
                <th className="text-left">Policy</th>
                <th className="text-left">Need-weighted contribution</th>
                <th className="text-left">Policy score</th>
                <th className="text-left">Evidence</th>
              </tr>
            </thead>
            <tbody>
              {cell.strongest.map((p) => (
                <tr key={p.policy_id}>
                  <td>
                    <Link className="link" to={policyHref(p.policy_id)}>{p.policy_id}</Link>
                    <div className="text-xs text-paper-mute">{recs.find((r) => r.policy_id === p.policy_id)?.policy_name}</div>
                  </td>
                  <td className="tabular">{fmt(p.need_weighted_contribution, 3)}</td>
                  <td className="tabular">{fmt(p.final_score)}</td>
                  <td className="text-xs text-paper-mute">{STATUS_LABEL[p.display_status] ?? p.display_status}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </Section>
      )}

      {cell.contributions.length > 0 && (
        <Section title="Aggregation trace" note="e = constraint fit/3 × context fit × strength × cap ratio. Unknown factors make e unknown (–); the range uses 0 and the maximum for them.">
          <details>
            <summary className="link cursor-pointer text-sm">Show every policy × constraint contribution</summary>
            <RowsTable rows={cell.contributions as unknown as Record<string, unknown>[]} testId="contrib-table" />
          </details>
        </Section>
      )}

      {cell.spillovers_in.length > 0 && (
        <Section title="Spillovers onto this cell" note="Recorded, not scored: effects of policies aimed elsewhere (for example a tariff raising deployment costs).">
          <RowsTable rows={cell.spillovers_in as unknown as Record<string, unknown>[]} />
        </Section>
      )}

      <Section title="Effectiveness (ex post)" note="Not scored. Strength is an ex-ante judgement of design and force; outcomes are tracked separately once the metrics exist.">
        <p className="text-xs text-paper-mute">
          {cell.effectiveness.length} planned metrics: {Array.from(new Set(cell.effectiveness.map((e) => e.family))).join(', ')}.
        </p>
      </Section>
    </div>
  );
}
