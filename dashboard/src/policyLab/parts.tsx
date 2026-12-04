// Small display parts of the Industrial Policy Strength lab: bars, badges and the sub-score table.

import type { ReactNode } from 'react';
import { fmt, STATUS_LABEL, type Confidence, type Subscore } from './data.ts';

/** A horizontal bar for a value out of a maximum, with an optional range (lower-upper) behind it. */
export function Bar({ value, max, lower, upper, testId }: { value: number | null; max: number; lower?: number | null; upper?: number | null; testId?: string }) {
  const w = (x: number | null | undefined) => `${Math.max(0, Math.min(100, ((x ?? 0) / max) * 100))}%`;
  return (
    <span className="relative inline-block h-2 w-32 rounded-sm bg-ink-800 align-middle" data-testid={testId} aria-hidden="true">
      {lower != null && upper != null && (
        <span className="absolute top-0 h-2 rounded-sm bg-ink-600" style={{ left: w(lower), width: `calc(${w(upper)} - ${w(lower)})` }} />
      )}
      <span className="absolute left-0 top-0 h-2 rounded-sm bg-signal" style={{ width: w(value) }} />
    </span>
  );
}

const CONF_CLASS: Record<string, string> = {
  high: 'text-paper',
  medium: 'text-paper-dim',
  low: 'text-paper-mute',
  insufficient: 'text-alert',
};

export function ConfidenceTag({ value }: { value: Confidence | string | null | undefined }) {
  const v = value ?? 'insufficient';
  return <span className={`text-xs ${CONF_CLASS[v] ?? 'text-paper-mute'}`}>{v} confidence</span>;
}

export function StatusBadge({ status }: { status: string }) {
  const warn = status !== 'complete';
  return (
    <span className={`rounded-sm px-2 py-0.5 text-xs ${warn ? 'border border-alert text-alert' : 'border border-hairline text-paper-dim'}`} data-testid="display-status">
      {STATUS_LABEL[status] ?? status}
    </span>
  );
}

export function Section({ title, children, note }: { title: string; children: ReactNode; note?: ReactNode }) {
  return (
    <section className="panel min-w-0 p-4">
      <h3 className="eyebrow mb-2">{title}</h3>
      {note && <p className="mb-3 text-sm text-paper-dim">{note}</p>}
      {children}
    </section>
  );
}

const STATUS_TEXT: Record<string, string> = { observed: 'observed', partial: 'partly observed', unknown: 'UNKNOWN', not_applicable: 'n/a' };

/** One row per sub-score: score or UNKNOWN, confidence, reasoning, missing evidence and sources. */
export function SubscoreTable({ subs }: { subs: Subscore[] }) {
  return (
    <div className="overflow-x-auto">
      <table className="data-table w-full text-sm">
        <thead>
          <tr>
            <th className="text-left">Sub-score</th>
            <th className="text-left">Score</th>
            <th className="text-left">Status</th>
            <th className="text-left">Reasoning</th>
            <th className="text-left">Missing evidence</th>
          </tr>
        </thead>
        <tbody>
          {subs.map((s) => (
            <tr key={s.id} data-testid={`sub-${s.id}`}>
              <td>
                <div className="text-paper">{s.label}</div>
                <div className="text-xs text-paper-mute">{s.pillar}</div>
              </td>
              <td className="tabular whitespace-nowrap">
                {s.status === 'unknown' || s.status === 'not_applicable' ? (
                  <span className="text-paper-mute">– / {s.max}</span>
                ) : (
                  <>
                    {fmt(s.score, 1)} / {s.status === 'partial' ? `${s.observed_max} of ${s.max}` : s.max}
                  </>
                )}
                <div>
                  <Bar value={s.score} max={s.max} />
                </div>
              </td>
              <td>
                <div className={s.status === 'unknown' ? 'text-alert' : 'text-paper-dim'}>{STATUS_TEXT[s.status] ?? s.status}</div>
                {s.status !== 'not_applicable' && <ConfidenceTag value={s.confidence} />}
              </td>
              <td className="max-w-md text-paper-dim">
                {s.reasoning}
                {s.evidence.length > 0 && <div className="mt-1 text-xs text-paper-mute">Evidence: {s.evidence.join(' | ')}</div>}
                {s.source.length > 0 && <div className="text-xs text-paper-mute">Source: {s.source.join(', ')}</div>}
              </td>
              <td className="text-xs text-paper-mute">{s.missing_fields.join(', ') || '–'}</td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/** A plain table of rows (for the debug view): every column, values as text. */
export function RowsTable({ rows, columns, testId }: { rows: Record<string, unknown>[]; columns?: string[]; testId?: string }) {
  if (!rows.length) return <p className="text-sm text-paper-mute">None.</p>;
  const cols = columns ?? Object.keys(rows[0]);
  const show = (v: unknown) => (v == null ? '–' : typeof v === 'number' ? (Number.isInteger(v) ? String(v) : v.toFixed(3)) : String(v));
  return (
    <div className="overflow-x-auto">
      <table className="data-table w-full text-xs" data-testid={testId}>
        <thead>
          <tr>{cols.map((c) => <th key={c} className="text-left">{c}</th>)}</tr>
        </thead>
        <tbody>
          {rows.map((r, i) => (
            <tr key={i}>{cols.map((c) => <td key={c} className={typeof r[c] === 'number' ? 'tabular' : 'text-paper-dim'}>{show(r[c])}</td>)}</tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}
