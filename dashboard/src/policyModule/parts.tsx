// Shared parts of the policy-module sandbox: the coloured matrix, the legend, the controls and the cell panel that
// reads one cell against every goal lens.

import { Link } from 'react-router';
import { CAVEAT_KIND_LABEL, caveatsFor, policyCaveat } from '../content/policyCaveats.ts';
import { fmt } from '../policyLab/data.ts';
import {
  ALIGNMENT_LABEL, assess, CLASS_STYLE, goalWords, levelStyle, PATTERN_LABEL, VERB_LABEL,
  type GapClass, type LensId, type MeasureId, type ModuleCell, type PolicyModuleBundle,
} from './data.ts';

export type Display = 'gap' | 'level';

/** Points short of the goal (−n) or above it (+n), rounded first so a sub-point gap reads 0. */
export function gapText(gap: number | null, excess: number | null): string {
  const g = Math.round(gap ?? 0);
  const e = Math.round(excess ?? 0);
  return g > 0 ? `−${g}` : e > 0 ? `+${e}` : '0';
}

export function CellBox({ cell, lens, measure, display, b, onPick, selected }: {
  cell: ModuleCell | undefined; lens: LensId; measure: MeasureId; display: Display; b: PolicyModuleBundle; onPick?: (c: ModuleCell) => void; selected?: boolean;
}) {
  if (!cell) return <td className="text-center text-xs text-paper-mute">–</td>;
  const a = assess(cell, lens, measure, b);
  const level = measure === 'strength' ? cell.strength : cell.intensity;
  const style = display === 'gap' ? { background: CLASS_STYLE[a.cls].bg, color: CLASS_STYLE[a.cls].fg } : levelStyle(cell.n_records ? level : null);
  const text = display === 'gap' ? (a.cls === 'not_assessed' ? '·' : gapText(a.gap, a.excess)) : cell.n_records ? fmt(level) : '–';
  const title = `${cell.iso3} · ${cell.tech} · ${cell.stage}: ${b.measures[measure].label} ${fmt(level)}; required ${fmt(a.required)} (${b.classes.labels[a.cls]})`;
  return (
    <td className="p-0.5">
      <button
        type="button"
        className={`tabular block w-full min-w-[3.25rem] px-1 py-1.5 text-center text-xs ${selected ? 'outline outline-2 outline-signal' : ''}`}
        style={style}
        title={title}
        aria-label={title}
        onClick={() => onPick?.(cell)}
        data-testid={`box-${cell.iso3}-${cell.tech}-${cell.stage}`}
      >
        {text}
      </button>
    </td>
  );
}

export function Legend({ b, display, measure }: { b: PolicyModuleBundle; display: Display; measure: MeasureId }) {
  if (display === 'level')
    return (
      <p className="text-xs text-paper-mute">
        Shade = {b.measures[measure].label.toLowerCase()} (0-100); – = no policy records reach the cell.
      </p>
    );
  return (
    <ul className="flex flex-wrap gap-3 text-xs text-paper-dim" data-testid="class-legend">
      {b.classes.order.map((c) => (
        <li key={c} className="flex items-center gap-1">
          <span className="inline-block h-3 w-4" style={{ background: CLASS_STYLE[c].bg, border: c === 'not_assessed' ? '1px solid var(--hairline)' : undefined }} />
          {b.classes.labels[c]}
        </li>
      ))}
      <li className="text-paper-mute">Number: points short of the goal (−) or above it (+).</li>
    </ul>
  );
}

export function Controls({ b, lens, measure, display, set }: {
  b: PolicyModuleBundle; lens: LensId; measure: MeasureId; display: Display; set: (k: string, v: string) => void;
}) {
  return (
    <div className="flex flex-wrap items-end gap-4 text-sm">
      <label className="field block">
        <span className="mr-2 text-paper-dim">Goal</span>
        <select value={lens} onChange={(e) => set('lens', e.target.value)} aria-label="Goal">
          {b.lenses.map((l) => (
            <option key={l.id} value={l.id}>{l.label}</option>
          ))}
        </select>
      </label>
      <label className="field block">
        <span className="mr-2 text-paper-dim">Policy measure</span>
        <select value={measure} onChange={(e) => set('measure', e.target.value)} aria-label="Policy measure">
          {(Object.keys(b.measures) as MeasureId[]).map((m) => (
            <option key={m} value={m}>{b.measures[m].label}</option>
          ))}
        </select>
      </label>
      <div className="flex gap-1" role="group" aria-label="Show">
        {(['gap', 'level'] as Display[]).map((d) => (
          <button key={d} type="button" className={`btn btn-sm ${display === d ? '' : 'btn-ghost'}`} aria-pressed={display === d} onClick={() => set('show', d)}>
            {d === 'gap' ? 'Gap to goal' : 'Policy level'}
          </button>
        ))}
      </div>
    </div>
  );
}

export function LensNote({ b, lens }: { b: PolicyModuleBundle; lens: LensId }) {
  const l = b.lenses.find((x) => x.id === lens);
  if (!l) return null;
  return (
    <p className="max-w-3xl text-sm text-paper-dim" data-testid="lens-note">
      <span className="text-paper">{l.question}</span> {l.source}.
    </p>
  );
}

export function countClasses(cells: ModuleCell[], lens: LensId, measure: MeasureId, b: PolicyModuleBundle): Record<GapClass, number> {
  const out = Object.fromEntries(b.classes.order.map((c) => [c, 0])) as Record<GapClass, number>;
  for (const c of cells) out[assess(c, lens, measure, b).cls] += 1;
  return out;
}

/** One cell against every goal: the measured policy, each lens's requirement and gap, the goals' sources, the top policies. */
export function CellPanel({ cell, b, measure, methodHref, labHref }: { cell: ModuleCell; b: PolicyModuleBundle; measure: MeasureId; methodHref?: string; labHref: string }) {
  const country = b.countries.find((c) => c.iso3 === cell.iso3);
  return (
    <section className="panel min-w-0 space-y-4 p-4" data-testid="cell-panel">
      <div>
        <h3 className="eyebrow">{country?.label ?? cell.iso3} · {cell.tech} · {cell.stage}</h3>
        <div className="mt-2 flex flex-wrap gap-6">
          <div>
            <div className="text-xs text-paper-mute">Policy strength</div>
            <div className="tabular text-2xl text-paper" data-testid="panel-strength">{cell.n_records ? fmt(cell.strength) : '–'}</div>
            {cell.strength_lower != null && <div className="tabular text-xs text-paper-mute">range {fmt(cell.strength_lower)}-{fmt(cell.strength_upper)}</div>}
          </div>
          <div>
            <div className="text-xs text-paper-mute">Support intensity</div>
            <div className="tabular text-2xl text-paper">{cell.n_records ? fmt(cell.intensity) : '–'}</div>
            <div className="text-xs text-paper-mute">{PATTERN_LABEL[cell.support_pattern ?? ''] ?? ''}</div>
          </div>
          <div className="text-xs text-paper-dim">
            <div>{cell.n_records} policy records · {cell.confidence ?? '–'} confidence</div>
            <div>Maturity {cell.maturity ?? '–'} · position {cell.competitive_position ?? 'n/a'}</div>
            <div>Country module: {VERB_LABEL[cell.verb ?? 'not_assessed'] ?? cell.verb} · its own policy read: {ALIGNMENT_LABEL[cell.alignment ?? ''] ?? cell.alignment ?? '–'}</div>
          </div>
        </div>
      </div>

      <div className="overflow-x-auto">
        <table className="data-table w-full text-sm" data-testid="lens-table">
          <thead>
            <tr>
              <th className="text-left">Goal</th>
              <th className="text-left">What the goal reads</th>
              <th className="text-left">Requires</th>
              <th className="text-left">{b.measures[measure].label}</th>
              <th className="text-left">Gap</th>
              <th className="text-left">Reading</th>
            </tr>
          </thead>
          <tbody>
            {b.lenses.map((l) => {
              const a = assess(cell, l.id, measure, b);
              return (
                <tr key={l.id}>
                  <td>{l.label}</td>
                  <td className="text-xs text-paper-dim">{goalWords(cell, l.id)}</td>
                  <td className="tabular">{fmt(a.required)}</td>
                  <td className="tabular">{fmt(a.measured)}</td>
                  <td className="tabular">{a.gap == null ? '–' : gapText(a.gap, a.excess)}</td>
                  <td>
                    <span className="inline-block px-1.5 py-0.5 text-xs" style={{ background: CLASS_STYLE[a.cls].bg, color: CLASS_STYLE[a.cls].fg }}>
                      {b.classes.labels[a.cls]}
                    </span>
                  </td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>

      {cell.roles.length > 0 && (
        <div>
          <h4 className="eyebrow mb-1">AIB compact roles on this cell</h4>
          <ul className="space-y-0.5 text-sm text-paper-dim" data-testid="panel-roles">
            {cell.roles.map((r, i) => (
              <li key={i}>
                <span className="text-paper">{r.role}</span> in {r.compact} <span className="text-xs text-paper-mute">({r.compact_name}; {r.role_class === 'none' ? 'no requirement' : `${r.role_class} role`}{r.member ? ', member' : ''})</span>
              </li>
            ))}
          </ul>
        </div>
      )}

      <div>
        <h4 className="eyebrow mb-1">Policies doing the most here</h4>
        {cell.top.length ? (
          <table className="data-table w-full text-sm">
            <thead>
              <tr>
                <th className="text-left">Policy</th>
                <th className="text-left">To strength</th>
                <th className="text-left">To intensity</th>
              </tr>
            </thead>
            <tbody>
              {cell.top.map((t) => (
                <tr key={t.policy_id}>
                  <td>
                    <div className="text-paper">{t.policy_id}</div>
                    <div className="text-xs text-paper-mute">{t.name}</div>
                    {policyCaveat(t.policy_id) && (
                      <span className="mt-0.5 inline-block border hairline px-1 text-xs text-paper-mute" title={policyCaveat(t.policy_id)?.text} data-testid={`caveat-chip-${t.policy_id}`}>
                        {policyCaveat(t.policy_id)?.label}
                      </span>
                    )}
                  </td>
                  <td className="tabular">{fmt(t.strength_contribution, 1)}</td>
                  <td className="tabular">{fmt(t.intensity_contribution, 0)}</td>
                </tr>
              ))}
            </tbody>
          </table>
        ) : (
          <p className="text-sm text-paper-mute">No policy records reach this cell.</p>
        )}
        {caveatsFor(cell.top.map((t) => t.policy_id)).map((c) => (
          <p key={c.label} className="mt-2 text-xs text-paper-mute" data-testid="panel-caveat">
            <span className="text-paper-dim">{CAVEAT_KIND_LABEL[c.kind]} (checked {c.as_of}):</span> {c.text} Source: {c.source}.
          </p>
        ))}
      </div>

      <div className="flex flex-wrap gap-3 text-sm">
        {methodHref && <Link className="btn btn-sm" to={methodHref} data-testid="panel-method-link">Step through the methodology for this cell</Link>}
        <Link className="btn btn-sm btn-ghost" to={labHref}>Open in the policy-strength lab</Link>
      </div>
    </section>
  );
}
