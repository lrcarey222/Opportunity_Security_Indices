// One supply-chain step's policy strength read against every goal: the Country module's choice and need, the
// competitiveness its position asks for, and the roles the AIB gives the economy; then the programmes doing the most
// there, and a link to the full decomposition in the policy-strength lab. Shared by the Country and Sector cards.

import { Link } from 'react-router';
import { CAVEAT_KIND_LABEL, caveatsFor, policyCaveat } from '../content/policyCaveats.ts';
import { stageDisplay } from '../lib/stages.ts';
import { VERB_LABEL } from '../posture/grammar.ts';
import type { Verb } from '../posture/contract.ts';
import { CLASS_FILL, GOAL_SHORT, gapReading, gapText, labPath, PATTERN_WORDS, POSITION_WORDS, type CountrySlice, type GoalId, type Measure, type StrengthCell } from './data.ts';

type Classes = CountrySlice['classes'];
const fmt = (v: number | null | undefined) => (v == null || !Number.isFinite(v) ? '–' : String(Math.round(v)));
const verbWord = (v: string | null) => (v ? (VERB_LABEL[v as Verb] ?? v) : 'not assessed');

function goalWhat(c: StrengthCell, g: GoalId): string {
  switch (g) {
    case 'choice':
      return c.verb ? `Choice: ${verbWord(c.verb)}` : 'No choice assessed';
    case 'need':
      return c.need == null ? 'Need not assessed' : `Need ${c.need.toFixed(2)} (0-1)`;
    case 'competitiveness':
      return c.pos ? `Position: ${POSITION_WORDS[c.pos] ?? c.pos}; choice ${verbWord(c.verb)}` : 'Not assessed at this step';
    case 'aib_role':
      return c.roles.length ? c.roles.join('; ') : 'No supplier, host, partner or demand-anchor role here';
  }
}

export function ClassChip({ cls, label }: { cls: keyof typeof CLASS_FILL; label: string }) {
  return (
    <span className="inline-block px-1.5 py-0.5 text-xs text-paper" style={{ background: CLASS_FILL[cls], border: cls === 'not_assessed' ? '1px solid var(--hairline)' : undefined }}>
      {label}
    </span>
  );
}

export function CellDetail({ cell, classes, set, iso3, country, measure = 'strength', title }: {
  cell: StrengthCell; classes: Classes; set: string; iso3: string; country: string; measure?: Measure; title?: string;
}) {
  const goals: GoalId[] = ['choice', 'need', 'competitiveness', 'aib_role'];
  const label = measure === 'strength' ? 'Policy strength' : 'Support intensity';
  return (
    <div className="space-y-4 border-t hairline pt-4" data-testid="strength-detail">
      <div>
        <h4 className="text-base font-medium text-paper">{title ?? `${country}: ${cell.tech} · ${stageDisplay(cell.stage)}`}</h4>
        <p className="mt-1 text-xs text-paper-mute">
          Choice: {verbWord(cell.verb)} · {cell.pos ? `position: ${POSITION_WORDS[cell.pos] ?? cell.pos} · ` : ''}
          {cell.n} policy record{cell.n === 1 ? '' : 's'} reach this step
        </p>
      </div>
      <div className="flex flex-wrap gap-x-8 gap-y-2">
        <div>
          <div className="text-xs text-paper-mute">Policy strength (0-100)</div>
          <div className="tabular text-2xl text-paper" data-testid="detail-strength">{cell.n ? fmt(cell.s) : '–'}</div>
          {cell.n > 0 && cell.sl != null && <div className="tabular text-xs text-paper-mute">range {fmt(cell.sl)}-{fmt(cell.su)} with unknown evidence</div>}
        </div>
        <div>
          <div className="text-xs text-paper-mute">Support intensity (0-100)</div>
          <div className="tabular text-2xl text-paper">{cell.n ? fmt(cell.i) : '–'}</div>
          <div className="text-xs text-paper-mute">{PATTERN_WORDS[cell.pat ?? ''] ?? ''}</div>
        </div>
      </div>
      <div className="overflow-x-auto">
        <table className="data-table w-full text-sm" data-testid="detail-goals">
          <caption className="sr-only">{`${country}: ${cell.tech}, ${stageDisplay(cell.stage)}: ${label.toLowerCase()} against each goal`}</caption>
          <thead>
            <tr>
              <th className="text-left">Goal</th>
              <th className="text-left">What it reads</th>
              <th className="text-right">Asks for</th>
              <th className="text-right">{label}</th>
              <th className="text-right">Gap</th>
              <th className="text-left">Reading</th>
            </tr>
          </thead>
          <tbody>
            {goals.map((g) => {
              const r = gapReading(cell, g, measure, classes);
              return (
                <tr key={g}>
                  <td>{GOAL_SHORT[g]}</td>
                  <td className="text-xs text-paper-dim">{goalWhat(cell, g)}</td>
                  <td className="tabular text-right">{fmt(r.required)}</td>
                  <td className="tabular text-right">{fmt(r.measured)}</td>
                  <td className="tabular text-right">{gapText(r)}</td>
                  <td>
                    <ClassChip cls={r.cls} label={classes.labels[r.cls]} />
                  </td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>
      <div>
        <h5 className="text-sm font-medium text-paper">Programmes doing the most here</h5>
        {cell.top.length ? (
          <ol className="mt-1 list-decimal space-y-1 pl-5 text-sm text-paper-dim" data-testid="detail-programmes">
            {cell.top.map((t) => (
              <li key={t.id}>
                {t.name} <span className="text-xs text-paper-mute">(adds {fmt(t.s)} to strength, {fmt(t.i)} to intensity)</span>
                {policyCaveat(t.id) && (
                  <span className="ml-1 inline-block border hairline px-1 text-xs text-paper-mute" title={policyCaveat(t.id)?.text} data-testid={`caveat-chip-${t.id}`}>
                    {policyCaveat(t.id)?.label}
                  </span>
                )}
              </li>
            ))}
          </ol>
        ) : (
          <p className="mt-1 text-sm text-paper-mute">No policy record reaches this step.</p>
        )}
        {caveatsFor(cell.top.map((t) => t.id)).map((c) => (
          <p key={c.label} className="mt-1 text-xs text-paper-mute" data-testid="detail-caveat">
            <span className="text-paper-dim">{CAVEAT_KIND_LABEL[c.kind]} (checked {c.as_of}):</span> {c.text} Source: {c.source}.
          </p>
        ))}
      </div>
      <p className="text-xs text-paper-mute">
        <Link className="link" to={labPath(set, iso3, cell.tech, cell.stage)}>
          See the full scoring for this step
        </Link>{' '}
        (sub-scores, the step&apos;s needs and how each programme covers them).
      </p>
    </div>
  );
}
