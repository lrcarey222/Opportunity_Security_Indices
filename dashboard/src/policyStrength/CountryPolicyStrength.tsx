// Country profile, "Is policy focused on the right places?" (2026-12-04): how strong policy is at each supply-chain step
// of one economy, from the Industrial Policy Strength module, coloured by how it compares with what the economy's own
// choice for the step asks. The steps furthest short of the choice, the steps with heavy but poorly matched support,
// and a picked step's reading against every goal with the programmes doing the most. Lazy (its own chunk, with its
// data), so the Country profile's first view does not grow. G20 economies only; others get a one-line note.

import { useMemo, useState } from 'react';
import { ChartCard } from '../charts/ChartCard.tsx';
import { TableView, type Col } from '../components/TableView.tsx';
import { Segmented } from '../components/ui.tsx';
import { rowsToCsv } from '../lib/csv.ts';
import { stageDisplay, stageRank, STAGE_SHORT, SUPPLY_STAGES, type SupplyStage } from '../lib/stages.ts';
import { VERB_LABEL } from '../posture/grammar.ts';
import type { Verb } from '../posture/contract.ts';
import { CellDetail } from './CellDetail.tsx';
import { CHOICE_CLASS_WORDS, CLASS_FILL, gapReading, gapText, PATTERN_WORDS, useCountryStrength, type GapClass, type Measure, type StrengthCell } from './data.ts';

const fmt = (v: number | null | undefined) => (v == null || !Number.isFinite(v) ? '–' : String(Math.round(v)));
const key = (c: { tech: string; stage: string }) => `${c.tech}|${c.stage}`;
const CLASS_ORDER: GapClass[] = ['large_gap', 'partial_gap', 'on_track', 'beyond_goal', 'little_required', 'not_assessed'];

export default function CountryPolicyStrength({ iso3, name }: { iso3: string; name: string }) {
  const load = useCountryStrength(iso3);
  const [measure, setMeasure] = useState<Measure>('strength');
  const [picked, setPicked] = useState<string | null>(null);
  const d = load.status === 'ready' ? load.data : null;
  const cells = useMemo(() => d?.cells ?? [], [d]);
  const reading = useMemo(() => new Map(cells.map((c) => [key(c), d ? gapReading(c, 'choice', measure, d.classes) : null])), [cells, d, measure]);
  const short = useMemo(
    () => cells.filter((c) => ['large_gap', 'partial_gap'].includes(reading.get(key(c))?.cls ?? '')).sort((a, z) => (reading.get(key(z))?.gap ?? 0) - (reading.get(key(a))?.gap ?? 0)),
    [cells, reading],
  );
  const heavyWeak = useMemo(() => cells.filter((c) => c.pat === 'heavy_unmatched').sort((a, z) => (z.i ?? 0) - (a.i ?? 0)), [cells]);

  if (load.status === 'loading') return <p className="text-sm text-paper-mute">Loading policy strength…</p>;
  if (load.status === 'none')
    return (
      <p className="text-sm text-paper-mute" data-testid="strength-not-covered">
        Policy strength (how well the instruments in force cover what each step needs) is assessed for the G20 economies so far; {name} is not yet covered.
      </p>
    );
  if (load.status === 'error' || !d) return <p className="text-sm text-paper-mute" title={load.status === 'error' ? load.message : undefined}>Policy strength is unavailable right now.</p>;

  const techs = [...new Set(cells.map((c) => c.tech))].sort();
  const at = new Map(cells.map((c) => [key(c), c]));
  const sel = (picked && at.get(picked)) || short[0] || cells.find((c) => c.n > 0) || cells[0];
  const counts = CLASS_ORDER.map((k) => [k, cells.filter((c) => reading.get(key(c))?.cls === k).length] as const).filter(([, n]) => n > 0);
  const label = measure === 'strength' ? 'policy strength' : 'support intensity';
  const value = (c: StrengthCell) => (measure === 'strength' ? c.s : c.i);
  const rows = cells.map((c) => ({ c, r: reading.get(key(c))! }));
  const cols: Col<(typeof rows)[number]>[] = [
    { id: 'step', header: 'Supply-chain step', value: (x) => `${x.c.tech} · ${stageDisplay(x.c.stage)}`, sortValue: (x) => techs.indexOf(x.c.tech) * 10 + stageRank(x.c.stage) },
    { id: 'choice', header: 'Choice', value: (x) => (x.c.verb ? (VERB_LABEL[x.c.verb as Verb] ?? x.c.verb) : null) },
    { id: 's', header: 'Policy strength', value: (x) => (x.c.n ? x.c.s : null), num: true },
    { id: 'range', header: 'Range', value: (x) => (x.c.n && x.c.sl != null ? `${fmt(x.c.sl)}-${fmt(x.c.su)}` : null) },
    { id: 'i', header: 'Support intensity', value: (x) => (x.c.n ? x.c.i : null), num: true },
    { id: 'n', header: 'Records', value: (x) => x.c.n, num: true },
    { id: 'req', header: 'Choice asks for', value: (x) => x.r.required, num: true },
    { id: 'gap', header: 'Gap', value: (x) => gapText(x.r) },
    { id: 'reading', header: 'Reading', value: (x) => CHOICE_CLASS_WORDS[x.r.cls] },
  ];

  return (
    <ChartCard
      headingLevel={3}
      title="How strong is policy, step by step?"
      sub={
        <>
          Policy strength (0-100) is how well the instruments in force cover what each step still needs; support intensity is how much active support
          reaches it, whatever its fit. The colour compares the chosen measure with what {name}&apos;s choice for the step asks for.
        </>
      }
      tools={
        <Segmented<Measure>
          label="Measure"
          hideLabel
          value={measure}
          options={[
            { value: 'strength', label: 'Policy strength' },
            { value: 'intensity', label: 'Support intensity' },
          ]}
          onChange={setMeasure}
        />
      }
      summary={`${name}: ${label} at ${cells.filter((c) => c.n).length} of ${cells.length} supply-chain steps (mean policy strength ${d.mean_strength}, support intensity ${d.mean_intensity ?? '–'}). Against the choice: ${counts.map(([k, n]) => `${n} ${CHOICE_CLASS_WORDS[k].toLowerCase()}`).join('; ')}.`}
      table={() => <TableView rows={rows} cols={cols} caption={`${name}: ${label} by supply-chain step`} rowKey={(x) => key(x.c)} onRowClick={(x) => setPicked(key(x.c))} pageSize={70} />}
      csv={() => ({
        name: `${name} policy strength`,
        text: rowsToCsv(
          cells.map((c) => {
            const r = gapReading(c, 'choice', 'strength', d.classes);
            return {
              iso3c: d.iso3, technology: c.tech, stage: c.stage, stage_name: stageDisplay(c.stage), choice: c.verb, policy_strength: c.n ? c.s : null, strength_lower: c.n ? c.sl : null,
              strength_upper: c.n ? c.su : null, support_intensity: c.n ? c.i : null, support_pattern: c.pat, records: c.n, position: c.pos, choice_asks_for: r.required,
              gap_to_choice: r.gap, reading: CHOICE_CLASS_WORDS[r.cls], required_need: c.req.need, required_competitiveness: c.req.competitiveness, required_aib_roles: c.req.aib_role,
              aib_roles: c.roles.join('; '), methodology: d.methodology_version, source: `Industrial Policy Strength module; ${d.nipo_extract}; IEA Policies and Measures; statute`,
            };
          }),
        ),
      })}
      notes={
        <div className="space-y-1">
          <p>
            Industrial Policy Strength module, methodology {d.methodology_version}: {d.records} policy records for {name}, screened from the {d.nipo_extract}, the IEA
            Policies and Measures database and statute. Scores are drafts under expert review, and many facts are still to be verified.
          </p>
          <p>
            Policy strength scores fit, not money: support to an industry that already leads the world covers little it still needs, so it scores low even when
            support is heavy. Support intensity shows that support. The levels each choice asks for (Secure, Catch Up and Accelerate 70; Preserve 45; Partner 30;
            Watch 15) are starting points for review.
          </p>
        </div>
      }
    >
      <div className="space-y-4" data-testid="country-strength">
        <div className="overflow-x-auto">
          <table className="w-full border-separate border-spacing-0.5 text-sm" data-testid="strength-grid">
            <caption className="sr-only">{`${name}: ${label} by technology and stage, coloured by the gap to the choice`}</caption>
            <thead>
              <tr>
                <th className="text-left text-xs font-normal text-paper-mute">Technology</th>
                {SUPPLY_STAGES.map((s) => (
                  <th key={s} className="px-1 text-center text-xs font-normal text-paper-mute" title={stageDisplay(s)}>
                    {STAGE_SHORT[s]}
                  </th>
                ))}
              </tr>
            </thead>
            <tbody>
              {techs.map((t) => (
                <tr key={t}>
                  <th scope="row" className="whitespace-nowrap pr-2 text-left text-sm font-normal text-paper-dim">{t}</th>
                  {SUPPLY_STAGES.map((s: SupplyStage) => {
                    const c = at.get(`${t}|${s}`);
                    if (!c) return <td key={s} />;
                    const r = reading.get(key(c))!;
                    const on = sel && key(sel) === key(c);
                    const tip = `${t} · ${stageDisplay(s)}: ${label} ${c.n ? fmt(value(c)) : 'no records'}; choice ${c.verb ? (VERB_LABEL[c.verb as Verb] ?? c.verb) : 'not assessed'} asks for ${fmt(r.required)}: ${CHOICE_CLASS_WORDS[r.cls]}`;
                    return (
                      <td key={s} className="p-0">
                        <button
                          type="button"
                          className={`tabular block w-full min-w-[2.75rem] px-1 py-1.5 text-center text-xs text-paper ${on ? 'outline outline-2 outline-signal' : ''}`}
                          style={{ background: CLASS_FILL[r.cls], border: r.cls === 'not_assessed' ? '1px solid var(--hairline)' : undefined }}
                          title={tip}
                          aria-label={tip}
                          aria-pressed={!!on}
                          onClick={() => setPicked(key(c))}
                        >
                          {c.n ? fmt(value(c)) : '·'}
                        </button>
                      </td>
                    );
                  })}
                </tr>
              ))}
            </tbody>
          </table>
        </div>
        <ul className="flex flex-wrap gap-x-4 gap-y-1 text-xs text-paper-dim" aria-label="Colour key">
          {CLASS_ORDER.map((k) => (
            <li key={k} className="flex items-center gap-1">
              <span className="inline-block h-3 w-4" style={{ background: CLASS_FILL[k], border: k === 'not_assessed' ? '1px solid var(--hairline)' : undefined }} aria-hidden="true" />
              {CHOICE_CLASS_WORDS[k]}
            </li>
          ))}
          <li className="text-paper-mute">Number: {label}; · no policy record.</li>
        </ul>
        <div className="grid gap-4 md:grid-cols-2">
          <div>
            <h4 className="text-sm font-medium text-paper">Furthest short of the choice</h4>
            {short.length ? (
              <ol className="mt-1 list-decimal space-y-0.5 pl-5 text-sm text-paper-dim" data-testid="strength-shortfalls">
                {short.slice(0, 6).map((c) => {
                  const r = reading.get(key(c))!;
                  return (
                    <li key={key(c)}>
                      <button type="button" className="link" onClick={() => setPicked(key(c))}>
                        {c.tech} · {stageDisplay(c.stage)}
                      </button>
                      : {VERB_LABEL[c.verb as Verb] ?? c.verb} asks for {fmt(r.required)}, has {fmt(r.measured)}
                    </li>
                  );
                })}
              </ol>
            ) : (
              <p className="mt-1 text-sm text-paper-mute">No step falls well short of what its choice asks.</p>
            )}
          </div>
          <div>
            <h4 className="text-sm font-medium text-paper">Heavy support, weak fit to what the step needs</h4>
            {heavyWeak.length ? (
              <ul className="mt-1 list-disc space-y-0.5 pl-5 text-sm text-paper-dim" data-testid="strength-heavy-weak">
                {heavyWeak.slice(0, 6).map((c) => (
                  <li key={key(c)}>
                    <button type="button" className="link" onClick={() => setPicked(key(c))}>
                      {c.tech} · {stageDisplay(c.stage)}
                    </button>
                    : intensity {fmt(c.i)}, strength {fmt(c.s)}
                  </li>
                ))}
              </ul>
            ) : (
              <p className="mt-1 text-sm text-paper-mute">None: where support is heavy, it mostly covers what the step needs.</p>
            )}
            <p className="mt-1 text-xs text-paper-mute">Usually an industry that already leads, or support aimed at problems the step does not have.</p>
          </div>
        </div>
        {sel && (
          <>
            <p className="sr-only">{`Selected: ${sel.tech}, ${stageDisplay(sel.stage)}; ${PATTERN_WORDS[sel.pat ?? ''] ?? ''}`}</p>
            <CellDetail cell={sel} classes={d.classes} set={d.set} iso3={d.iso3} country={name} measure={measure} />
          </>
        )}
      </div>
    </ChartCard>
  );
}
