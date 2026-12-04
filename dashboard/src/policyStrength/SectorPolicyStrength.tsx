// Sector profile, Policy activity (2026-12-04): how strong policy is for this technology and stage in each G20 economy,
// from the Industrial Policy Strength module. A bar per economy (policy strength, with the range unknown evidence allows),
// a dot for support intensity, and how strength compares with what the economy's own choice for the step asks for; a
// picked economy's reading against every goal with the programmes doing the most. On a country-in-sector page
// (`scopeIso`) only that economy's reading. Lazy (its own chunk, with its data).

import { useMemo, useState } from 'react';
import { ChartCard } from '../charts/ChartCard.tsx';
import { TableView, type Col } from '../components/TableView.tsx';
import { rowsToCsv } from '../lib/csv.ts';
import { stageDisplay } from '../lib/stages.ts';
import { VERB_LABEL } from '../posture/grammar.ts';
import type { Verb } from '../posture/contract.ts';
import { CellDetail, ClassChip } from './CellDetail.tsx';
import { CHOICE_CLASS_WORDS, gapReading, gapText, PATTERN_WORDS, useSectorStrength, type SectorRow } from './data.ts';

const fmt = (v: number | null | undefined) => (v == null || !Number.isFinite(v) ? '–' : String(Math.round(v)));
const pct = (v: number | null | undefined) => `${Math.max(0, Math.min(100, v ?? 0))}%`;

export default function SectorPolicyStrength({ tech, stage, highlightIso = null, scopeIso = null }: { tech: string; stage: string; highlightIso?: string | null; scopeIso?: string | null }) {
  const load = useSectorStrength(tech);
  const [picked, setPicked] = useState<string | null>(null);
  const d = load.status === 'ready' ? load.data : null;
  const rows = useMemo(
    () => (d ? d.rows.filter((r) => r.stage === stage).sort((a, z) => (z.n ? (z.s ?? 0) : -1) - (a.n ? (a.s ?? 0) : -1) || a.label.localeCompare(z.label)) : []),
    [d, stage],
  );
  const where = `${tech} · ${stageDisplay(stage)}`;

  if (load.status === 'loading') return <p className="text-sm text-paper-mute">Loading policy strength…</p>;
  if (load.status === 'none') return null;
  if (load.status === 'error' || !d) return <p className="text-sm text-paper-mute" title={load.status === 'error' ? load.message : undefined}>Policy strength is unavailable right now.</p>;

  if (scopeIso) {
    const r = rows.find((x) => x.iso3 === scopeIso);
    if (!r) {
      return (
        <p className="text-sm text-paper-mute" data-testid="strength-not-covered">
          Policy strength (how well the instruments in force cover what a step needs) is assessed for the G20 economies so far; this economy is not yet covered.
        </p>
      );
    }
    return (
      <section className="card p-5" data-testid="sector-strength-one">
        <h3 className="rule-neis-sm text-base font-medium text-paper lg:text-lg">How strong is {r.label}&apos;s policy here?</h3>
        <p className="mt-1 text-sm text-paper-mute">
          Policy strength (0-100) is how well the instruments in force cover what this step still needs; support intensity is how much active support reaches it,
          whatever its fit. Below, both read against each goal for {r.label}.
        </p>
        <CellDetail cell={r} classes={d.classes} set={setOf(r.iso3)} iso3={r.iso3} country={r.label} title={where} />
        <Notes d={d} />
      </section>
    );
  }

  const sel: SectorRow | undefined = rows.find((r) => r.iso3 === picked) ?? rows.find((r) => r.iso3 === highlightIso) ?? rows[0];
  const cols: Col<SectorRow>[] = [
    { id: 'c', header: 'Economy', value: (r) => r.label },
    { id: 's', header: 'Policy strength', value: (r) => (r.n ? r.s : null), num: true },
    { id: 'range', header: 'Range', value: (r) => (r.n && r.sl != null ? `${fmt(r.sl)}-${fmt(r.su)}` : null) },
    { id: 'i', header: 'Support intensity', value: (r) => (r.n ? r.i : null), num: true },
    { id: 'n', header: 'Records', value: (r) => r.n, num: true },
    { id: 'choice', header: 'Choice', value: (r) => (r.verb ? (VERB_LABEL[r.verb as Verb] ?? r.verb) : null) },
    { id: 'gap', header: 'Gap to the choice', value: (r) => gapText(gapReading(r, 'choice', 'strength', d.classes)) },
    { id: 'reading', header: 'Reading', value: (r) => CHOICE_CLASS_WORDS[gapReading(r, 'choice', 'strength', d.classes).cls] },
    { id: 'top', header: 'Programme doing the most', value: (r) => r.top[0]?.name ?? null },
  ];
  const lead = rows.find((r) => r.n);
  return (
    <ChartCard
      title="How strong is policy in each economy?"
      sub={
        <>
          {where}: policy strength (0-100, bar) is how well the instruments in force cover what the step still needs, with the range unknown evidence allows (faint
          band); support intensity (dot) is how much active support reaches it, whatever its fit. The tag compares strength with what each economy&apos;s choice for
          the step asks for. G20 economies.
        </>
      }
      summary={lead ? `${where}: ${lead.label} has the strongest policy (${fmt(lead.s)}). ${rows.filter((r) => r.n).length} of ${rows.length} G20 economies have policy records here.` : `${where}: no G20 economy has policy records here.`}
      table={() => <TableView rows={rows} cols={cols} caption={`${where}: policy strength by economy`} rowKey={(r) => r.iso3} onRowClick={(r) => setPicked(r.iso3)} selectedKey={sel?.iso3 ?? null} search />}
      csv={() => ({
        name: `${d.slug}-${stage.toLowerCase()}-policy-strength`,
        text: rowsToCsv(
          rows.map((r) => {
            const g = gapReading(r, 'choice', 'strength', d.classes);
            return {
              iso3c: r.iso3, economy: r.label, technology: tech, stage, stage_name: stageDisplay(stage), policy_strength: r.n ? r.s : null, strength_lower: r.n ? r.sl : null,
              strength_upper: r.n ? r.su : null, support_intensity: r.n ? r.i : null, support_pattern: r.pat, records: r.n, position: r.pos, choice: r.verb, choice_asks_for: g.required,
              gap_to_choice: g.gap, reading: CHOICE_CLASS_WORDS[g.cls], top_programme: r.top[0]?.name ?? null, methodology: d.methodology_version,
              source: `Industrial Policy Strength module; ${d.nipo_extract}; IEA Policies and Measures; statute`,
            };
          }),
        ),
      })}
      notes={<Notes d={d} />}
    >
      <div className="space-y-4" data-testid="sector-strength">
        <ul className="space-y-1" aria-label={`${where}: policy strength by economy`}>
          {rows.map((r) => {
            const g = gapReading(r, 'choice', 'strength', d.classes);
            const on = sel?.iso3 === r.iso3;
            const tip = `${r.label}: policy strength ${r.n ? fmt(r.s) : 'no records'}${r.n ? `, support intensity ${fmt(r.i)}` : ''}; ${CHOICE_CLASS_WORDS[g.cls]}`;
            return (
              <li key={r.iso3}>
                <button
                  type="button"
                  className={`grid w-full grid-cols-[7.5rem_minmax(0,1fr)_auto] items-center gap-2 px-1 py-0.5 text-left text-sm ${on ? 'outline outline-2 outline-signal' : ''}`}
                  onClick={() => setPicked(r.iso3)}
                  aria-pressed={on}
                  title={tip}
                  aria-label={tip}
                >
                  <span className={`truncate ${r.iso3 === highlightIso ? 'font-medium text-paper' : 'text-paper-dim'}`}>{r.label}</span>
                  <span className="relative block h-3 rounded-sm bg-ink-800" aria-hidden="true">
                    {r.n > 0 && r.sl != null && r.su != null && (
                      <span className="absolute top-0 h-3 bg-ink-600" style={{ left: pct(r.sl), width: `calc(${pct(r.su)} - ${pct(r.sl)})` }} />
                    )}
                    {r.n > 0 && <span className="absolute left-0 top-0.5 h-2 rounded-sm bg-signal" style={{ width: pct(r.s) }} />}
                    {r.n > 0 && r.i != null && (
                      <span className="absolute top-0 h-3 w-0.5 bg-paper" style={{ left: `calc(${pct(r.i)} - 1px)` }} />
                    )}
                  </span>
                  <span className="flex items-center gap-2 whitespace-nowrap">
                    <span className="tabular w-16 text-right text-xs text-paper">{r.n ? `${fmt(r.s)} · ${fmt(r.i)}` : 'no records'}</span>
                    <ClassChip cls={g.cls} label={gapText(g)} />
                  </span>
                </button>
              </li>
            );
          })}
        </ul>
        <p className="text-xs text-paper-mute">
          Numbers: policy strength · support intensity (white tick). Tag: points short of (−) or above (+) what the economy&apos;s choice asks for; colour as on the
          Country page ({CHOICE_CLASS_WORDS.large_gap.toLowerCase()} in red).
        </p>
        {sel && (
          <>
            <p className="sr-only">{`Selected: ${sel.label}; ${PATTERN_WORDS[sel.pat ?? ''] ?? ''}`}</p>
            <CellDetail cell={sel} classes={d.classes} set={setOf(sel.iso3)} iso3={sel.iso3} country={sel.label} />
          </>
        )}
      </div>
    </ChartCard>
  );
}

/** The policy-strength set of an economy: us_pilot for the United States, the lower-case ISO3 otherwise. */
function setOf(iso3: string): string {
  return iso3 === 'USA' ? 'us_pilot' : iso3.toLowerCase();
}

function Notes({ d }: { d: { methodology_version: string; nipo_extract: string } }) {
  return (
    <div className="space-y-1 text-xs text-paper-mute">
      <p>
        Industrial Policy Strength module, methodology {d.methodology_version}: policy records screened from the {d.nipo_extract}, the IEA Policies and Measures
        database and statute. Scores are drafts under expert review, and many facts are still to be verified.
      </p>
      <p>
        Strength scores fit, not money: support to an industry that already leads the world covers little it still needs, so it scores low even when support is
        heavy. Support intensity shows that support.
      </p>
    </div>
  );
}
