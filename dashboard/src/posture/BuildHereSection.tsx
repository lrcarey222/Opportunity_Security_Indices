// "What it would take to build this here": the drawer's one collapsed section on what the Portfolio Allocation Model
// finds for the step (portfolioFeedback.ts). For each part of the step: what a first new plant costs against the
// market price, whether it outlives its support, the cheapest tool strong enough to get it built, and how much of the
// need survives a cutoff. Read beside the five questions, never part of them.

import type { ReactNode } from 'react';
import { Disclosure } from '../components/ui.tsx';
import type { PostureCell } from './contract.ts';
import { pct } from './derive.ts';
import { layerFirst, useFeedbackSteps, type FeedbackStep } from './portfolioFeedback.ts';

export const BUILD_HERE_TITLE = 'What it would take to build this here';
export const BUILD_HERE_NOTE = "These figures come from the Portfolio Allocation Model. They have not been reviewed and do not affect the Explorer's scores or choices.";

const UNIT_WORDS: Record<string, string> = { '$/t': 'a tonne', '$/kWh': 'per kWh' };
// "not shown" is about the sources read, never a finding that the power does not exist
const LEGAL_WORDS: Record<string, string> = {
  'existing power, tighter terms': 'existing power, on tighter terms',
  'existing power, reach unsettled': 'a power exists, but it is unsettled whether it covers plants that sell mostly to commercial buyers',
  'legal basis not shown': 'no legal basis shown in the sources read',
};
const dollars = (v: number) => `$${v.toLocaleString('en-US', { maximumFractionDigits: v < 100 ? 1 : 0 })}`;
const millions = (m: number) => (m >= 1000 ? `$${(m / 1000).toFixed(1)}bn` : `$${Math.round(m)}m`);
// "keeps running" compares central costs; with the chance near even it is a coin toss, not a yes
const lasts = (reading: string, chance = 1) => (reading === 'stops' ? 'No' : reading === 'stands alone' ? 'Yes, and the next plant needs no support' : chance < 0.6 ? 'Only just' : 'Yes');

/** The step's name, with LFP spelled out. */
export const stepName = (label: string): string => label.replace(/^LFP /, 'Lithium iron phosphate (LFP) ');

function Row({ k, v, more }: { k: string; v: string; more?: ReactNode }) {
  return (
    <div className="flex justify-between gap-3 py-1 text-sm">
      <dt className="text-paper-mute">{k}</dt>
      <dd className="max-w-[58%] shrink-0 text-right tabular text-paper-dim">
        {v}
        {more && <span className="block text-xs text-paper-mute">{more}</span>}
      </dd>
    </div>
  );
}

function Step({ s }: { s: FeedbackStep }) {
  const other = (v: number | null) => (s.kept_in_cutoff !== null && v !== null && pct(v) !== pct(s.kept_in_cutoff) ? pct(v) : null);
  const low = other(s.kept_in_cutoff_low);
  const once = other(s.kept_in_cutoff_once);
  return (
    <li className="border-t border-white/10 py-2" data-testid="build-here-step" data-step={s.id} data-layer={s.layer}>
      <h5 className="text-sm font-medium text-paper">{stepName(s.label)}</h5>
      <dl>
        <Row
          k="Extra cost of a first new US plant"
          v={`${pct(Math.abs(s.gap_share))} ${s.gap_share < 0 ? 'below' : 'above'} the market price before tariffs`}
          more={`${dollars(s.full_cost)} against ${dollars(s.market_price)} ${UNIT_WORDS[s.unit] ?? s.unit}`}
        />
        <Row
          k="Keeps running after support ends?"
          v={`${lasts(s.after_support, s.chance_running)}, on measured cost declines alone`}
          more={`${pct(s.chance_running)} chance that the price covers its running cost${s.after_support_with_learning !== s.after_support ? `. ${lasts(s.after_support_with_learning)}, if costs fall as the Portfolio Allocation Model assumes` : ''}`}
        />
        <Row
          k="Cheapest tool that gives even odds of being built"
          v={s.tool ?? 'None of the tools tested is strong enough'}
          more={
            s.tool && (
              <>
                {s.tool_cost_usd_m !== null && `${millions(s.tool_cost_usd_m)} new federal cost a plant, on top of the 45X tax credit in today's law, in 2027 dollars. `}
                {s.tool_legal && `Legal reading: ${LEGAL_WORDS[s.tool_legal] ?? s.tool_legal}.`}
                {s.last_signing_year !== null && ` Can be signed until ${s.last_signing_year} under today's law and money.`}
                {/loan/i.test(s.tool) && ' The loan part would probably need new subsidy money.'}
              </>
            )
          }
        />
        <Row
          k="Need still met in 2035 if Chinese supply is cut off for a year, with no new policy"
          v={s.kept_in_cutoff === null ? 'not assessed' : `At most ${pct(s.kept_in_cutoff)}`}
          more={[low && `${low} if little allied graphite proves usable`, once && `${once} if allied precursor already used in allied cathode is not counted again`].filter(Boolean).join('. ') || undefined}
        />
      </dl>
    </li>
  );
}

/** The section for one cell, or nothing without findings for it. */
export function BuildHereSection({ cell, layer }: { cell: PostureCell; layer: string | null }) {
  const steps = useFeedbackSteps(cell.iso3, cell.tech, cell.stage);
  if (!steps.length) return null;
  return (
    <section className="mt-4" aria-label={BUILD_HERE_TITLE} data-testid="drawer-build-here">
      <Disclosure summary={BUILD_HERE_TITLE}>
        <p className="mb-2 text-xs text-paper-mute" data-testid="build-here-note">
          {BUILD_HERE_NOTE}
        </p>
        <ul>
          {layerFirst(steps, layer).map((s) => (
            <Step key={s.id} s={s} />
          ))}
        </ul>
      </Disclosure>
    </section>
  );
}
