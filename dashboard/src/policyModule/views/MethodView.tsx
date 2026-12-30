// Methodology walkthrough: one cell, step by step, from its context and needs to the policies that reach it, one
// policy's 100-point score, coverage of the needs, the cell's strength and support intensity, and finally the gap to
// each strategic goal. Steps 1-7 read the cell's policy-strength bundle (the lab's file for its country, loaded on
// demand); step 8 reads the module bundle.

import { useEffect, useState } from 'react';
import { fmt, loadBundle, pct, type CellResult, type PolicyStrengthBundle } from '../../policyLab/data.ts';
import { Bar, SubscoreTable } from '../../policyLab/parts.tsx';
import { type MeasureId, type ModuleCell, type PolicyModuleBundle } from '../data.ts';
import { CellPanel } from '../parts.tsx';
import { TECH_ORDER } from './CountryView.tsx';

export const STEPS = [
  'The cell and its context',
  'What the cell needs',
  'Policies that reach it',
  'Scoring one policy (100 points)',
  'From policies to coverage of the needs',
  'The cell’s policy strength',
  'Support intensity',
  'Against the strategic goals',
] as const;

type Load = { status: 'loading' } | { status: 'error'; message: string } | { status: 'ready'; lab: PolicyStrengthBundle };

export function MethodView({ b, cell, step, policyId, measure, set, labHref }: {
  b: PolicyModuleBundle; cell: ModuleCell; step: number; policyId: string | null; measure: MeasureId; set: (next: Record<string, string>) => void; labHref: string;
}) {
  const file = b.countries.find((c) => c.iso3 === cell.iso3)?.file ?? 'policy-strength.json';
  const [load, setLoad] = useState<Load>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    setLoad({ status: 'loading' });
    loadBundle(file).then(
      (lab) => live && setLoad({ status: 'ready', lab }),
      (e: unknown) => live && setLoad({ status: 'error', message: e instanceof Error ? e.message : String(e) }),
    );
    return () => {
      live = false;
    };
  }, [file]);
  const go = (n: number) => set({ step: String(Math.min(STEPS.length, Math.max(1, n))) });
  const pick = (k: 'iso' | 'tech' | 'stage', v: string) => {
    const next = { iso: cell.iso3, tech: cell.tech, stage: cell.stage, [k]: v };
    set({ cell: `${next.iso}|${next.tech}|${next.stage}`, step: String(step) });
  };
  const labCell = load.status === 'ready' ? load.lab.cells.find((c) => c.country === cell.iso3 && c.tech === cell.tech && c.stage === cell.stage) : undefined;

  return (
    <div className="space-y-4" data-testid="method-view">
      <div className="flex flex-wrap items-end gap-4 text-sm">
        <label className="field block">
          <span className="mr-2 text-paper-dim">Country</span>
          <select value={cell.iso3} onChange={(e) => pick('iso', e.target.value)} aria-label="Walkthrough country">
            {b.countries.map((c) => <option key={c.iso3} value={c.iso3}>{c.label}</option>)}
          </select>
        </label>
        <label className="field block">
          <span className="mr-2 text-paper-dim">Technology</span>
          <select value={cell.tech} onChange={(e) => pick('tech', e.target.value)} aria-label="Walkthrough technology">
            {TECH_ORDER.filter((t) => b.techs.includes(t)).map((t) => <option key={t} value={t}>{t}</option>)}
          </select>
        </label>
        <label className="field block">
          <span className="mr-2 text-paper-dim">Stage</span>
          <select value={cell.stage} onChange={(e) => pick('stage', e.target.value)} aria-label="Walkthrough stage">
            {b.stages.map((s) => <option key={s} value={s}>{s}</option>)}
          </select>
        </label>
      </div>

      <div className="grid gap-4 md:grid-cols-[14rem_minmax(0,1fr)]">
        <nav aria-label="Steps">
          <ol className="space-y-1 text-sm">
            {STEPS.map((s, i) => (
              <li key={s}>
                <button type="button" className={`w-full px-2 py-1 text-left ${step === i + 1 ? 'bg-ink-700 text-paper' : 'text-paper-dim'}`} aria-current={step === i + 1 ? 'step' : undefined} onClick={() => go(i + 1)}>
                  {i + 1}. {s}
                </button>
              </li>
            ))}
          </ol>
        </nav>
        <div className="min-w-0 space-y-3">
          <h2 className="text-lg text-paper" data-testid="step-title">Step {step}: {STEPS[step - 1]}</h2>
          {step === 8 ? (
            <StepGoals b={b} cell={cell} measure={measure} labHref={labHref} />
          ) : load.status === 'loading' ? (
            <p className="text-sm text-paper-dim">Loading the cell’s policy scores…</p>
          ) : load.status === 'error' ? (
            <p className="text-sm text-alert">The policy-strength file for this country could not be loaded ({load.message}).</p>
          ) : !labCell ? (
            <p className="text-sm text-paper-dim">This cell has no policy-strength result.</p>
          ) : (
            <StepBody step={step} lab={load.lab} cell={labCell} policyId={policyId} onPolicy={(id) => set({ policy: id, step: String(step) })} />
          )}
          <div className="flex gap-2 pt-2">
            <button type="button" className="btn btn-sm btn-ghost" disabled={step <= 1} onClick={() => go(step - 1)}>Previous</button>
            <button type="button" className="btn btn-sm" disabled={step >= STEPS.length} onClick={() => go(step + 1)} data-testid="step-next">Next</button>
          </div>
        </div>
      </div>
    </div>
  );
}

function Explain({ children }: { children: React.ReactNode }) {
  return <p className="max-w-3xl text-sm text-paper-dim">{children}</p>;
}

function StepBody({ step, lab, cell, policyId, onPolicy }: { step: number; lab: PolicyStrengthBundle; cell: CellResult; policyId: string | null; onPolicy: (id: string) => void }) {
  const label = Object.fromEntries(lab.ontology.constraints.map((c) => [String(c.constraint_id), String(c.label)]));
  const recs = lab.records.filter((r) => cell.policy_scores.some((p) => p.policy_id === r.policy_id));
  const ps = cell.policy_scores.find((p) => p.policy_id === policyId) ?? [...cell.policy_scores].sort((x, y) => (y.final_score ?? 0) - (x.final_score ?? 0))[0];
  const s = cell.summary;

  switch (step) {
    case 1:
      return (
        <>
          <Explain>
            A cell is one country, technology and supply-chain stage. Before any policy is scored, the cell gets a context: how mature the industry is
            (technology maturity), how it stands against the world (competitive position, from its competitive-position score and world export share
            relative to the leader), whether existing industries already create demand for it (demand base), and the strategic choice the AIB analysis
            made for it, which sets the objectives a policy should serve.
          </Explain>
          <table className="data-table text-sm" data-testid="step-context">
            <tbody>
              <tr><td className="text-paper-dim">Technology maturity</td><td>{cell.maturity ?? '–'} ({cell.maturity_confidence ?? '–'} confidence)</td></tr>
              <tr><td className="text-paper-dim">Competitive position</td><td>{cell.competitive_position ?? 'not applied (Deployment or Recovery)'}</td></tr>
              <tr><td className="text-paper-dim">Demand base</td><td>{cell.demand_base ?? 'not set'}</td></tr>
              <tr><td className="text-paper-dim">Objectives</td><td>{cell.objectives.join(', ') || 'not set'}</td></tr>
            </tbody>
          </table>
        </>
      );
    case 2:
      return (
        <>
          <Explain>
            Each technology and stage has a need profile: the binding constraints a policy would have to relax (capital cost, demand, import competition,
            permits, network access and so on), weighted to sum to 1. A gateway constraint must be covered before anything else counts fully. The profile
            is adjusted to the context: an established demand base shrinks the demand weight and moves it to cost-gap constraints, and a mature technology
            or a leading position makes some constraints less binding.
          </Explain>
          <table className="data-table w-full text-sm" data-testid="step-need">
            <thead><tr><th className="text-left">Constraint</th><th className="text-left">Weight</th><th className="text-left">Gateway</th></tr></thead>
            <tbody>
              {(cell.need ?? []).filter((n) => n.weight > 0).sort((x, y) => y.weight - x.weight).map((n) => (
                <tr key={n.constraint_id}>
                  <td>{label[n.constraint_id] ?? n.constraint_id}</td>
                  <td className="tabular">{fmt(n.weight, 2)} <Bar value={n.weight} max={1} /></td>
                  <td>{n.gateway ? 'yes' : ''}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </>
      );
    case 3:
      return (
        <>
          <Explain>
            Policy records come from GTA NIPO, IEA PAMS and statute. Each record is one programme or instrument, typed by archetype and mapped to the cells it
            reaches, directly or indirectly. Measures that work against a cell (restrictions, cost-raising duties) are kept as spillovers and never count
            as coverage. {recs.length} records reach this cell.
          </Explain>
          <table className="data-table w-full text-sm" data-testid="step-records">
            <thead><tr><th className="text-left">Record</th><th className="text-left">Instrument</th><th className="text-left">Status</th><th className="text-left">Reach</th></tr></thead>
            <tbody>
              {recs.map((r) => {
                const m = r.mappings.find((x) => x.tech === cell.tech && x.stage === cell.stage);
                return (
                  <tr key={r.policy_id}>
                    <td><div className="text-paper">{r.policy_id}</div><div className="text-xs text-paper-mute">{r.policy_name}</div></td>
                    <td className="text-xs">{r.instrument_archetype}</td>
                    <td className="text-xs">{r.status ?? '–'}</td>
                    <td className="text-xs">{m ? `${m.reach}, ${m.confidence}` : '–'}</td>
                  </tr>
                );
              })}
            </tbody>
          </table>
        </>
      );
    case 4:
      return ps ? (
        <>
          <Explain>
            Every record is scored in this cell on three pillars, shown on 0-100: Fit (45 points: objective, binding constraint, supply-chain stage), Force
            (16: materiality, coverage, legal certainty) and Delivery &amp; discipline (24: administrative capacity, political durability, conditionality,
            additionality, evaluation and exit, enforcement). How the instrument suits the technology&apos;s maturity and the country&apos;s position is
            shown but not scored. Unknown evidence is unknown, not zero: the headline uses observed evidence and the range shows what unknowns could do. Caps stop a mis-targeted or
            announced policy from scoring high.
          </Explain>
          <PolicyPicker cell={cell} value={ps.policy_id} onChange={onPolicy} />
          <p className="text-sm text-paper" data-testid="step-policy-score">
            {ps.policy_id}: {fmt(ps.final_score)} / 100 (range {fmt(ps.final_lower)}-{fmt(ps.final_upper)}){ps.caps_triggered.length ? ` · capped: ${ps.caps_triggered.map((c) => c.label).join('; ')}` : ''}
          </p>
          <SubscoreTable subs={ps.subscores} />
        </>
      ) : <Explain>No policy reaches this cell.</Explain>;
    case 5: {
      const rows = (cell.contributions ?? []).filter((r) => r.policy_id === ps?.policy_id && r.targeted);
      return (
        <>
          <Explain>
            A policy contributes to a constraint by e = (instrument fit to the constraint / 3) x (fit to the supply-chain stage) x (its Force and
            Delivery strength) x (its cap ratio). A constraint's coverage is its single best contribution: several policies on the same constraint do not
            add up. A mix of policies gains only by covering different constraints.
          </Explain>
          {ps && <PolicyPicker cell={cell} value={ps.policy_id} onChange={onPolicy} />}
          <table className="data-table w-full text-sm" data-testid="step-contrib">
            <thead><tr><th className="text-left">Constraint</th><th className="text-left">Fit /3</th><th className="text-left">Context fit</th><th className="text-left">Strength</th><th className="text-left">e</th></tr></thead>
            <tbody>
              {rows.map((r) => (
                <tr key={r.constraint_id}>
                  <td>{label[r.constraint_id] ?? r.constraint_id}</td>
                  <td className="tabular">{r.fit ?? 'unrated'}</td>
                  <td className="tabular">{fmt(r.context_fit, 2)}</td>
                  <td className="tabular">{fmt(r.strength, 2)}</td>
                  <td className="tabular">{fmt(r.e, 3)}</td>
                </tr>
              ))}
            </tbody>
          </table>
          <h3 className="eyebrow pt-2">Coverage of each constraint, all policies</h3>
          <table className="data-table w-full text-sm">
            <thead><tr><th className="text-left">Constraint</th><th className="text-left">Weight</th><th className="text-left">Coverage</th><th className="text-left">Mechanisms</th></tr></thead>
            <tbody>
              {cell.coverage.filter((c) => c.weight > 0).map((c) => (
                <tr key={c.constraint_id}>
                  <td>{c.label}{c.gateway ? <span className="ml-2 text-xs text-signal">gateway</span> : null}</td>
                  <td className="tabular">{fmt(c.weight, 2)}</td>
                  <td className="tabular">{pct(c.coverage)} <Bar value={c.coverage} max={1} /></td>
                  <td className="text-xs text-paper-mute">{c.mechanisms || '–'}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </>
      );
    }
    case 6: {
      const terms = cell.coverage.filter((c) => c.weight > 0);
      return (
        <>
          <Explain>
            Strength = 100 x the sum over constraints of (need weight x coverage). It is not a count of measures, a sum of dollars or an average of policy
            scores. If a gateway constraint is covered below 25%, strength is capped at 50.
          </Explain>
          <p className="text-sm text-paper" data-testid="step-strength">
            100 x ({terms.map((c) => `${fmt(c.weight, 2)}x${fmt(c.coverage, 2)}`).join(' + ') || '0'}) = {fmt(s.strength_before_gateway_cap ?? s.strength, 1)}
            {s.gateway_capped && (s.strength_before_gateway_cap ?? 0) > (s.strength ?? 0) + 0.05
              ? `, capped at ${fmt(s.strength, 0)} because a gateway constraint is barely covered`
              : s.gateway_capped
                ? ' (a gateway constraint is barely covered, so it could not exceed 50 anyway)'
                : ''}
            . Range {fmt(s.strength_lower)}-{fmt(s.strength_upper)} if unknown evidence were 0 or full.
          </p>
        </>
      );
    }
    case 7:
      return (
        <>
          <Explain>
            Strength asks whether policy covers what the cell still needs, so a subsidy to a world-leading industry scores low. Support intensity asks only
            how much active support reaches the cell: per record 0.6 x reach x mapping confidence x coverage x legal form x status; the strongest record per
            mechanism; mechanisms combined with diminishing returns. Dollar values are not scored.
          </Explain>
          <p className="text-sm text-paper" data-testid="step-intensity">
            Intensity {fmt(s.intensity)} from {s.intensity_mechanisms ?? 0} mechanisms · {s.support_pattern_label ?? '–'}
          </p>
          <table className="data-table w-full text-sm">
            <thead><tr><th className="text-left">Record</th><th className="text-left">Mechanism</th><th className="text-left">Reach</th><th className="text-left">Coverage</th><th className="text-left">Legal</th><th className="text-left">Status</th><th className="text-left">Contribution</th></tr></thead>
            <tbody>
              {(cell.intensity ?? []).map((r) => (
                <tr key={r.policy_id}>
                  <td>{r.policy_id}</td>
                  <td className="text-xs">{r.mechanism}</td>
                  <td className="text-xs">{r.reach}, {r.mapping_confidence}</td>
                  <td className="tabular">{fmt(r.coverage_factor, 2)}</td>
                  <td className="tabular">{fmt(r.legal_factor, 2)}</td>
                  <td className="tabular">{fmt(r.status_factor, 2)}</td>
                  <td className="tabular">{fmt(100 * r.i)}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </>
      );
    default:
      return null;
  }
}

function PolicyPicker({ cell, value, onChange }: { cell: CellResult; value: string; onChange: (id: string) => void }) {
  return (
    <label className="field block text-sm">
      <span className="mr-2 text-paper-dim">Policy</span>
      <select value={value} onChange={(e) => onChange(e.target.value)} aria-label="Policy to score">
        {cell.policy_scores.map((p) => <option key={p.policy_id} value={p.policy_id}>{p.policy_id} ({fmt(p.final_score)})</option>)}
      </select>
    </label>
  );
}

function StepGoals({ b, cell, measure, labHref }: { b: PolicyModuleBundle; cell: ModuleCell; measure: MeasureId; labHref: string }) {
  return (
    <>
      <Explain>
        Each strategic goal is turned into a required level on the same 0-100 scale. Strategic need (Country module): high need asks 60, medium 35, low 15.
        Country choice (Country module): Secure, Catch Up and Accelerate ask 70, Preserve 45, Partner 30, Watch 15. Competitiveness: a level by competitive
        position times the intent of the AIB choice. AIB role (AIB module): a build role in a candidate compact asks 60 at its stage, a technology or
        development role 40, a demand-anchor role 50 at Deployment & Use. Gap = required - measured; 20 or more above is beyond the goal. These levels are
        starting points for review, set in config/policy_module/goal_lenses.yml.
      </Explain>
      <CellPanel cell={cell} b={b} measure={measure} labHref={labHref} />
    </>
  );
}
