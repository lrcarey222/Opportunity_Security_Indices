// /lab/policy-module: a pilot policy module for the AIB Explorer, kept as a sandbox for review (no tab, no link from
// the Explorer). It reads measured industrial policy (strength and support intensity, from the policy-strength
// module) against the strategic goals of the Country module (need, choice) and the AIB module (compact roles), plus
// the competitiveness requirement. Everything is in the URL so a reviewer can share the exact reading:
//   ?view=country&iso=USA            one country across technologies and stages
//   ?view=sector&tech=Solar&stage=all one technology across countries
//   ?view=method&cell=USA|Solar|Assembly&step=4   the methodology, step by step, for one cell
//   &lens=need|choice|competitiveness|aib_role  &measure=strength|intensity  &show=gap|level  &cell=<iso|tech|stage>

import { useEffect, useState } from 'react';
import { useSearchParams } from 'react-router';
import { useTitle } from '../shell/title.ts';
import { loadModule, moduleCellKey, type LensId, type MeasureId, type ModuleCell, type PolicyModuleBundle } from './data.ts';
import { Controls, type Display } from './parts.tsx';
import { CountryView } from './views/CountryView.tsx';
import { MethodView, STEPS } from './views/MethodView.tsx';
import { SectorView, type SectorSort } from './views/SectorView.tsx';

type Load = { status: 'loading' } | { status: 'error'; message: string } | { status: 'ready'; bundle: PolicyModuleBundle };

const LENSES: LensId[] = ['need', 'choice', 'competitiveness', 'aib_role'];

export function PolicyModule({ bundle: b }: { bundle: PolicyModuleBundle }) {
  const [params, setParams] = useSearchParams();
  const view = params.get('view') ?? 'country';
  const lens = (LENSES as string[]).includes(params.get('lens') ?? '') ? (params.get('lens') as LensId) : 'choice';
  const measure: MeasureId = params.get('measure') === 'intensity' ? 'intensity' : 'strength';
  const display: Display = params.get('show') === 'level' ? 'level' : 'gap';
  const iso = b.countries.some((c) => c.iso3 === params.get('iso')) ? (params.get('iso') as string) : (b.countries[0]?.iso3 ?? 'USA');
  const tech = b.techs.includes(params.get('tech') ?? '') ? (params.get('tech') as string) : 'Batteries';
  const stage = b.stages.includes(params.get('stage') ?? '') ? (params.get('stage') as string) : 'all';
  const sort = (['gap', 'level', 'name'].includes(params.get('sort') ?? '') ? params.get('sort') : 'gap') as SectorSort;
  const picked: ModuleCell | undefined = b.cells.find((c) => moduleCellKey(c) === params.get('cell'));
  const step = Math.min(STEPS.length, Math.max(1, Number(params.get('step') ?? '1') || 1));

  const update = (next: Record<string, string>) => {
    const p = new URLSearchParams(params);
    for (const [k, v] of Object.entries(next)) p.set(k, v);
    setParams(p, { replace: false });
  };
  const set = (k: string, v: string) => update({ [k]: v });
  const onPick = (c: ModuleCell) => update({ cell: moduleCellKey(c) });
  const methodHref = (c: ModuleCell) => `?view=method&cell=${encodeURIComponent(moduleCellKey(c))}&step=1&lens=${lens}&measure=${measure}`;
  const labHref = (c: ModuleCell) => {
    const set_ = b.countries.find((x) => x.iso3 === c.iso3)?.set ?? 'us_pilot';
    return `/lab/policy-strength?${set_ !== 'us_pilot' ? `set=${encodeURIComponent(set_)}&` : ''}view=cell&cell=${encodeURIComponent(moduleCellKey(c))}`;
  };
  const methodCell = picked ?? b.cells.find((c) => c.iso3 === iso && c.tech === tech && c.stage === 'Assembly') ?? b.cells[0];
  const tabs: [string, string][] = [['country', 'By country'], ['sector', 'By sector'], ['method', 'Methodology, step by step']];

  return (
    <div className="mx-auto w-full min-w-0 max-w-6xl space-y-6 px-4 py-6" data-testid="policy-module">
      <header className="space-y-2">
        <div className="eyebrow">Sandbox · pilot module for the AIB Explorer · not linked from the Explorer</div>
        <h1 className="text-2xl font-medium text-paper">Policy against strategy</h1>
        <p className="max-w-3xl text-sm text-paper-dim">
          Is industrial policy where the strategy says it should be? Each country, technology and stage has a measured policy level (policy strength:
          how well instruments in force cover the cell's needs; or support intensity: how much support reaches it) and four goals that ask for a level:
          the country's strategic need and choice (Country module), the competitiveness its position requires, and the roles the AIB asks it to play.
        </p>
        <p className="max-w-3xl rounded-sm border border-alert px-3 py-2 text-sm text-alert" data-testid="module-notice">
          Pilot for review, not authoritative. Policy records are drafts (many facts marked "verify"); required levels are normative starting points;
          AIB roles are placed on headline technologies by a hand-made crosswalk. {b.countries.length} countries (the G20 members).
        </p>
        <p className="text-xs text-paper-mute">
          Module {b.module_version} · policy methodology {String(b.sources.policy_methodology_version)} · Country module data {b.sources.posture_created?.slice(0, 10)} · AIB {b.sources.compacts}
        </p>
      </header>

      <nav className="flex flex-wrap gap-2" aria-label="Policy module views">
        {tabs.map(([id, label]) => (
          <button key={id} type="button" className={`btn btn-sm ${view === id ? '' : 'btn-ghost'}`} aria-pressed={view === id} onClick={() => set('view', id)}>
            {label}
          </button>
        ))}
      </nav>

      <Controls b={b} lens={lens} measure={measure} display={display} set={set} />

      {view === 'country' && (
        <CountryView b={b} iso={iso} lens={lens} measure={measure} display={display} picked={picked} onPick={onPick} set={set} methodHref={methodHref} labHref={labHref} />
      )}
      {view === 'sector' && (
        <SectorView b={b} tech={tech} stage={stage} sort={sort} lens={lens} measure={measure} display={display} picked={picked} onPick={onPick} set={set} methodHref={methodHref} labHref={labHref} />
      )}
      {view === 'method' && methodCell && (
        <MethodView b={b} cell={methodCell} step={step} policyId={params.get('policy')} measure={measure} set={update} labHref={labHref(methodCell)} />
      )}
    </div>
  );
}

export default function PolicyModuleView() {
  useTitle('Policy against strategy (sandbox)');
  const [s, setS] = useState<Load>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    loadModule().then(
      (bundle) => live && setS({ status: 'ready', bundle }),
      (e: unknown) => live && setS({ status: 'error', message: e instanceof Error ? e.message : String(e) }),
    );
    return () => {
      live = false;
    };
  }, []);
  if (s.status === 'loading') return <p className="px-4 py-6 text-sm text-paper-dim">Loading the policy module…</p>;
  if (s.status === 'error')
    return (
      <p className="px-4 py-6 text-sm text-alert">
        The policy module data could not be loaded ({s.message}). Run scripts/46_build_policy_module.R.
      </p>
    );
  return <PolicyModule bundle={s.bundle} />;
}
