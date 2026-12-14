// /lab/policy-strength: the internal Industrial Policy Strength prototype (docs/industrial-policy-strength-methodology.md).
// No top-level tab: a place for reviewers, like /review. Three views, kept in the URL so a reviewer can share
// the exact score they disagree with:
//   ?view=cell&cell=USA|Batteries|Assembly     the cell's policy architecture
//   ?view=policy&policy=<id>@<cell>            one policy in one cell
//   ?view=method                               the methodology, ontology, matrices and review queue
// plus ?set=<id> for the country set (us_pilot, jpn, kor, aus, can; policy-strength-sets.json lists them).

import { useEffect, useMemo, useState } from 'react';
import { useSearchParams } from 'react-router';
import { useTitle } from '../shell/title.ts';
import { cellKey, loadBundle, loadSetIndex, policyCellOptions, type PolicySetEntry, type PolicyStrengthBundle } from './data.ts';
import { CellArchitecture } from './views/CellArchitecture.tsx';
import { MethodologyDebug } from './views/MethodologyDebug.tsx';
import { PolicyInspector } from './views/PolicyInspector.tsx';

type Load = { status: 'loading' } | { status: 'error'; message: string } | { status: 'ready'; bundle: PolicyStrengthBundle };

export function PolicyLab({ bundle, sets = [] }: { bundle: PolicyStrengthBundle; sets?: PolicySetEntry[] }) {
  const [params, setParams] = useSearchParams();
  const setId = params.get('set') ?? bundle.set?.set ?? 'us_pilot';
  const view = params.get('view') ?? 'cell';
  const cells = bundle.cells;
  const cell = cells.find((c) => cellKey(c) === params.get('cell')) ?? cells[0];
  const options = useMemo(() => policyCellOptions(bundle), [bundle]);
  const picked = options.find((o) => o.key === params.get('policy')) ?? options[0];
  const keep: Record<string, string> = setId !== 'us_pilot' ? { set: setId } : {};
  const set = (next: Record<string, string>) => setParams({ ...keep, ...next }, { replace: false });
  const policyHref = (policyId: string) =>
    `?${setId !== 'us_pilot' ? `set=${encodeURIComponent(setId)}&` : ''}view=policy&policy=${encodeURIComponent(`${policyId}@${cellKey(cell)}`)}`;
  const tabs: [string, string][] = [['cell', 'Cell architecture'], ['policy', 'Policy inspector'], ['method', 'Methodology & debug']];

  return (
    <div className="mx-auto w-full min-w-0 max-w-6xl space-y-6 px-4 py-6" data-testid="policy-lab">
      <header className="space-y-2">
        <div className="eyebrow">Lab · internal prototype</div>
        <h1 className="text-2xl font-medium text-paper">Industrial Policy Strength</h1>
        <p className="max-w-3xl text-sm text-paper-dim">
          How strong is the policy architecture for building, scaling, securing or maintaining a capability in one country, technology and
          supply-chain stage? Strength is the need-weighted coverage of the cell's binding constraints by policies that fit them, not a count
          of measures or dollars.
        </p>
        <p className="max-w-3xl rounded-sm border border-alert px-3 py-2 text-sm text-alert" data-testid="lab-notice">{bundle.notice}</p>
        {sets.length > 1 && (
          <label className="field block text-sm">
            <span className="mr-2 text-paper-dim">Country</span>
            <select
              className="max-w-full"
              value={setId}
              aria-label="Country"
              onChange={(e) => setParams(e.target.value === 'us_pilot' ? { view } : { set: e.target.value, view }, { replace: false })}
            >
              {sets.map((s) => (
                <option key={s.set} value={s.set}>
                  {s.label} · {s.records} records · mean strength {s.mean_strength}{s.mean_intensity != null ? ` · intensity ${s.mean_intensity}` : ''}
                </option>
              ))}
            </select>
          </label>
        )}
        <p className="text-xs text-paper-mute">
          {bundle.set?.label ?? 'United States'} · Methodology {bundle.methodology_version} · config {bundle.config_fingerprint.slice(0, 8)} · {bundle.records.length} records ·{' '}
          {bundle.cells.length} cells
        </p>
      </header>

      <nav className="flex flex-wrap gap-2" aria-label="Lab views">
        {tabs.map(([id, label]) => (
          <button
            key={id}
            type="button"
            className={`btn btn-sm ${view === id ? '' : 'btn-ghost'}`}
            aria-pressed={view === id}
            onClick={() => set(id === 'cell' ? { view: id, cell: cellKey(cell) } : id === 'policy' && picked ? { view: id, policy: picked.key } : { view: id })}
          >
            {label}
          </button>
        ))}
      </nav>

      {view === 'cell' && cell && (
        <>
          <label className="field block text-sm">
            <span className="mr-2 text-paper-dim">Cell</span>
            <select className="max-w-full" value={cellKey(cell)} onChange={(e) => set({ view: 'cell', cell: e.target.value })} aria-label="Cell">
              {cells.map((c) => (
                <option key={cellKey(c)} value={cellKey(c)}>
                  {c.country} | {c.tech} | {c.stage}
                </option>
              ))}
            </select>
          </label>
          <CellArchitecture cell={cell} records={bundle.records} policyHref={policyHref} />
        </>
      )}

      {view === 'policy' && picked && (
        <>
          <label className="field block text-sm">
            <span className="mr-2 text-paper-dim">Policy in cell</span>
            <select className="max-w-full" value={picked.key} onChange={(e) => set({ view: 'policy', policy: e.target.value })} aria-label="Policy in cell">
              {options.map((o) => (
                <option key={o.key} value={o.key}>{o.label}</option>
              ))}
            </select>
          </label>
          <PolicyInspector score={picked.score} cell={picked.cell} record={bundle.records.find((r) => r.policy_id === picked.score.policy_id)} />
        </>
      )}

      {view === 'method' && <MethodologyDebug bundle={bundle} />}
    </div>
  );
}

export default function PolicyLabView() {
  useTitle('Industrial Policy Strength (lab)');
  const [params] = useSearchParams();
  const setId = params.get('set') ?? 'us_pilot';
  const [sets, setSets] = useState<PolicySetEntry[]>([]);
  const [s, setS] = useState<Load>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    loadSetIndex().then((x) => live && setSets(x));
    return () => {
      live = false;
    };
  }, []);
  useEffect(() => {
    let live = true;
    setS({ status: 'loading' });
    const file = sets.find((x) => x.set === setId)?.file ?? (setId === 'us_pilot' ? 'policy-strength.json' : `policy-strength-${setId}.json`);
    loadBundle(file)
      .then((bundle) => live && setS({ status: 'ready', bundle }))
      .catch((e: unknown) => live && setS({ status: 'error', message: String(e) }));
    return () => {
      live = false;
    };
  }, [setId, sets]);
  if (s.status === 'loading') return <p className="px-4 py-6 text-sm text-paper-dim">Loading the policy strength prototype…</p>;
  if (s.status === 'error') {
    return (
      <p className="px-4 py-6 text-sm text-alert">
        The prototype data could not be loaded ({s.message}). Run scripts/44_build_industrial_policy_strength.R.
      </p>
    );
  }
  return <PolicyLab bundle={s.bundle} sets={sets} />;
}
