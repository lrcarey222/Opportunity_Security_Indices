// Country view: one country across every technology and stage. Each box reads the cell's policy against the chosen
// goal (or shows the policy level); the panel below reads the picked cell against all four goals.

import { fmt } from '../../policyLab/data.ts';
import { assess, mean, type LensId, type MeasureId, type ModuleCell, type PolicyModuleBundle } from '../data.ts';
import { CellBox, CellPanel, countClasses, Legend, LensNote, type Display } from '../parts.tsx';

export const TECH_ORDER = ['Batteries', 'Solar', 'Electric Grid', 'Electric Vehicles', 'Wind', 'Nuclear', 'Gas', 'Oil', 'Coal', 'Geothermal', 'Green Hydrogen'];

export function CountryView({ b, iso, lens, measure, display, picked, onPick, set, methodHref, labHref }: {
  b: PolicyModuleBundle; iso: string; lens: LensId; measure: MeasureId; display: Display; picked: ModuleCell | undefined;
  onPick: (c: ModuleCell) => void; set: (k: string, v: string) => void; methodHref: (c: ModuleCell) => string; labHref: (c: ModuleCell) => string;
}) {
  const cells = b.cells.filter((c) => c.iso3 === iso);
  const at = (t: string, s: string) => cells.find((c) => c.tech === t && c.stage === s);
  const country = b.countries.find((c) => c.iso3 === iso);
  const counts = countClasses(cells, lens, measure, b);
  const gaps = cells
    .map((c) => ({ c, a: assess(c, lens, measure, b) }))
    .filter((x) => x.a.cls === 'large_gap' || x.a.cls === 'partial_gap')
    .sort((x, y) => (y.a.gap ?? 0) - (x.a.gap ?? 0))
    .slice(0, 8);
  const techs = TECH_ORDER.filter((t) => b.techs.includes(t));
  return (
    <div className="space-y-4" data-testid="country-view">
      <label className="field block text-sm">
        <span className="mr-2 text-paper-dim">Country</span>
        <select value={iso} onChange={(e) => set('iso', e.target.value)} aria-label="Country">
          {b.countries.map((c) => (
            <option key={c.iso3} value={c.iso3}>{c.label} · {c.records} records</option>
          ))}
        </select>
      </label>
      <LensNote b={b} lens={lens} />
      <p className="text-sm text-paper-dim" data-testid="country-summary">
        {country?.label}: mean strength {fmt(mean(cells.map((c) => c.strength ?? 0)), 1)}, mean intensity {fmt(mean(cells.map((c) => c.intensity ?? 0)), 1)} ·{' '}
        {b.classes.order.filter((k) => counts[k] > 0).map((k) => `${counts[k]} ${b.classes.labels[k].toLowerCase()}`).join(' · ')}
      </p>
      <div className="overflow-x-auto">
        <table className="w-full border-separate border-spacing-0 text-sm" data-testid="country-matrix">
          <thead>
            <tr>
              <th className="text-left text-xs font-normal text-paper-mute">Technology</th>
              {b.stages.map((s) => (
                <th key={s} className="px-1 text-center text-xs font-normal text-paper-mute">{s}</th>
              ))}
            </tr>
          </thead>
          <tbody>
            {techs.map((t) => (
              <tr key={t}>
                <th scope="row" className="whitespace-nowrap pr-2 text-left text-sm font-normal text-paper-dim">{t}</th>
                {b.stages.map((s) => {
                  const c = at(t, s);
                  return <CellBox key={s} cell={c} lens={lens} measure={measure} display={display} b={b} onPick={onPick} selected={!!c && c === picked} />;
                })}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <Legend b={b} display={display} measure={measure} />
      {gaps.length > 0 && (
        <div>
          <h3 className="eyebrow mb-1">Largest gaps to this goal</h3>
          <ol className="list-decimal space-y-0.5 pl-5 text-sm text-paper-dim" data-testid="country-gaps">
            {gaps.map(({ c, a }) => (
              <li key={`${c.tech}-${c.stage}`}>
                <button type="button" className="link" onClick={() => onPick(c)}>{c.tech} · {c.stage}</button>: requires {fmt(a.required)}, has {fmt(a.measured)} (−{fmt(a.gap)})
              </li>
            ))}
          </ol>
        </div>
      )}
      {picked && picked.iso3 === iso && <CellPanel cell={picked} b={b} measure={measure} methodHref={methodHref(picked)} labHref={labHref(picked)} />}
    </div>
  );
}
