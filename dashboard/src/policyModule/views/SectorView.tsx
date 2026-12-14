// Sector view: one technology across the countries, stage by stage. Rows can be ordered by the average gap to the
// chosen goal, by policy level, or alphabetically; the panel below reads a picked cell against all four goals.

import { fmt } from '../../policyLab/data.ts';
import { assess, mean, type LensId, type MeasureId, type ModuleCell, type PolicyModuleBundle } from '../data.ts';
import { CellBox, CellPanel, Legend, LensNote, type Display } from '../parts.tsx';
import { TECH_ORDER } from './CountryView.tsx';

export type SectorSort = 'gap' | 'level' | 'name';

export function SectorView({ b, tech, stage, sort, lens, measure, display, picked, onPick, set, methodHref, labHref }: {
  b: PolicyModuleBundle; tech: string; stage: string; sort: SectorSort; lens: LensId; measure: MeasureId; display: Display; picked: ModuleCell | undefined;
  onPick: (c: ModuleCell) => void; set: (k: string, v: string) => void; methodHref: (c: ModuleCell) => string; labHref: (c: ModuleCell) => string;
}) {
  const cells = b.cells.filter((c) => c.tech === tech);
  const stages = stage === 'all' ? b.stages : [stage];
  const of = (iso: string, s: string) => cells.find((c) => c.iso3 === iso && c.stage === s);
  const score = (iso: string) => {
    const cs = stages.map((s) => of(iso, s)).filter((c): c is ModuleCell => !!c);
    if (sort === 'gap') return -(mean(cs.map((c) => assess(c, lens, measure, b).gap)) ?? -1);
    if (sort === 'level') return -(mean(cs.map((c) => (measure === 'strength' ? c.strength : c.intensity) ?? 0)) ?? 0);
    return 0;
  };
  const rows = [...b.countries].sort((x, y) => (sort === 'name' ? x.label.localeCompare(y.label) : score(x.iso3) - score(y.iso3) || x.label.localeCompare(y.label)));
  return (
    <div className="space-y-4" data-testid="sector-view">
      <div className="flex flex-wrap items-end gap-4 text-sm">
        <label className="field block">
          <span className="mr-2 text-paper-dim">Technology</span>
          <select value={tech} onChange={(e) => set('tech', e.target.value)} aria-label="Technology">
            {TECH_ORDER.filter((t) => b.techs.includes(t)).map((t) => (
              <option key={t} value={t}>{t}</option>
            ))}
          </select>
        </label>
        <label className="field block">
          <span className="mr-2 text-paper-dim">Stage</span>
          <select value={stage} onChange={(e) => set('stage', e.target.value)} aria-label="Stage">
            <option value="all">All six stages</option>
            {b.stages.map((s) => (
              <option key={s} value={s}>{s}</option>
            ))}
          </select>
        </label>
        <label className="field block">
          <span className="mr-2 text-paper-dim">Order countries by</span>
          <select value={sort} onChange={(e) => set('sort', e.target.value)} aria-label="Order countries by">
            <option value="gap">Largest gap first</option>
            <option value="level">Highest policy level first</option>
            <option value="name">Name</option>
          </select>
        </label>
      </div>
      <LensNote b={b} lens={lens} />
      <div className="overflow-x-auto">
        <table className="w-full border-separate border-spacing-0 text-sm" data-testid="sector-matrix">
          <thead>
            <tr>
              <th className="text-left text-xs font-normal text-paper-mute">Country</th>
              {stages.map((s) => (
                <th key={s} className="px-1 text-center text-xs font-normal text-paper-mute">{s}</th>
              ))}
              <th className="px-1 text-left text-xs font-normal text-paper-mute">Mean gap</th>
            </tr>
          </thead>
          <tbody>
            {rows.map((ct) => {
              const cs = stages.map((s) => of(ct.iso3, s));
              const mg = mean(cs.map((c) => (c ? assess(c, lens, measure, b).gap : null)));
              return (
                <tr key={ct.iso3}>
                  <th scope="row" className="whitespace-nowrap pr-2 text-left text-sm font-normal text-paper-dim">{ct.label}</th>
                  {cs.map((c, i) => (
                    <CellBox key={stages[i]} cell={c} lens={lens} measure={measure} display={display} b={b} onPick={onPick} selected={!!c && c === picked} />
                  ))}
                  <td className="tabular px-1 text-xs text-paper-mute">{mg == null ? '–' : `−${fmt(mg)}`}</td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>
      <Legend b={b} display={display} measure={measure} />
      {picked && picked.tech === tech && <CellPanel cell={picked} b={b} measure={measure} methodHref={methodHref(picked)} labHref={labHref(picked)} />}
    </div>
  );
}
