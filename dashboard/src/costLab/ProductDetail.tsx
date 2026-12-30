// One product for one economy: the gap to China, the same economy after credits or improvements, the other suppliers,
// and every figure in the table behind them.

import { Link } from 'react-router';
import { stageDisplay, stageSlug, techSlug } from '../lib/stages.ts';
import { capacityText, gapText, rangeText, shownOnly, sourcesText, STATUS_LABEL, valueText, type CostBundle, type CostProduct, type CostRow, type GroupId } from './data.ts';

const HOME_WORDS: Record<CostRow['case'], string> = {
  baseline: 'Cost here against the Chinese selling price',
  tax_credit: 'After tax credits',
  improved: 'If the improvements listed all work',
};

function Block({ title, children }: { title: string; children: React.ReactNode }) {
  return (
    <section className="space-y-2 border-t-2 border-ink-600 pt-3">
      <h3 className="text-sm font-medium text-paper">{title}</h3>
      {children}
    </section>
  );
}

export function ProductDetail({ b, product: p, group }: { b: CostBundle; product: CostProduct; group: GroupId }) {
  const label = (id: string) => b.sources.find((s) => s.id === id)?.label ?? id;
  const here = b.groups.find((g) => g.id === group) as CostBundle['groups'][number];
  const place = here.label === 'United States' ? 'the United States' : here.label;
  const r = p.readings[group];
  const home = p.rows.filter((x) => x.group === group && x.role === 'home');
  const others = b.groups.filter((g) => g.id !== group && p.readings[g.id].status !== 'not_measured')
    .sort((x, y) => (p.readings[x.id].low as number) - (p.readings[y.id].low as number));
  const order = (x: CostRow) => (x.group === group ? 0 : x.group === 'CHN' ? 1 : 2 + b.groups.findIndex((g) => g.id === x.group));
  const rows = [...p.rows].sort((x, y) => order(x) - order(y));
  const cap = p.capacity;

  return (
    <article className="panel space-y-5 px-4 py-5 lg:px-6" data-testid="cost-detail">
      <header className="space-y-1">
        <div className="flex flex-wrap items-baseline justify-between gap-x-4 gap-y-1">
          <h2 className="text-xl font-medium text-paper">{p.label}, {here.label}</h2>
          <Link className="text-sm underline" to={`/sector/${techSlug(p.tech)}/${stageSlug(p.stage)}`}>
            {p.tech}, {stageDisplay(p.stage)} in Sectors
          </Link>
        </div>
        {p.note && <p className="max-w-3xl text-sm text-paper-dim">{p.note}</p>}
      </header>

      <div className="grid gap-5 md:grid-cols-3">
        <Block title="How far above China's cost?">
          {r.status === 'not_measured' ? (
            <p className="text-sm text-paper-dim">
              Not measured. {p.rows.some((x) => x.group === group)
                ? `None of the figures found for ${place} counts. They are in the table below, with the reason.`
                : `No like-for-like figure was found for ${place}.`}
            </p>
          ) : (
            <>
              <p className="text-lg text-paper" data-testid="cost-reading">{rangeText(r)}</p>
              <p className="text-sm text-paper-dim">
                {STATUS_LABEL[r.status]}, from {sourcesText(r)}.
                {r.status === 'disputed' && ' Do not quote a single figure until this is resolved.'}
              </p>
              {here.note && <p className="text-xs text-paper-mute">{here.note}</p>}
            </>
          )}
        </Block>

        <Block title={`Can ${place} close the gap?`}>
          {home.length === 0 ? (
            <p className="text-sm text-paper-dim">This table holds no figure after support or improvements.</p>
          ) : (
            <ul className="space-y-2 text-sm text-paper-dim" data-testid="cost-home">
              {home.map((x) => (
                <li key={x.id}>
                  <span className="text-paper">{HOME_WORDS[x.case]}{x.case !== 'baseline' && x.basis === 'cost_vs_price' ? ', against the Chinese selling price' : ''}, {x.year}:</span>{' '}
                  {gapText(x.gap as number)} ({label(x.source)})
                  {x.note && <span className="block text-xs text-paper-mute">{x.note}</span>}
                </li>
              ))}
            </ul>
          )}
          {home.some((x) => x.case === 'tax_credit') && <p className="text-xs text-paper-mute">US credit rules changed in July 2025. Check the current rules before using these figures.</p>}
        </Block>

        <Block title="What do other suppliers cost?">
          {others.length === 0 ? (
            <p className="text-sm text-paper-dim">Not measured. No source prices another supplier.</p>
          ) : (
            <ul className="space-y-1 text-sm text-paper-dim" data-testid="cost-others">
              {others.map((g) => (
                <li key={g.id}><span className="text-paper">{g.label}:</span> {rangeText(p.readings[g.id])}</li>
              ))}
            </ul>
          )}
          {cap && (
            <p className="text-sm text-paper-dim">
              China has {cap.china_share}% of world {cap.kind} of {cap.covers} ({cap.year}).
              {cap.world && ` About ${capacityText(cap.world.outside_china, cap.world.unit)} sits elsewhere, applying that share to ${cap.world.year} capacity.`}
            </p>
          )}
          {others.length > 0 && <p className="text-xs text-paper-mute">No public source says how much these suppliers would sell at that cost.</p>}
        </Block>
      </div>

      <section>
        <h3 className="mb-2 text-sm font-medium text-paper">Every figure in the table</h3>
        <div className="overflow-x-auto">
          <table className="data-table" data-testid="cost-table">
            <thead>
              <tr><th>Economy</th><th className="num">Figure</th><th>Against China</th><th>Source</th><th>Where</th><th>Note</th></tr>
            </thead>
            <tbody>
              {rows.map((x) => {
                const s = b.sources.find((q) => q.id === x.source);
                const why = shownOnly(x);
                return (
                  <tr key={x.id} aria-selected={x.group === group}>
                    <td className="whitespace-nowrap">{x.economy}</td>
                    <td className="num whitespace-nowrap">{valueText(x) || 'Gap only'}</td>
                    <td className="whitespace-nowrap">{x.gap === undefined ? '' : gapText(x.gap)}{why && <div className="text-xs text-paper-mute">{why}</div>}</td>
                    <td className="whitespace-nowrap"><a href={s?.url} target="_blank" rel="noreferrer">{s?.label}</a><div className="text-xs text-paper-mute">{x.year}</div></td>
                    <td className="min-w-[10rem] text-xs">{x.locator}</td>
                    <td className="min-w-[14rem] text-xs">{x.note}</td>
                  </tr>
                );
              })}
            </tbody>
          </table>
        </div>
        <p className="mt-2 text-xs text-paper-mute">
          The range uses only figures that compare cost with cost before tax credits, and one figure per publisher. Labelled rows are shown and not counted.
        </p>
      </section>
    </article>
  );
}
