// /lab/cost-evidence: published production costs for batteries, graphite, solar and wind, as a gap to China. A test page (no
// tab, no link from the Explorer) while expert review round 1 is open. Nothing here feeds a score or a choice.
//   ?economy=USA&product=battery-cells

import { useEffect, useState } from 'react';
import { useSearchParams } from 'react-router';
import { Disclosure, FilterRow, Loading, Notice, PageHead, Select } from '../components/ui.tsx';
import { stageDisplay } from '../lib/stages.ts';
import { TipBox, useHtmlTip } from '../sector/charts/HtmlTip.tsx';
import { useTitle } from '../shell/title.ts';
import { gapText, loadCostEvidence, rangeText, sourcesText, STATUS_LABEL, uncountedText, valueText, type CostBundle, type CostRow } from './data.ts';
import { GapStrip, StripAxis } from './GapStrip.tsx';
import { CostMakeup, ModelTest } from './CostMakeup.tsx';
import { loadCostModel, type ModelBundle } from './model.ts';
import { ProductDetail } from './ProductDetail.tsx';

const GRID = 'grid grid-cols-1 gap-x-4 gap-y-1 md:grid-cols-[13rem_minmax(0,1fr)_12rem] md:items-center';

export function CostLab({ bundle: b, model }: { bundle: CostBundle; model?: ModelBundle }) {
  const [params, setParams] = useSearchParams();
  const { hostRef, tip, atElement, hide } = useHtmlTip<HTMLDivElement>();
  const group = (b.groups.find((g) => g.id === params.get('economy')) ?? b.groups[0]).id;
  const product = b.products.find((p) => p.id === params.get('product')) ?? b.products[0];
  const here = b.groups.find((g) => g.id === group) as CostBundle['groups'][number];
  const label = (id: string) => b.sources.find((s) => s.id === id)?.label ?? id;
  const set = (k: string, v: string) => {
    const q = new URLSearchParams(params);
    q.set(k, v);
    setParams(q, { replace: true, preventScrollReset: true });
  };
  const show = (el: Element, rows: CostRow[]) =>
    atElement(el, (
      <div className="space-y-1.5">
        {rows.map((r) => (
          <div key={r.id}>
            <div className="text-sm font-medium text-paper">{gapText(r.gap as number)}</div>
            <div>{label(r.source)}, {r.economy}</div>
            {r.value !== undefined && <div>{valueText(r)}</div>}
          </div>
        ))}
      </div>
    ));

  return (
    <div className="mx-auto w-full min-w-0 max-w-6xl space-y-8 px-4 py-8" data-testid="cost-lab">
      <PageHead
        eyebrow="Test page, not linked from the Explorer"
        title="What it costs to make, compared with China"
        lede="Published production costs for batteries, graphite, solar and wind. Each dot is one figure from a published source, compared with China's cost in the same source. IRENA's figures are recalculated here with its own workbook, and the IEA's whole wind turbine is added up here from its charts. Sources often disagree, so the page shows ranges rather than one number."
      />
      <Notice kind="warning" title="This page does not change any choice">
        The figures are not used in the Explorer's scores or strategic choices. They are new and have not had expert review.
      </Notice>

      <section aria-label="Cost gaps by product">
        <FilterRow>
          <Select label="Economy" value={group} options={b.groups.map((g) => ({ value: g.id, label: g.label }))} onChange={(v) => set('economy', v)} />
        </FilterRow>
        <h2 className="mb-1 text-lg font-medium text-paper">Cost in {here.label === 'United States' ? 'the United States' : here.label} above China's</h2>
        {here.note && <p className="mb-2 max-w-3xl text-sm text-paper-mute">{here.note}</p>}
        <div ref={hostRef} className="panel relative px-4 py-4" data-testid="cost-strips">
          <div className={GRID}><span className="hidden md:block" /><StripAxis bands={b.bands} /><span className="hidden md:block" /></div>
          {[...new Set(b.products.map((p) => p.tech))].map((tech) => (
            <div key={tech}>
              <h3 className="eyebrow mt-3 border-b hairline pb-1">{tech}</h3>
              {b.products.filter((p) => p.tech === tech).map((p) => {
                const r = p.readings[group];
                const on = p.id === product.id;
                return (
                  <div key={p.id} className={`${GRID} border-b border-white/5 py-1 ${on ? 'bg-ink-700' : ''}`}>
                    <button type="button" className="px-2 py-1 text-left" aria-pressed={on} onClick={() => set('product', p.id)}>
                      <span className={`block text-sm ${on ? 'font-medium text-paper' : 'text-paper-dim hover:text-paper'}`}>{p.label}</span>
                      <span className={`block text-xs ${on ? 'text-paper-dim' : 'text-paper-mute'}`}>{stageDisplay(p.stage)}</span>
                    </button>
                    <GapStrip rows={p.rows.filter((x) => x.group === group && x.role === 'estimate')} uncounted={p.rows.some((x) => x.group === group)} bands={b.bands} sourceLabel={label} onShow={show} onHide={hide} />
                    <div className="px-2 text-sm">
                      <span className="block text-paper">{STATUS_LABEL[r.status]}</span>
                      {r.status !== 'not_measured' && <span className={`block text-xs ${on ? 'text-paper-dim' : 'text-paper-mute'}`}>{rangeText(r)}, {sourcesText(r)}{uncountedText(p, group)}</span>}
                    </div>
                  </div>
                );
              })}
            </div>
          ))}
          <TipBox tip={tip} hostWidth={hostRef.current?.clientWidth ?? 0} />
        </div>
        <p className="mt-2 max-w-3xl text-xs text-paper-mute">
          Small is under {b.bands.small_max}%, material is {b.bands.small_max}% to {b.bands.large_min}%, large is over {b.bands.large_min}%.
          Sources disagree when they fall in different bands and are more than {b.bands.dispute_spread} points apart. Select a product to see its figures.
        </p>
      </section>

      <ProductDetail b={b} product={product} group={group} />

      {model && <CostMakeup m={model} />}
      {model && <ModelTest m={model} />}

      <section>
        <Disclosure summary="All economies in one table">
          <div className="overflow-x-auto">
            <table className="data-table" data-testid="cost-matrix">
              <thead><tr><th>Product</th>{b.groups.map((g) => <th key={g.id}>{g.label}</th>)}</tr></thead>
              <tbody>
                {b.products.map((p) => (
                  <tr key={p.id}>
                    <td className="whitespace-nowrap text-paper">{p.label}</td>
                    {b.groups.map((g) => {
                      const r = p.readings[g.id];
                      return <td key={g.id}>{r.status === 'not_measured' ? <span className="text-paper-mute">Not measured</span> : <>{rangeText(r)}<div className="text-xs text-paper-mute">{STATUS_LABEL[r.status]}, {sourcesText(r)}{uncountedText(p, g.id)}</div></>}</td>;
                    })}
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        </Disclosure>
        <Disclosure summary="What is still not measured">
          <ul className="space-y-1.5 text-sm text-paper-dim" data-testid="cost-not-found">
            {b.not_found.map((x) => <li key={x.label}><span className="text-paper">{x.label}:</span> {x.note}</li>)}
          </ul>
        </Disclosure>
        <Disclosure summary="Sources, and what each one counts">
          <ul className="space-y-3 text-sm text-paper-dim" data-testid="cost-sources">
            {b.sources.map((s) => (
              <li key={s.id}>
                <span className="text-paper">{s.label}.</span> <a href={s.url} target="_blank" rel="noreferrer">{s.citation}</a>. {s.counts}
                {s.reuse !== 'open' && <span className="block text-xs text-paper-mute">Licence: {s.licence}. {s.reuse === 'check' ? 'Not confirmed yet.' : 'Cited here with credit.'}</span>}
              </li>
            ))}
          </ul>
        </Disclosure>
        <Disclosure summary="Left out on purpose">
          <ul className="space-y-1.5 text-sm text-paper-dim">
            {b.left_out.map((x) => <li key={x.label}><span className="text-paper">{x.label}:</span> {x.reason}</li>)}
          </ul>
        </Disclosure>
      </section>
      <p className="text-xs text-paper-mute">Evidence as of {b.as_of}.</p>
    </div>
  );
}

type Load = { status: 'loading' } | { status: 'error'; message: string } | { status: 'ready'; bundle: CostBundle; model?: ModelBundle };

export default function CostLabView() {
  useTitle('Cost evidence (test page)');
  const [s, setS] = useState<Load>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    // the published figures stand without the model's part, so a missing model file only drops its two sections
    Promise.all([loadCostEvidence(), loadCostModel().catch(() => undefined)]).then(
      ([bundle, model]) => live && setS({ status: 'ready', bundle, model }),
      (e: unknown) => live && setS({ status: 'error', message: e instanceof Error ? e.message : String(e) }),
    );
    return () => {
      live = false;
    };
  }, []);
  if (s.status === 'loading') return <Loading label="Loading the cost evidence" />;
  if (s.status === 'error')
    return (
      <div className="mx-auto max-w-6xl px-4 py-8">
        <Notice kind="error" title="The cost evidence is unavailable right now">Reload the page to try again ({s.message}).</Notice>
      </div>
    );
  return <CostLab bundle={s.bundle} model={s.model} />;
}
