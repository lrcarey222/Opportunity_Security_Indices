// What goes into the cost in China, one bar a product, and the results of the cost model's test. No modelled cost is shown.

import { Disclosure } from '../components/ui.tsx';
import { CHECKS, INPUTS, VERSION_LABEL, type Makeup, type ModelBundle, type TestRun } from './model.ts';

const ROW = 'grid grid-cols-1 gap-x-4 gap-y-1 border-b border-white/5 py-1.5 md:grid-cols-[13rem_minmax(0,1fr)] md:items-center';

function Bar({ m }: { m: Makeup }) {
  const inputs = INPUTS.filter((k) => m[k.id] > 0);
  return (
    <div className="flex h-6 w-full gap-0.5" role="img" aria-label={`${m.label}: ${inputs.map((k) => `${k.label.toLowerCase()} ${Math.round(m[k.id])}%`).join(', ')}`}>
      {inputs.map((k) => (
        <span
          key={k.id}
          title={`${k.label}: ${Math.round(m[k.id])}%`}
          className="flex h-full min-w-px items-center justify-center overflow-hidden text-xs font-medium tabular text-ink-900"
          style={{ flexGrow: m[k.id], flexBasis: 0, background: k.color }}
        >
          {m[k.id] >= 7 ? `${Math.round(m[k.id])}%` : ''}
        </span>
      ))}
    </div>
  );
}

export function CostMakeup({ m }: { m: ModelBundle }) {
  const source = (id: string) => m.sources.find((s) => s.id === id)?.label ?? id;
  return (
    <section aria-label="What goes into the cost in China" className="space-y-3" data-testid="cost-makeup">
      <h2 className="text-lg font-medium text-paper">What goes into the cost in China</h2>
      <p className="max-w-3xl text-sm text-paper-dim">
        Materials and parts are most of the cost for most products. Energy is the largest cost in polysilicon and wafers. A share does not show
        how much an input adds to the gap with China. Each step counts its own costs only. Battery cells and the whole solar module count every
        step before them, except that cathode precursor counts as a bought material. For wind nacelles, the gearbox, generator and other parts
        count as bought, so the labour in them does not show.
      </p>
      <div className="panel px-4 py-4">
        <ul className="mb-3 flex flex-wrap gap-x-5 gap-y-1 text-sm text-paper-dim">
          {INPUTS.map((k) => <li key={k.id} className="flex items-center gap-2"><span aria-hidden="true" className="h-3 w-3" style={{ background: k.color }} />{k.label}</li>)}
        </ul>
        {m.groups.map((g) => (
          <div key={g.id}>
            <h3 className="eyebrow mt-3 border-b hairline pb-1">{g.label}</h3>
            {m.makeup.filter((x) => x.group === g.id).map((x) => (
              <div key={x.id} className={ROW}>
                <span className="px-2 text-sm text-paper-dim">{x.label}<span className="block text-xs text-paper-mute">{source(x.sources[0])}{x.note ? `, ${x.note}` : ''}</span></span>
                <Bar m={x} />
              </div>
            ))}
          </div>
        ))}
      </div>
      <p className="max-w-3xl text-xs text-paper-mute">
        These shares describe costs in China and were not tested. IEA figures are measured from its chart and are for 2024.
        The rest come from one Chinese producer's accounts each, mostly for 2025. There, plant is book depreciation without a return on the money
        invested, and other is what the accounts leave over, such as delivery and consumables. Compare the two kinds with care.
      </p>
      <Disclosure summary="Sources for the cost make-up">
        <ul className="space-y-1.5 text-sm text-paper-dim">
          {m.sources.map((s) => <li key={s.id}><span className="text-paper">{s.label}.</span> <a href={s.url} target="_blank" rel="noreferrer">{s.citation}</a>.</li>)}
        </ul>
      </Disclosure>
    </section>
  );
}

// .data-table's own rules win over utility classes, so what this table needs differently is set in place.
const QUESTION = { whiteSpace: 'normal', textTransform: 'none', letterSpacing: 'normal', fontSize: '0.875rem', color: 'var(--color-paper)' } as const;

function RunTable({ run }: { run: TestRun }) {
  const cols = run.groups.flatMap((g) => g.versions.map((v) => ({ g, v })));
  return (
    <div className="overflow-x-auto">
      <table className="data-table" style={{ tableLayout: 'fixed', minWidth: '44rem' }}>
        <caption className="pb-2 text-left text-sm font-medium text-paper">{run.label}</caption>
        <thead>
          <tr>{run.groups.map((g) => <th key={g.id} colSpan={g.versions.length} scope="colgroup">{g.label}, {g.versions[0]?.comparisons} published gaps, {g.from_one_study} from one study</th>)}</tr>
          <tr>{cols.map(({ g, v }) => <th key={`${g.id}-${v.id}`} scope="col" style={{ whiteSpace: 'normal', verticalAlign: 'top' }}>{VERSION_LABEL[v.id]}</th>)}</tr>
        </thead>
        {CHECKS.map((k) => (
          <tbody key={k.id}>
            <tr>
              <th colSpan={cols.length} scope="rowgroup" style={QUESTION}>
                <span className="sticky left-3 inline-block max-w-[70vw]">{k.ask}</span>
              </th>
            </tr>
            <tr>
              {cols.map(({ g, v }) => {
                const c = v.checks.find((x) => x.id === k.id);
                return (
                  <td key={`${g.id}-${v.id}`}>
                    {c && <><span className={c.passed ? 'text-paper' : 'font-medium text-paper'}>{c.passed ? '✓ Met' : '✗ Missed'}</span>: {k.result(c)}<div className="text-xs text-paper-mute">Mark: {k.mark(c)}</div></>}
                  </td>
                );
              })}
            </tr>
          </tbody>
        ))}
      </table>
    </div>
  );
}

export function ModelTest({ m }: { m: ModelBundle }) {
  return (
    <section aria-label="Cost model test" className="space-y-3" data-testid="cost-model-test">
      <h2 className="text-lg font-medium text-paper">Can a model fill in the missing costs? Not yet</h2>
      <div className="max-w-3xl space-y-2 text-sm text-paper-dim">
        <p>
          A cost model was built from wages, energy prices and financing costs in 14 economies, with plant costs where a source gives them. It was
          tested against the published gaps to China in nine of them. It had to meet four marks set before the first run. Neither solar nor
          batteries did.
        </p>
        <p>
          A review then found errors in the inputs, in the calculation and in how Stanford's published figures were matched. With those
          corrected, batteries met the four marks when only wages, energy and financing differ. That came from restating Stanford's cathode
          figures, not from a better estimate, and it turns on one comparison out of ten. The first results were known by then, so it is not a
          fresh test.
        </p>
        <p>
          A third run added two published gaps, Roland Berger's for battery cells and solar modules in the EU. The cost ranges above do not count
          them, because they leave plant cost out. The test uses them, also in the published ranges it checks against. No verdict changed, and the battery pass still turns on one comparison. With only wages, energy and financing, the model came 10 points above the new solar gap and about 8
          below the new battery gap. The battery result is close for the wrong reason: the model puts most of the gap in labour, and Roland Berger
          puts most of it in materials. The fuller version came 35 points above on solar and 6 above on batteries. One new gap for each group is
          too few for a fresh test, which needs five.
        </p>
        <p>
          The wind gaps on this page are not part of the test. Only one of them is recent and independent of the model's inputs, and the test needs five.
        </p>
        <p>This page therefore shows no modelled costs. Showing them would take new published figures to test against.</p>
      </div>
      {m.runs.map((r) => <div key={r.id} className="panel px-4 py-4"><RunTable run={r} /></div>)}
      <p className="max-w-3xl text-xs text-paper-mute">Points are points of the cost in China: a gap of 20 points means 20% dearer than China. Roland Berger leaves plant cost out, so its two gaps are compared with the model without plant cost.</p>
    </section>
  );
}
