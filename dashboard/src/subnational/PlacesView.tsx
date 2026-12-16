// "Where in the US" /countries/USA/places: the sub-national module's technology x stage fit
// (subnational/docs/sector_fit.md). Pick a technology and a supply-chain stage: the header gives the US choice
// for that node (the posture bundle, the Explorer's terms), the map and the table rank the 1,366 AIZ candidate
// regions by place evidence (Established, Emerging, Ready, Partial, Site only, Weak), and a region opens a
// drawer with its evidence at every stage. URL state: ?tech=&stage=&region=&plants=1. Lazy route chunk: the
// Country profile never loads it (its only link is the small PlacesTeaser card).

import { useMemo } from 'react';
import { Link, useParams, useSearchParams } from 'react-router';
import { Loading, Notice, PageHead, Segmented, Switch } from '../components/ui.tsx';
import { Term } from '../components/Term.tsx';
import { useTitle } from '../shell/title.ts';
import { PAGE } from '../country/CountryLayout.tsx';
import { useSubnational } from './data.ts';
import type { PlacesDoc } from './contract.ts';
import { UsMap } from './UsMap.tsx';
import { LABEL_COLOR, LABEL_MEANING, fmtCap, fmtCapex, regionStages, stageLabels, stagePlants, stageRows, type PlaceRow } from './derive.ts';

const SHOWN_IN_TABLE = new Set(['Established', 'Emerging', 'Ready']);

export default function PlacesView() {
  const { iso3 } = useParams();
  useTitle('Where in the US', 'country');
  if ((iso3 ?? '').toUpperCase() !== 'USA') {
    return (
      <div className={PAGE}>
        <PageHead eyebrow="COUNTRIES · WHERE IN THE COUNTRY" title="Sub-national view" lede="" />
        <Notice kind="info" title="Only the United States for now">
          The sub-national view covers US candidate regions only.{' '}
          <Link className="link" to="/countries/USA/places">
            Open it for the United States &rarr;
          </Link>
        </Notice>
      </div>
    );
  }
  return <UsPlaces />;
}

function UsPlaces() {
  const { data, error, retry } = useSubnational();
  if (error) {
    return (
      <div className={PAGE}>
        <PageHead eyebrow="COUNTRIES · UNITED STATES" title="Where in the US" lede="" />
        <Notice
          kind={error.code === 'NO_DATA' ? 'info' : 'error'}
          title={error.code === 'NO_DATA' ? 'The sub-national data is not in this build' : 'The sub-national data could not be loaded'}
          action={error.code === 'NO_DATA' ? undefined : <button type="button" className="btn btn-ghost btn-sm" onClick={retry}>Retry</button>}
        >
          {error.message}
        </Notice>
      </div>
    );
  }
  if (!data) {
    return (
      <div className={PAGE}>
        <PageHead eyebrow="COUNTRIES · UNITED STATES" title="Where in the US" lede="" />
        <div className="min-h-[60vh]">
          <Loading label="Loading the US regions" />
        </div>
      </div>
    );
  }
  return <Places doc={data.places} states={data.states} credits={data.manifest.credits} posture={data.manifest.posture} />;
}

function Places({ doc, states, credits, posture }: { doc: PlacesDoc; states: import('geojson').FeatureCollection; credits: string[]; posture: { bundle?: string; commit?: string } }) {
  const [sp, setSp] = useSearchParams();
  const ti = Math.max(0, doc.techs.findIndex((t) => t.id === sp.get('tech')));
  const tech = doc.techs[ti];
  const firstCovered = Math.max(0, tech.stages.findIndex((s) => s.covered));
  const siQ = tech.stages.findIndex((s) => s.id === sp.get('stage'));
  const si = siQ >= 0 ? siQ : tech.stages.findIndex((s) => s.id === 'assembly') >= 0 ? tech.stages.findIndex((s) => s.id === 'assembly') : firstCovered;
  const stage = tech.stages[si];
  const regionId = sp.get('region');
  const region = regionId ? doc.regions.id.indexOf(regionId) : -1;
  const showPlants = sp.get('plants') === '1';
  const set = (k: string, v: string | null) => {
    const n = new URLSearchParams(sp);
    if (v === null) n.delete(k);
    else n.set(k, v);
    setSp(n, { replace: true, preventScrollReset: true });
  };
  const rows = useMemo(() => stageRows(doc, ti, si), [doc, ti, si]);
  const plants = useMemo(() => stagePlants(doc, ti, si), [doc, ti, si]);
  const hasCapacity = !!stage.capacity_unit;
  const table = rows.filter((r) => SHOWN_IN_TABLE.has(r.label));
  return (
    <div className={PAGE}>
      <PageHead
        eyebrow="COUNTRIES · UNITED STATES · SUB-NATIONAL"
        title="Where in the US"
        lede={
          <>
            Which US regions already host each step of a supply chain, which have plants coming, and which could host one. The {doc.regions.id.length.toLocaleString()} regions are the AIZ Landscape Assessment&apos;s candidate geographies (metro areas split at state lines and non-metro economic areas). The labels describe <Term id="place_evidence" plain>place evidence</Term>, not a policy choice; the US choice for each step comes from the strategy.
          </>
        }
        wideLede
      />
      <div className="mb-4 flex flex-wrap items-end gap-4">
        <Segmented label="Technology" value={tech.id} options={doc.techs.map((t) => ({ value: t.id, label: t.name }))} onChange={(v) => { const n = new URLSearchParams(sp); n.set('tech', v); n.delete('stage'); setSp(n, { replace: true }); }} />
        <Segmented label="Supply-chain step" value={stage.id} options={tech.stages.map((s) => ({ value: s.id, label: s.osi_stage, title: s.name }))} onChange={(v) => set('stage', v)} />
        <Switch label="Show plants" checked={showPlants} onChange={(v) => set('plants', v ? '1' : null)} disabled={!plants.length} hint={plants.length ? `${plants.length} plants` : 'No plant list for this step'} />
      </div>
      <ChoiceHeader techName={tech.name} stage={stage} />
      {!stage.covered ? (
        <Notice kind="info" title="Not covered yet">
          {stage.note || 'There is no data source for this step yet.'}
        </Notice>
      ) : (
        <>
          <Legend stageLabels={stageLabels(stage)} counts={stage.counts} />
          <div className="panel mb-6 p-2">
            <UsMap states={states} rows={rows} plants={plants} showPlants={showPlants} hasCapacity={hasCapacity} capacityUnit={stage.capacity_unit} selected={region >= 0 ? region : null} onSelect={(r) => set('region', doc.regions.id[r])} />
            <p className="px-2 pb-1 text-xs text-paper-mute">
              Bubbles: Established and Emerging regions, sized by {hasCapacity ? `capacity (${stage.capacity_unit}, pipeline at half weight)` : 'investment (pipeline at half weight)'}; rings: Ready; dots: Partial.{showPlants ? ' Diamonds: plants (filled = operating).' : ''}
            </p>
          </div>
          <RankTable rows={table} hasCapacity={hasCapacity} unit={stage.capacity_unit} onSelect={(r) => set('region', doc.regions.id[r])} />
        </>
      )}
      <Footer credits={credits} posture={posture} />
      {region >= 0 && <RegionDrawer doc={doc} r={region} onClose={() => set('region', null)} onPick={(t, s) => { const n = new URLSearchParams(sp); n.set('tech', doc.techs[t].id); n.set('stage', doc.techs[t].stages[s].id); setSp(n, { replace: true }); }} />}
    </div>
  );
}

function ChoiceHeader({ techName, stage }: { techName: string; stage: PlacesDoc['techs'][number]['stages'][number] }) {
  const pct = (v: number | null) => (v === null ? '–' : String(Math.round(v * 100)));
  return (
    <section className="panel mb-4 px-4 py-3" aria-label="US choice for this step">
      <div className="eyebrow mb-1">US choice for this step</div>
      <div className="text-lg text-paper">
        {techName} · {stage.osi_stage}: <span className="font-medium">{stage.us_choice ?? 'Not assessed'}</span>
      </div>
      {stage.choice_means && <p className="mt-1 text-sm text-paper-dim">{stage.choice_means}.</p>}
      <p className="mt-1 text-xs text-paper-mute">
        <Term id="need" plain>Need</Term> {pct(stage.us_need)} · <Term id="industrial_opportunity" plain>prize</Term> {pct(stage.us_prize)} · <Term id="competitive_position" plain>position</Term> {pct(stage.us_position)}
        {stage.us_confidence ? ` · confidence ${stage.us_confidence}` : ''} · {stage.name}
      </p>
      {stage.home_gap && <p className="mt-2 text-sm text-signal">{stage.home_gap}.</p>}
      {stage.covered && stage.note && <p className="mt-2 text-xs text-paper-mute">{stage.note}</p>}
    </section>
  );
}

function Legend({ stageLabels: labs, counts }: { stageLabels: string[]; counts: Record<string, number | undefined> }) {
  return (
    <ul className="mb-3 flex flex-wrap gap-x-5 gap-y-1 text-sm" aria-label="Labels">
      {labs.map((l) => (
        <li key={l} className="flex items-center gap-2" title={LABEL_MEANING[l as keyof typeof LABEL_MEANING]}>
          <span aria-hidden className="inline-block h-3 w-3 rounded-full" style={{ background: l === 'Ready' ? 'transparent' : LABEL_COLOR[l as keyof typeof LABEL_COLOR], border: `2px solid ${LABEL_COLOR[l as keyof typeof LABEL_COLOR]}` }} />
          <span className="text-paper">{l}</span>
          <span className="text-paper-mute">{(counts[l] ?? 0).toLocaleString()}</span>
        </li>
      ))}
    </ul>
  );
}

function RankTable({ rows, hasCapacity, unit, onSelect }: { rows: PlaceRow[]; hasCapacity: boolean; unit: string | null; onSelect: (r: number) => void }) {
  if (!rows.length) return <p className="mb-6 text-sm text-paper-mute">No region is Established, Emerging or Ready for this step.</p>;
  return (
    <div className="relative mb-6 overflow-x-auto">
      <table className="data-table">
        <caption className="sr-only">Regions that are Established, Emerging or Ready for this step</caption>
        <thead>
          <tr>
            <th scope="col">Region</th>
            <th scope="col">Label</th>
            <th scope="col" className="num">Evidence</th>
            <th scope="col" className="num">Plants (op. / pipeline)</th>
            <th scope="col" className="num">Investment</th>
            {hasCapacity && <th scope="col" className="num">Capacity (op. / pipeline)</th>}
            <th scope="col">Specialised industries and signals</th>
            <th scope="col" className="num">Neighbouring plants</th>
            <th scope="col">AIZ tier</th>
          </tr>
        </thead>
        <tbody>
          {rows.map((r) => (
            <tr key={r.r}>
              <td>
                <button type="button" className="link text-left" onClick={() => onSelect(r.r)}>
                  {r.name}
                </button>
                {r.sourcesDiffer && <span className="ml-1 text-xs text-signal" title={r.sourcesDiffer}>*</span>}
              </td>
              <td style={{ color: LABEL_COLOR[r.label] }}>{r.label}</td>
              <td className="num">{r.score ?? '–'}</td>
              <td className="num">
                {r.plantsOp} / {r.plantsPipe}
              </td>
              <td className="num">{fmtCapex(r.capexOp + r.capexPipe)}</td>
              {hasCapacity && (
                <td className="num">
                  {fmtCap(r.capOp, unit)} / {fmtCap(r.capPipe, unit)}
                </td>
              )}
              <td className="max-w-md text-xs text-paper-dim">{[r.industries, r.signals].filter(Boolean).join('; ') || '–'}</td>
              <td className="num">{r.adjacent || '–'}</td>
              <td className="text-xs">{r.tier || '–'}</td>
            </tr>
          ))}
        </tbody>
      </table>
      <p className="mt-1 text-xs text-paper-mute">* the plant sources disagree here (hover for how); check before quoting.</p>
    </div>
  );
}

function RegionDrawer({ doc, r, onClose, onPick }: { doc: PlacesDoc; r: number; onClose: () => void; onPick: (t: number, s: number) => void }) {
  const items = useMemo(() => regionStages(doc, r), [doc, r]);
  const g = doc.regions;
  return (
    <aside className="fixed inset-y-0 right-0 z-40 w-full max-w-xl overflow-y-auto border-l border-ink-600 bg-ink-900 p-5 shadow-2xl" aria-label={`${g.name[r]}: evidence by step`}>
      <div className="mb-3 flex items-start justify-between gap-3">
        <div>
          <div className="eyebrow">REGION</div>
          <h2 className="text-xl font-medium text-paper">{g.name[r]}</h2>
          <p className="text-xs text-paper-mute">
            {g.settlement[r]} · population {g.population[r]?.toLocaleString() ?? '–'} · AIZ {g.shortlisted[r] ? 'shortlisted' : 'not shortlisted'}
            {g.tier[r] ? ` · ${g.tier[r]}` : ''}
          </p>
        </div>
        <button type="button" className="btn btn-ghost btn-sm" onClick={onClose}>
          Close
        </button>
      </div>
      {doc.techs.map((t, ti) => (
        <section key={t.id} className="mb-4">
          <h3 className="mb-1 text-sm font-medium text-paper">{t.name}</h3>
          <table className="data-table text-xs">
            <tbody>
              {items
                .filter((x) => x.t === ti)
                .map((x) => (
                  <tr key={x.s}>
                    <td>
                      <button type="button" className="link text-left" onClick={() => onPick(x.t, x.s)}>
                        {x.stage.osi_stage}
                      </button>
                      <div className="text-paper-mute">{x.stage.us_choice ?? 'Not assessed'}</div>
                    </td>
                    <td style={{ color: LABEL_COLOR[x.row.label] }}>{x.row.label}</td>
                    <td className="text-paper-dim">
                      {x.row.plantsOp + x.row.plantsPipe > 0 && (
                        <div>
                          {x.row.plantsOp} operating, {x.row.plantsPipe} pipeline ({fmtCapex(x.row.capexOp + x.row.capexPipe)}){x.row.layers ? `: ${x.row.layers}` : ''}
                        </div>
                      )}
                      {x.stage.capacity_unit && (x.row.capOp || x.row.capPipe) ? <div>Capacity {fmtCap(x.row.capOp, x.stage.capacity_unit)} operating, {fmtCap(x.row.capPipe, x.stage.capacity_unit)} pipeline</div> : null}
                      {x.row.industries && <div>{x.row.industries}</div>}
                      {x.row.signals && <div>{x.row.signals}</div>}
                      {x.row.adjacent > 0 && <div>{x.row.adjacent} neighbouring-stage plants</div>}
                      {x.row.sites ? <div>{x.row.sites} fitting industrial sites (largest {x.row.siteAcres?.toLocaleString()} ac)</div> : null}
                      {x.row.sourcesDiffer && <div className="text-signal">{x.row.sourcesDiffer}</div>}
                    </td>
                  </tr>
                ))}
            </tbody>
          </table>
        </section>
      ))}
      <p className="text-xs text-paper-mute">Labels describe place evidence; the US choice is the national strategy for the step.</p>
    </aside>
  );
}

function Footer({ credits, posture }: { credits: string[]; posture: { bundle?: string; commit?: string } }) {
  return (
    <footer className="mt-8 border-t border-ink-700 pt-4 text-xs text-paper-mute">
      <p className="mb-2">
        Screening grade. Method: the sub-national module&apos;s technology x stage fit (subnational/docs/sector_fit.md in the repository). Caveats: grid assembly has no plant data; extraction rests on USGS sources from 2003-2005; the battery-materials split is curated by company; the two plant sources sometimes place or date a plant differently (marked *). US choices from {posture.bundle ?? 'the posture bundle'}.
      </p>
      <ul className="list-disc pl-5">
        {credits.map((c) => (
          <li key={c}>{c}</li>
        ))}
      </ul>
    </footer>
  );
}
