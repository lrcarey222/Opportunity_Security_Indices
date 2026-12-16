// "Where in the US" /countries/USA/places: the sub-national module's technology x stage fit
// (subnational/docs/sector_fit.md). Pick a technology and a supply-chain step: the header gives the US choice
// for that node (the posture bundle, the Explorer's terms), the map and the table rank the 1,366 AIZ candidate
// regions by place evidence (Established, Emerging, Ready, Partial, Site only, Weak) for that step, and a region
// opens a drawer that shows what makes its label for the step: the criteria the rule reads, the evidence score's
// components, the region's indicators and the national choice. URL state: ?tech=&stage=&region=&plants=1&lines=1
// &show=&sort=&dir=&bars=aiz. The table's bars are the step's evidence components or, with bars=aiz, the AIZ
// assessment's Fit and Readiness ratings. Lazy route chunk: the Country profile never loads it (its only link is the PlacesTeaser card).

import { useMemo, type ReactNode } from 'react';
import { Link, useParams, useSearchParams } from 'react-router';
import type { FeatureCollection } from 'geojson';
import { Loading, Notice, PageHead, Segmented, Switch } from '../components/ui.tsx';
import { Term } from '../components/Term.tsx';
import { useTitle } from '../shell/title.ts';
import { PAGE } from '../country/CountryLayout.tsx';
import { useAizDrivers, useDeployPlants, useHvLines, useSubnational } from './data.ts';
import type { PlaceStage, PlacesDoc, SubnationalManifest } from './contract.ts';
import { UsMap } from './UsMap.tsx';
import {
  COMPONENTS, DEFAULT_RULES, INDICATOR_GROUPS, LABEL_COLOR, RATING_WORD, LABEL_MEANING, criteria, fmtCap, fmtCapex, labelReason, plantsOf, regionStages, sortRows,
  stageLabels, stagePlants, stageRows, type PlaceRow, type SortKey,
} from './derive.ts';

const SHOW = { core: ['Established', 'Emerging', 'Ready'], partial: ['Established', 'Emerging', 'Ready', 'Partial'] } as const;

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
  return <Places doc={data.places} states={data.states} manifest={data.manifest} />;
}

function Places({ doc, states, manifest }: { doc: PlacesDoc; states: FeatureCollection; manifest: SubnationalManifest }) {
  const [sp, setSp] = useSearchParams();
  const ti = Math.max(0, doc.techs.findIndex((t) => t.id === sp.get('tech')));
  const tech = doc.techs[ti];
  const firstCovered = Math.max(0, tech.stages.findIndex((s) => s.covered));
  const siQ = tech.stages.findIndex((s) => s.id === sp.get('stage'));
  const asm = tech.stages.findIndex((s) => s.id === 'assembly');
  const si = siQ >= 0 ? siQ : asm >= 0 ? asm : firstCovered;
  const stage = tech.stages[si];
  const regionId = sp.get('region');
  const region = regionId ? doc.regions.id.indexOf(regionId) : -1;
  const showPlants = sp.get('plants') === '1';
  const showLines = sp.get('lines') === '1';
  const show = sp.get('show') === 'partial' ? 'partial' : 'core';
  const sortQ = (sp.get('sort') ?? 'rank') as SortKey;
  const desc = sp.get('dir') !== 'asc';
  const bars = sp.get('bars') === 'aiz' && doc.aiz ? 'aiz' : 'evidence';
  const set = (pairs: Record<string, string | null>) => {
    const n = new URLSearchParams(sp);
    for (const [k, v] of Object.entries(pairs)) {
      if (v === null) n.delete(k);
      else n.set(k, v);
    }
    setSp(n, { replace: true, preventScrollReset: true });
  };
  const isDeploy = stage.id === 'deployment';
  const deploy = useDeployPlants(manifest, showPlants && isDeploy);
  const hv = useHvLines(manifest, showLines);
  const rows = useMemo(() => stageRows(doc, ti, si), [doc, ti, si]);
  const plants = useMemo(() => (isDeploy ? (deploy ? plantsOf(deploy.plants, ti, si) : []) : stagePlants(doc, ti, si)), [doc, ti, si, isDeploy, deploy]);
  const hasCapacity = !!stage.capacity_unit;
  const shown = rows.filter((r) => (SHOW[show] as readonly string[]).includes(r.label));
  const table = useMemo(() => sortRows(shown, sortQ, desc, doc.aiz), [shown, sortQ, desc, doc.aiz]);
  const plantHint = isDeploy ? 'EIA-860M plants, sized by MW' : plants.length ? `${plants.length} plants` : 'No plant list for this step';
  return (
    <div className={PAGE}>
      <PageHead
        eyebrow="COUNTRIES · UNITED STATES · SUB-NATIONAL"
        title="Where in the US"
        lede={
          <>
            Which US regions already host each step of a supply chain, which have plants coming, and which could host one. The {doc.regions.id.length.toLocaleString()} regions are the AIZ Landscape Assessment&apos;s candidate geographies (metro areas split at state lines and non-metro economic areas). The labels describe <Term id="place_evidence" plain>place evidence</Term>, not a policy choice; the US choice for each step comes from the strategy. Click a region to see what makes its label.
          </>
        }
        wideLede
      />
      <div className="mb-4 flex flex-wrap items-end gap-4">
        <Segmented label="Technology" value={tech.id} options={doc.techs.map((t) => ({ value: t.id, label: t.name }))} onChange={(v) => set({ tech: v, stage: null, sort: null, dir: null })} />
        <Segmented label="Supply-chain step" value={stage.id} options={tech.stages.map((s) => ({ value: s.id, label: s.osi_stage, title: s.name }))} onChange={(v) => set({ stage: v, sort: null, dir: null })} />
        <Switch label="Show plants" checked={showPlants} onChange={(v) => set({ plants: v ? '1' : null })} disabled={!isDeploy && !plants.length && !showPlants} hint={plantHint} />
        <Switch label="High-voltage lines" checked={showLines} onChange={(v) => set({ lines: v ? '1' : null })} disabled={!manifest.files.hv_lines} hint=">= 230 kV, EIA Energy Atlas" />
      </div>
      <ChoiceHeader techName={tech.name} stage={stage} />
      {!stage.covered ? (
        <Notice kind="info" title="Not covered yet">
          {stage.note || 'There is no data source for this step yet.'}
        </Notice>
      ) : (
        <>
          <Legend labels={stageLabels(stage)} counts={stage.counts} />
          <div className="panel mb-6 p-2">
            <UsMap states={states} hvLines={hv} rows={rows} plants={plants} showPlants={showPlants} hasCapacity={hasCapacity} capacityUnit={stage.capacity_unit} selected={region >= 0 ? region : null} onSelect={(r) => set({ region: doc.regions.id[r] })} />
            <p className="px-2 pb-1 text-xs text-paper-mute">
              Bubbles: Established and Emerging regions, sized by {hasCapacity ? `capacity (${stage.capacity_unit}, planned at half weight)` : 'investment (pipeline at half weight)'}; rings: Ready; dots: Partial.
              {showPlants ? (isDeploy ? ' White circles: EIA-860M plants sized by MW (filled = operating).' : ' Diamonds: plants (filled = operating).') : ''}
              {showLines ? ' Lines: >= 230 kV (brighter and thicker for 345 and 500 kV and up).' : ''}
            </p>
          </div>
          <RankTable
            stage={stage}
            rows={table}
            hasCapacity={hasCapacity}
            show={show}
            bars={bars}
            aiz={doc.aiz}
            onBars={(v) => set({ bars: v === 'aiz' ? 'aiz' : null })}
            sort={sortQ}
            desc={desc}
            onShow={(v) => set({ show: v === 'core' ? null : v })}
            onSort={(k) => set({ sort: k === 'rank' ? null : k, dir: k === sortQ && desc ? 'asc' : null })}
            onSelect={(r) => set({ region: doc.regions.id[r] })}
          />
        </>
      )}
      <Footer credits={manifest.credits} posture={manifest.posture} />
      {region >= 0 && <RegionDrawer doc={doc} manifest={manifest} r={region} ti={ti} si={si} onClose={() => set({ region: null })} onPick={(t, s) => set({ tech: doc.techs[t].id, stage: doc.techs[t].stages[s].id, sort: null, dir: null })} />}
    </div>
  );
}

const pct = (v: number | null) => (v === null ? '–' : String(Math.round(v * 100)));

function ChoiceHeader({ techName, stage }: { techName: string; stage: PlaceStage }) {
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

function Legend({ labels, counts }: { labels: string[]; counts: Record<string, number | undefined> }) {
  return (
    <ul className="mb-3 flex flex-wrap gap-x-5 gap-y-1 text-sm" aria-label="Labels">
      {labels.map((l) => (
        <li key={l} className="flex items-center gap-2" title={LABEL_MEANING[l as keyof typeof LABEL_MEANING]}>
          <span aria-hidden className="inline-block h-3 w-3 rounded-full" style={{ background: l === 'Ready' ? 'transparent' : LABEL_COLOR[l as keyof typeof LABEL_COLOR], border: `2px solid ${LABEL_COLOR[l as keyof typeof LABEL_COLOR]}` }} />
          <span className="text-paper">{l}</span>
          <span className="text-paper-mute">{(counts[l] ?? 0).toLocaleString()}</span>
        </li>
      ))}
    </ul>
  );
}

/** A 0-100 bar (a component of the evidence score). */
function Bar({ v, label }: { v: number | null; label: string }) {
  if (v === null) return <span className="text-paper-mute">–</span>;
  return (
    <span className="inline-flex items-center gap-1.5" title={`${label}: ${v} (percentile within this step)`}>
      <span className="inline-block h-2 w-16 rounded-sm bg-ink-700" aria-hidden>
        <span className="block h-2 rounded-sm" style={{ width: `${Math.max(0, Math.min(100, v))}%`, background: v > 0 ? '#62a6c4' : 'transparent' }} />
      </span>
      <span className="w-6 text-right tabular-nums text-paper-dim">{v}</span>
    </span>
  );
}

function SortTh({ k, cur, desc, onSort, children, num }: { k: SortKey; cur: SortKey; desc: boolean; onSort: (k: SortKey) => void; children: ReactNode; num?: boolean }) {
  const active = k === cur;
  return (
    <th scope="col" className={num ? 'num' : undefined} aria-sort={active ? (desc ? 'descending' : 'ascending') : 'none'}>
      <button type="button" className="inline-flex items-center gap-1 hover:text-paper" onClick={() => onSort(k)}>
        {children}
        <span aria-hidden className="text-paper-mute">{active ? (desc ? '▾' : '▴') : ''}</span>
      </button>
    </th>
  );
}

function RatingBar({ v, label }: { v: number | null | undefined; label: string }) {
  if (v === null || v === undefined) return <span className="text-paper-mute">–</span>;
  const col = v >= 2 ? '#62c5ee' : v >= 1 ? '#1889b0' : '#4b5563';
  return (
    <span className="inline-flex items-center gap-0.5" title={`${label}: ${RATING_WORD[v] ?? v}`} aria-label={`${label}: ${RATING_WORD[v] ?? v}`}>
      {[0, 1, 2].map((i) => (
        <span key={i} className="inline-block h-2 w-3 rounded-sm" style={{ background: i <= v ? col : '#1f2937', outline: '1px solid #374151' }} />
      ))}
    </span>
  );
}

function RankTable({
  stage, rows, hasCapacity, show, bars, aiz, onBars, sort, desc, onShow, onSort, onSelect,
}: {
  stage: PlaceStage; rows: PlaceRow[]; hasCapacity: boolean; show: 'core' | 'partial'; bars: 'evidence' | 'aiz'; aiz: PlacesDoc['aiz'];
  onBars: (v: 'evidence' | 'aiz') => void; sort: SortKey; desc: boolean;
  onShow: (v: 'core' | 'partial') => void; onSort: (k: SortKey) => void; onSelect: (r: number) => void;
}) {
  const comps = bars === 'evidence' ? COMPONENTS.filter((c) => rows.some((r) => r.comps[c.key] !== null)) : [];
  const dims = bars === 'aiz' && aiz ? aiz.dims : [];
  return (
    <section className="mb-6" aria-label="Ranked regions">
      <div className="mb-2 flex flex-wrap items-end justify-between gap-3">
        <div>
          <h2 className="text-lg font-medium text-paper">Regions for {stage.osi_stage.toLowerCase()}, ranked</h2>
          <p className="text-xs text-paper-mute">
            Ordered by label, then the evidence score for this step; click a column to sort.{' '}
            {bars === 'evidence'
              ? "The bars are the score's components: each a percentile among all regions for this step."
              : 'The bars are the AIZ Landscape Assessment ratings of the region (Low, Moderate, High), the same for every step: five Fit and five Readiness dimensions.'}
          </p>
        </div>
        <div className="flex flex-wrap items-end gap-3">
          {aiz && <Segmented label="Bars" value={bars} options={[{ value: 'evidence', label: 'Step evidence' }, { value: 'aiz', label: 'AIZ ratings' }]} onChange={onBars} />}
          <Segmented label="Show" hideLabel value={show} options={[{ value: 'core', label: 'Established, Emerging, Ready' }, { value: 'partial', label: '+ Partial' }]} onChange={onShow} />
        </div>
      </div>
      {!rows.length ? (
        <p className="mb-6 text-sm text-paper-mute">No region has these labels for this step.</p>
      ) : (
        <div className="relative overflow-x-auto">
          <table className="data-table">
            <caption className="sr-only">Regions for this step, with the components of their evidence score</caption>
            <thead>
              <tr>
                <SortTh k="name" cur={sort} desc={desc} onSort={onSort}>Region</SortTh>
                <SortTh k="rank" cur={sort} desc={desc} onSort={onSort}>Label</SortTh>
                <SortTh k="score" cur={sort} desc={desc} onSort={onSort} num>Evidence</SortTh>
                {comps.map((c) => (
                  <SortTh key={c.key} k={c.key} cur={sort} desc={desc} onSort={onSort}>
                    {c.label}
                  </SortTh>
                ))}
                {dims.length > 0 && (
                  <>
                    <SortTh k="fit" cur={sort} desc={desc} onSort={onSort} num>Fit /10</SortTh>
                    <SortTh k="readiness" cur={sort} desc={desc} onSort={onSort} num>Readiness /10</SortTh>
                  </>
                )}
                {dims.map((d) => (
                  <SortTh key={d.id} k={`aiz:${d.id}`} cur={sort} desc={desc} onSort={onSort}>
                    <span title={d.name}>{d.short}</span>
                  </SortTh>
                ))}
                <SortTh k="plants" cur={sort} desc={desc} onSort={onSort} num>Plants (op. / planned)</SortTh>
                {hasCapacity ? (
                  <SortTh k="capacity" cur={sort} desc={desc} onSort={onSort} num>Capacity (op. / planned)</SortTh>
                ) : (
                  <SortTh k="investment" cur={sort} desc={desc} onSort={onSort} num>Investment</SortTh>
                )}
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
                  {comps.map((c) => (
                    <td key={c.key}>
                      <Bar v={r.comps[c.key]} label={c.label} />
                    </td>
                  ))}
                  {dims.length > 0 && aiz && (
                    <>
                      <td className="num">{aiz.fit_total[r.r] ?? '–'}</td>
                      <td className="num">{aiz.readiness_total[r.r] ?? '–'}</td>
                    </>
                  )}
                  {dims.map((d) => (
                    <td key={d.id}>
                      <RatingBar v={aiz?.points[d.id]?.[r.r]} label={d.name} />
                    </td>
                  ))}
                  <td className="num">
                    {r.plantsOp} / {r.plantsPipe}
                  </td>
                  <td className="num">{hasCapacity ? `${fmtCap(r.capOp, stage.capacity_unit)} / ${fmtCap(r.capPipe, stage.capacity_unit)}` : fmtCapex(r.capexOp + r.capexPipe)}</td>
                  <td className="text-xs">{r.tier || '–'}</td>
                </tr>
              ))}
            </tbody>
          </table>
          <p className="mt-1 text-xs text-paper-mute">* the plant sources disagree here (hover for how); check before quoting.</p>
        </div>
      )}
    </section>
  );
}

function Mark({ met }: { met: boolean | null }) {
  const [sym, col, word] = met === true ? ['✓', '#62c5ee', 'met'] : met === null ? ['◐', '#fbbf24', 'partly met'] : ['✗', '#6b7280', 'not met'];
  return (
    <span aria-label={word} className="inline-block w-4 text-center font-medium" style={{ color: col }}>
      {sym}
    </span>
  );
}

function RegionDrawer({ doc, manifest, r, ti, si, onClose, onPick }: { doc: PlacesDoc; manifest: SubnationalManifest; r: number; ti: number; si: number; onClose: () => void; onPick: (t: number, s: number) => void }) {
  const drivers = useAizDrivers(manifest, !!doc.aiz);
  const items = useMemo(() => regionStages(doc, r), [doc, r]);
  const g = doc.regions;
  const rules = doc.rules ?? DEFAULT_RULES;
  const tech = doc.techs[ti];
  const stage = tech.stages[si];
  const cur = items.find((x) => x.t === ti && x.s === si);
  const row = cur?.row;
  return (
    <aside className="fixed inset-y-0 right-0 z-40 w-full max-w-xl overflow-y-auto border-l border-ink-600 bg-ink-900 p-5 shadow-2xl" aria-label={`${g.name[r]}: evidence for ${tech.name} ${stage.osi_stage}`}>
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

      {row && (
        <section className="panel mb-4 px-4 py-3" aria-label="Why this label">
          <div className="eyebrow mb-1">
            {tech.name} · {stage.osi_stage}
          </div>
          <div className="text-lg">
            <span style={{ color: LABEL_COLOR[row.label] }}>{row.label}</span>
            {row.score !== null && <span className="ml-2 text-sm text-paper-mute">evidence {row.score} / 100</span>}
          </div>
          <p className="mt-1 text-sm text-paper-dim">{labelReason(stage, row)}</p>
          {stage.covered && (
            <ul className="mt-3 space-y-2 text-sm">
              {criteria(stage, row, rules).map((c) => (
                <li key={c.key} className="flex gap-2">
                  <Mark met={c.met} />
                  <div>
                    <div className="text-paper">{c.name}</div>
                    <div className="text-xs text-paper-dim">{c.detail}</div>
                  </div>
                </li>
              ))}
            </ul>
          )}
          {row.sourcesDiffer && <p className="mt-2 text-xs text-signal">Plant sources disagree: {row.sourcesDiffer}.</p>}

          {row.naics.length > 0 && (
            <div className="mt-4">
              <div className="label mb-1">Workforce: the step&apos;s industries (QCEW)</div>
              <table className="data-table text-xs">
                <thead>
                  <tr>
                    <th scope="col">NAICS</th>
                    <th scope="col">Specialisation (LQ)</th>
                    <th scope="col" className="num">Jobs</th>
                  </tr>
                </thead>
                <tbody>
                  {row.naics.map((n) => {
                    const ok = (n.lq ?? 0) >= rules.naics_lq_min && (n.jobs ?? 0) >= rules.naics_min_emp;
                    return (
                      <tr key={n.code}>
                        <td>{n.code}</td>
                        <td>
                          <LqBar lq={n.lq} bar={rules.naics_lq_min} ok={ok} />
                        </td>
                        <td className="num">{n.jobs === null ? 'suppressed' : n.jobs.toLocaleString()}</td>
                      </tr>
                    );
                  })}
                </tbody>
              </table>
              <p className="mt-1 text-xs text-paper-mute">
                Counts when LQ &gt;= {rules.naics_lq_min} with {rules.naics_min_emp.toLocaleString()}+ jobs (the tick on each bar is {rules.naics_lq_min}).
              </p>
            </div>
          )}

          <div className="mt-4">
            <div className="label mb-1">Evidence score components (percentile among regions for this step)</div>
            <ul className="space-y-1 text-xs">
              {COMPONENTS.filter((c) => row.comps[c.key] !== null).map((c) => (
                <li key={c.key} className="flex items-center justify-between gap-3">
                  <span className="text-paper-dim">{c.label}</span>
                  <Bar v={row.comps[c.key]} label={c.label} />
                </li>
              ))}
            </ul>
          </div>
        </section>
      )}

      <section className="panel mb-4 px-4 py-3" aria-label="US choice">
        <div className="eyebrow mb-1">US choice (national, the same for every region)</div>
        <div className="text-paper">
          {tech.name} · {stage.osi_stage}: <span className="font-medium">{stage.us_choice ?? 'Not assessed'}</span>
        </div>
        {stage.choice_means && <p className="text-xs text-paper-dim">{stage.choice_means}.</p>}
        <ul className="mt-2 space-y-1 text-xs">
          {[
            ['Need', stage.us_need],
            ['Prize', stage.us_prize],
            ['Position', stage.us_position],
          ].map(([k, v]) => (
            <li key={k as string} className="flex items-center justify-between gap-3">
              <span className="text-paper-dim">{k as string}</span>
              <Bar v={v === null ? null : Math.round((v as number) * 100)} label={k as string} />
            </li>
          ))}
        </ul>
        <p className="mt-2 text-xs text-paper-mute">The choice comes from the national strategy (need, prize and position); the label above says how well this region could host the step.</p>
      </section>

      {doc.aiz && (
        <section className="panel mb-4 px-4 py-3" aria-label="AIZ assessment">
          <div className="eyebrow mb-1">AIZ Landscape Assessment (the region, all technologies)</div>
          <p className="text-sm text-paper">
            {g.tier[r] || 'Not shortlisted'} · Fit {doc.aiz.overall_fit[r] || '–'} ({doc.aiz.fit_total[r] ?? '–'}/10) · Readiness {doc.aiz.overall_readiness[r] || '–'} ({doc.aiz.readiness_total[r] ?? '–'}/10)
          </p>
          {(doc.aiz.archetype[r] || doc.aiz.binding[r]) && (
            <p className="text-xs text-paper-mute">
              {doc.aiz.archetype[r]}
              {doc.aiz.binding[r] ? ` · binding constraint: ${doc.aiz.binding[r]}` : ''}
            </p>
          )}
          {['Fit', 'Readiness'].map((grp) => (
            <div key={grp} className="mt-2">
              <div className="label">{grp}</div>
              <ul className="space-y-1.5 text-xs">
                {doc.aiz!.dims
                  .filter((d) => d.group === grp)
                  .map((d) => (
                    <li key={d.id}>
                      <div className="flex items-center justify-between gap-3">
                        <span className="text-paper-dim">{d.name}</span>
                        <span className="flex items-center gap-2">
                          <RatingBar v={doc.aiz!.points[d.id]?.[r]} label={d.name} />
                          <span className="w-16 text-paper">{RATING_WORD[doc.aiz!.points[d.id]?.[r] ?? -1] ?? '–'}</span>
                        </span>
                      </div>
                      {drivers?.drivers[d.id]?.[r] && (
                        <div className="text-paper-mute">
                          {drivers.drivers[d.id][r]}
                          {drivers.confidence[d.id]?.[r] ? ` (confidence ${drivers.confidence[d.id][r].toLowerCase()})` : ''}
                        </div>
                      )}
                    </li>
                  ))}
              </ul>
            </div>
          ))}
          <p className="mt-2 text-xs text-paper-mute">Screening-grade ratings from public data (the AIZ national pilot). They describe the region as a whole; the step&apos;s label above is specific to {tech.name.toLowerCase()} {stage.osi_stage.toLowerCase()}.</p>
        </section>
      )}

      {g.ind && (
        <section className="mb-4" aria-label="Region indicators">
          <h3 className="mb-1 text-sm font-medium text-paper">Region indicators</h3>
          {INDICATOR_GROUPS.map((grp) => {
            const its = grp.items.filter((it) => g.ind?.[it.key]?.[r] !== null && g.ind?.[it.key]?.[r] !== undefined);
            if (!its.length) return null;
            return (
              <div key={grp.title} className="mb-2">
                <div className="label">{grp.title}</div>
                <dl className="grid grid-cols-[1fr_auto] gap-x-4 text-xs">
                  {its.map((it) => (
                    <div key={it.key} className="contents">
                      <dt className="text-paper-dim">{it.label}</dt>
                      <dd className="text-right tabular-nums text-paper">{it.fmt(g.ind![it.key][r] as number)}</dd>
                    </div>
                  ))}
                </dl>
              </div>
            );
          })}
        </section>
      )}

      <section aria-label="Every step">
        <h3 className="mb-1 text-sm font-medium text-paper">Every step in this region</h3>
        {doc.techs.map((t, tj) => (
          <div key={t.id} className="mb-2">
            <div className="label">{t.name}</div>
            <div className="flex flex-wrap gap-1.5">
              {items
                .filter((x) => x.t === tj)
                .map((x) => (
                  <button
                    key={x.s}
                    type="button"
                    className={`rounded border px-2 py-0.5 text-xs ${x.t === ti && x.s === si ? 'border-paper' : 'border-ink-600'}`}
                    title={`${x.stage.osi_stage}: ${x.row.label} (US choice: ${x.stage.us_choice ?? 'Not assessed'})`}
                    onClick={() => onPick(x.t, x.s)}
                  >
                    <span className="text-paper-dim">{x.stage.osi_stage}</span> <span style={{ color: LABEL_COLOR[x.row.label] }}>{x.row.label}</span>
                  </button>
                ))}
            </div>
          </div>
        ))}
      </section>
    </aside>
  );
}

function LqBar({ lq, bar, ok }: { lq: number | null; bar: number; ok: boolean }) {
  if (lq === null) return <span className="text-paper-mute">–</span>;
  const max = 5;
  const w = (Math.min(lq, max) / max) * 100;
  return (
    <span className="inline-flex items-center gap-2">
      <span className="relative inline-block h-2 w-24 rounded-sm bg-ink-700" aria-hidden>
        <span className="block h-2 rounded-sm" style={{ width: `${w}%`, background: ok ? '#62c5ee' : '#6b7280' }} />
        <span className="absolute top-[-2px] h-3 w-px bg-paper" style={{ left: `${(bar / max) * 100}%` }} />
      </span>
      <span className="tabular-nums text-paper-dim">{lq.toFixed(2)}</span>
    </span>
  );
}

function Footer({ credits, posture }: { credits: string[]; posture: { bundle?: string; commit?: string } }) {
  return (
    <footer className="mt-8 border-t border-ink-700 pt-4 text-xs text-paper-mute">
      <p className="mb-2">
        Screening grade. Method: the sub-national module&apos;s technology x stage fit (subnational/docs/sector_fit.md in the repository). Caveats: grid assembly and deployment have no plant data; extraction rests on USGS sources from 2003-2005; the battery-materials split is curated by company; the two battery plant sources sometimes place or date a plant differently (marked *). US choices from {posture.bundle ?? 'the posture bundle'}.
      </p>
      <ul className="list-disc pl-5">
        {credits.map((c) => (
          <li key={c}>{c}</li>
        ))}
      </ul>
    </footer>
  );
}
