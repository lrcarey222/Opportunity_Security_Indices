// Home (IA refactor 2026-10-16; before it spec_sector.md 2.1, spec_country.md A2.3; the NEIS copy refresh
// 2026-10-30): the Explorer's strategic question ("Where should countries build, partner and rely on allies?",
// content/vocabulary.ts MODULE_QUESTION.home) and four entry points (usability pass, 2026-11-25: a Sector, a
// Country, partnership opportunities and a compact; before it three, the third the Allied Industrial Base), each
// card one question and one line on what to do there, so no reader needs the term "Allied Industrial Base" to
// start; the Allied Industrial Base in one line with a link to its overview; the strategic questions; then
// (demoted below them, 2026-11-23) a quick way straight to a sector, a mineral or a country, one quiet line to the
// Sector Advanced explorer and one to How to use the Explorer. Every sentence another page also says
// comes from the shared vocabulary.
// It renders with no data request before idle and never touches the engine:
//   * on idle (1.5 s fallback; skipped under Save-Data) it fetches data/sector/manifest.json (the
//     question facts and the coverage glyph), prefetches sector-meta, and loads the Country manifest
//     and layout chunk (so the Country landing is instant and the country picker fills; never a fact
//     sheet);
//   * pointer-enter, focus or touch on the Country card prefetches the Country chunk and manifest; on
//     the partnership and compact cards, the Allied Industrial Base chunk and manifest (never the compacts document).
// A failed prefetch is silent: the questions show without facts, the glyph is omitted and the country
// picker is replaced by a link to all countries.

import { lazy, Suspense, useEffect, useId, useState } from 'react';
import { Link, useNavigate } from 'react-router';
import { CountrySelect, type CountryOption } from '../components/CountrySelect.tsx';
import { Select } from '../components/ui.tsx';
import { HOME_QUESTIONS, questionFact, type Question } from '../content/questions.ts';
import { AIB_EXPLAINER_SHORT, FRAMING, MODULE_QUESTION, PRODUCT_EYEBROW } from '../content/vocabulary.ts';
import {
  HEADLINE_TECH_SLUGS, MINERAL_SLUGS, TECH_LABELS, TECH_SLUGS,
  type MineralSlug, type SectorManifest, type TechSlug,
} from '../sector/contract.ts';
import { STAGE_LABEL, SUPPLY_STAGE_SLUGS, supplyStageOfSlug, type SupplyStage, type SupplyStageSlug } from '../lib/stages.ts';
import type { Verb } from '../posture/contract.ts';
import { NOT_ASSESSED_BORDER, NOT_ASSESSED_HATCH, VERB_COLOR, VERB_OUTLINE } from '../posture/grammar.ts';
import { moduleInfo, SECTOR_DEFAULT_CELL } from './modules.ts';
import { onIdle, prefetchAib, prefetchCountry, saveData } from './prefetch.ts';
import { loadSectorManifest, peekSectorManifest, prefetchSectorChunk } from './sectorManifest.ts';
import { useTitle } from './title.ts';
import { HomeChanges } from '../changes/HomeChanges.tsx';

/** Display names of the mineral pages (the data's dims.items labels are the authority on those pages). */
export const MINERAL_LABELS: Readonly<Record<MineralSlug, string>> = {
  lithium: 'Lithium',
  cobalt: 'Cobalt',
  nickel: 'Nickel',
  graphite: 'Graphite',
  copper: 'Copper',
  manganese: 'Manganese',
  'rare-earths': 'Rare earths',
  zinc: 'Zinc',
  pgms: 'Platinum-group metals',
  silver: 'Silver',
  silicon: 'Silicon',
  chromium: 'Chromium',
  molybdenum: 'Molybdenum',
};

/** The stages of a technology that have a Sector page (the dictionary's cells): every headline technology
 *  has all six; Semiconductors, outside the headline set, has its three trade baskets. */
const STAGE_PAGES: Partial<Record<TechSlug, readonly SupplyStageSlug[]>> = { semiconductors: ['refining', 'components', 'assembly'] };
const stagePagesOf = (t: TechSlug): readonly SupplyStageSlug[] => STAGE_PAGES[t] ?? SUPPLY_STAGE_SLUGS;

/** The label of a stage slug ("refining" -> "Refining"). */
const stageLabelOfSlug = (s: SupplyStageSlug): string => STAGE_LABEL[supplyStageOfSlug(s) as SupplyStage];

/** The economies of the Country manifest for the picker (lazy: the Country store and its options
 *  helper are not part of Home's chunk). Rejects when the manifest cannot be read. */
async function loadCountryOptions(): Promise<CountryOption[]> {
  const [{ countryStore }, { countryOptions }] = await Promise.all([import('../country/data/store.ts'), import('../country/derive/model.ts')]);
  return countryOptions(await countryStore().manifest());
}

/** The country picker's options, loaded on idle: undefined until then, null on failure. */
function useIdleCountryOptions(): CountryOption[] | null | undefined {
  const [opts, setOpts] = useState<CountryOption[] | null | undefined>(undefined);
  useEffect(() => {
    if (saveData()) {
      setOpts(null);
      return;
    }
    let live = true;
    const cancel = onIdle(() => {
      loadCountryOptions().then(
        (o) => live && setOpts(o),
        () => live && setOpts(null),
      );
    });
    return () => {
      live = false;
      cancel();
    };
  }, []);
  return opts;
}

/** The idle prefetch of the Sector manifest (and meta). Null until it arrives; null on failure. */
function useIdleSectorManifest(): SectorManifest | null {
  const [m, setM] = useState<SectorManifest | null>(() => peekSectorManifest());
  useEffect(() => {
    if (m || saveData()) return;
    let live = true;
    const cancel = onIdle(() => {
      prefetchCountry();
      loadSectorManifest().then(
        (man) => {
          if (live) setM(man);
          prefetchSectorChunk(man, 'sector-meta').catch(() => undefined);
        },
        () => undefined,
      );
    });
    return () => {
      live = false;
      cancel();
    };
  }, [m]);
  return m;
}

// ---- module cards ------------------------------------------------------------------------------

/** 11 x 6 squares, a technology per row and the six stages in chain order across: filled where the cell
 *  has a country-level measure (manifest.coverage_glyph), drawn empty where it has none. */
export function CoverageGlyph({ glyph }: { glyph: SectorManifest['coverage_glyph'] }) {
  const has = new Set(glyph.filter((g) => g.country_data).map((g) => `${g.tech}|${g.stage}`));
  return (
    <div className="inline-grid grid-cols-6 gap-[3px]" aria-hidden="true" data-testid="coverage-glyph">
      {HEADLINE_TECH_SLUGS.map((t) =>
        SUPPLY_STAGE_SLUGS.map((s) => (
          <span key={`${t}-${s}`} className={`block h-2 w-2 border border-ink-500 ${has.has(`${t}|${s}`) ? 'bg-ink-500' : ''}`} />
        )),
      )}
    </div>
  );
}

/** One cell of the strategy-map glyph: its choice, or N (not assessed). */
type GlyphCell = Verb | 'N';

/** Three technology rows x the six stages of a made-up country (decorative): the Country Strategy Map in
 *  miniature (design section 5; colour alone since 2026-10-30): each cell one choice colour (grammar
 *  VERB_COLOR), a hatched node not assessed, and the Deployment & Use column (the Deploy priority) set apart
 *  as on the map. */
export const STRATEGY_GLYPH: readonly (readonly GlyphCell[])[] = [
  ['partner', 'secure', 'catch_up', 'preserve', 'deploy_high', 'watch'],
  ['watch', 'partner', 'preserve', 'secure', 'deploy_medium', 'N'],
  ['watch', 'watch', 'catch_up', 'watch', 'deploy_low', 'watch'],
];

function StrategyMapGlyph() {
  return (
    <span className="inline-flex flex-col gap-[3px]" aria-hidden="true" data-testid="strategy-map-glyph">
      {STRATEGY_GLYPH.map((row, r) => (
        <span key={r} className="flex gap-[3px]">
          {row.map((v, s) => (
            <span
              key={s}
              data-verb={v === 'N' ? 'not_assessed' : v}
              className={`block h-3.5 w-3.5 rounded-[2px] ${s === 4 ? 'ml-[3px] mr-[3px]' : ''}`}
              style={
                v === 'N'
                  ? { background: NOT_ASSESSED_HATCH, border: NOT_ASSESSED_BORDER }
                  : { background: VERB_COLOR[v], border: v === 'watch' || v === 'deploy_low' ? `1px solid ${VERB_OUTLINE.watch}` : undefined }
              }
            />
          ))}
        </span>
      ))}
    </span>
  );
}

/** A static glyph of a compact's coverage steps (decorative): the shock, existing relationships, the
 *  trade compact and the trade + investment response, each restoring more of the lost supply. */
function CoverageStepsGlyph() {
  const steps = [0.35, 0.55, 0.8, 0.92];
  return (
    <svg viewBox="0 0 64 28" className="h-7 w-16" aria-hidden="true" data-testid="compacts-glyph">
      <rect x="0" y="1" width="64" height="1" fill="#4b5563" />
      {steps.map((v, i) => (
        <rect key={i} x={i * 16 + 2} y={28 - 26 * v} width="12" height={26 * v} fill={i === 0 ? '#6b7280' : '#1889b0'} />
      ))}
    </svg>
  );
}

type EntryId = 'sector' | 'country' | 'partnership' | 'compact';

interface CardSpec {
  id: EntryId;
  /** a short tag above the title */
  tag: string;
  title: string;
  /** the question the card answers (one line) */
  question: string;
  /** what to do there (one line) */
  action: string;
  /** a line beside the glyph (the Sector card counts its cells instead; empty: no glyph) */
  glyphNote: string;
  links: { to: string; label: string }[];
  /** the call to action, to the entry's landing page */
  button: string;
  /** the landing page */
  home: string;
}

const SECTOR_CARD: CardSpec = {
  id: 'sector',
  tag: moduleInfo('sector').tag,
  title: 'Explore a Sector',
  question: MODULE_QUESTION.sector,
  action: 'Pick a technology, scan its whole supply chain, then open a step to see who is strongest.',
  glyphNote: '',
  links: [
    { to: '/sector/solar/assembly', label: 'Solar — Assembly' },
    { to: '/sector/minerals/lithium', label: 'Who mines and refines lithium?' },
    { to: '/sector/concentration', label: 'Where are the chokepoints?' },
  ],
  button: 'Explore sectors',
  home: moduleInfo('sector').home,
};

const COUNTRY_CARD: CardSpec = {
  id: 'country',
  tag: moduleInfo('country').tag,
  title: 'Explore a Country',
  question: MODULE_QUESTION.country,
  action: 'Pick a country to see its recommended choice at each supply-chain step, and why.',
  glyphNote: 'A six-stage strategy map: what to secure, preserve, catch up in, partner for, push deployment of or leave open.',
  links: [
    { to: '/countries/JPN', label: 'Japan' },
    { to: '/countries/DEU', label: 'Germany' },
    { to: '/countries/USA', label: 'United States' },
  ],
  button: 'Explore countries',
  home: moduleInfo('country').home,
};

// The partnership and compact cards (usability pass, 2026-11-25): two plain entries into the Allied Industrial Base
// analysis, so a reader does not need the term to start; the term stays in the line under the cards.
const PARTNERSHIP_CARD: CardSpec = {
  id: 'partnership',
  tag: 'WHO SHOULD WORK WITH WHOM',
  title: 'Explore Partnership Opportunities',
  question: MODULE_QUESTION.partnerships,
  action: 'Pick a country and a partner to see where their capabilities fit and what working together would solve.',
  glyphNote: '',
  links: [
    { to: '/aib/roles', label: 'What should each country contribute?' },
    { to: '/aib/agreements', label: 'Which agreements already link two countries?' },
  ],
  button: 'Explore partnerships',
  home: '/aib/partnerships',
};

const COMPACT_CARD: CardSpec = {
  id: 'compact',
  tag: 'JOINT ACTION ON A BOTTLENECK',
  title: 'Explore a Compact',
  question: 'Which bottlenecks need a few countries to act together?',
  action: 'Pick a bottleneck to see who contributes what, and what gap remains.',
  glyphNote: 'Supply kept by today’s partners, then coordinated trade, then new capacity',
  links: [{ to: '/aib', label: 'Where does coordination change the outcome?' }],
  button: 'Explore compacts',
  home: '/compacts',
};

/** The four entry points (usability pass, 2026-11-25): a Sector, a Country, a partnership, a compact. */
export const MODULE_CARDS: readonly CardSpec[] = [SECTOR_CARD, COUNTRY_CARD, PARTNERSHIP_CARD, COMPACT_CARD];

function cardPrefetch(id: EntryId) {
  if (id === 'country') return { onPointerEnter: prefetchCountry, onFocus: prefetchCountry, onTouchStart: prefetchCountry };
  if (id === 'partnership' || id === 'compact') return { onPointerEnter: prefetchAib, onFocus: prefetchAib, onTouchStart: prefetchAib };
  return {};
}

function CardGlyph({ spec, manifest }: { spec: CardSpec; manifest: SectorManifest | null }) {
  if (spec.id === 'sector') {
    if (!manifest) return null;
    const nCells = manifest.coverage_glyph.filter((g) => g.country_data).length;
    return (
      <div className="mt-5 flex min-h-11 items-center gap-4">
        <CoverageGlyph glyph={manifest.coverage_glyph} />
        <span className="text-xs text-paper-mute">
          Country-level data for {nCells} of {manifest.coverage_glyph.length} technology-and-stage combinations
        </span>
      </div>
    );
  }
  if (!spec.glyphNote) return null;
  return (
    <div className="mt-5 flex min-h-11 items-center gap-4">
      {spec.id === 'country' ? <StrategyMapGlyph /> : <CoverageStepsGlyph />}
      <span className="text-xs text-paper-mute">{spec.glyphNote}</span>
    </div>
  );
}

function ModuleCard({ spec, manifest }: { spec: CardSpec; manifest: SectorManifest | null }) {
  const id = useId();
  const prefetch = cardPrefetch(spec.id);
  return (
    <article className="card flex flex-col p-6" aria-labelledby={`${id}-t`} data-entry={spec.id} {...prefetch}>
      {/* the tag sits above the title so the cards' questions line up */}
      <div className="flex flex-col items-start gap-3">
        <span className="tag uppercase tracking-wider">{spec.tag}</span>
        <h2 id={`${id}-t`} className="text-2xl font-medium text-paper">
          {spec.title}
        </h2>
      </div>
      <p className="mt-3 text-base text-paper">{spec.question}</p>
      <p className="mt-2 text-sm leading-relaxed text-paper-dim">{spec.action}</p>
      <CardGlyph spec={spec} manifest={manifest} />
      <ul className="mt-5 space-y-2 text-sm">
        {spec.links.map((l) => (
          <li key={l.to}>
            <Link className="link" to={l.to}>
              {l.label}
            </Link>
          </li>
        ))}
      </ul>
      <div className="mt-auto pt-6">
        {/* a long label wraps inside its card at narrow widths (.btn is nowrap) */}
        <Link className="btn btn-primary" to={spec.home} style={{ whiteSpace: 'normal', maxWidth: '100%', textAlign: 'center' }}>
          {spec.button}
        </Link>
      </div>
    </article>
  );
}

// ---- questions ---------------------------------------------------------------------------------

export function QuestionCard({ q, manifest }: { q: Question; manifest: SectorManifest | null }) {
  const id = useId();
  const fact = questionFact(q, manifest?.headlines);
  return (
    <Link to={fact?.href ?? q.href} className="card block h-full p-5" aria-labelledby={`${id}-q`} aria-describedby={fact ? `${id}-f` : undefined}>
      <h3 id={`${id}-q`} className="text-lg font-medium text-paper">
        {q.question}
      </h3>
      {/* the fact line keeps its height until the manifest arrives, so nothing shifts */}
      <p id={`${id}-f`} className="mt-2 min-h-[2.75rem] text-sm text-paper-dim">
        {fact && (
          <>
            {fact.text}
            <span className="mt-0.5 block text-xs text-paper-mute">
              {fact.source}, {fact.year}
            </span>
          </>
        )}
      </p>
    </Link>
  );
}

// ---- jump to a sector --------------------------------------------------------------------------

/** The jump to a sector profile: a technology, then one of the six stages (a select: six options do not fit
 *  a segmented control at phone width). Stages without a page for the technology are listed, disabled;
 *  picking such a technology moves the stage to its first page. Default: Batteries — Refining (E6). */
function JumpPicker() {
  const navigate = useNavigate();
  const [tech, setTech] = useState<TechSlug>(SECTOR_DEFAULT_CELL.tech);
  const [stage, setStage] = useState<SupplyStageSlug>(SECTOR_DEFAULT_CELL.stage);
  const [mineral, setMineral] = useState<MineralSlug>('lithium');
  const pages = stagePagesOf(tech);
  const at = pages.includes(stage) ? stage : pages[0];
  const techOptions = TECH_SLUGS.map((t) => ({ value: t, label: TECH_LABELS[t], group: (HEADLINE_TECH_SLUGS as readonly string[]).includes(t) ? 'Headline technologies' : 'Non-headline' }));
  return (
    <div className="flex flex-wrap items-end gap-x-5 gap-y-4">
      <form
        className="flex flex-wrap items-end gap-x-4 gap-y-3"
        aria-label="Jump to a sector"
        onSubmit={(e) => {
          e.preventDefault();
          navigate(`/sector/${tech}/${at}`);
        }}
      >
        <Select
          label="Technology"
          value={tech}
          options={techOptions}
          onChange={(v) => {
            const t = v as TechSlug;
            setTech(t);
            const p = stagePagesOf(t);
            if (!p.includes(stage)) setStage(p[0]);
          }}
        />
        <Select
          label="Stage"
          value={at}
          className="min-w-[9rem]"
          options={SUPPLY_STAGE_SLUGS.map((s) => {
            const has = pages.includes(s);
            return { value: s, label: has ? stageLabelOfSlug(s) : `${stageLabelOfSlug(s)} (no ${TECH_LABELS[tech]} page)`, disabled: !has };
          })}
          onChange={(v) => setStage(v as SupplyStageSlug)}
        />
        <button type="submit" className="btn btn-ghost btn-sm" aria-label={`Go to ${TECH_LABELS[tech]} ${stageLabelOfSlug(at)}`}>
          Go
        </button>
      </form>
      <form
        className="flex flex-wrap items-end gap-x-4 gap-y-3"
        aria-label="Jump to a mineral"
        onSubmit={(e) => {
          e.preventDefault();
          navigate(`/sector/minerals/${mineral}`);
        }}
      >
        <span className="pb-2 text-sm text-paper-mute">or a mineral</span>
        <Select label="Mineral" value={mineral} options={MINERAL_SLUGS.map((m) => ({ value: m, label: MINERAL_LABELS[m] }))} onChange={(v) => setMineral(v as MineralSlug)} />
        <button type="submit" className="btn btn-ghost btn-sm" aria-label={`Go to ${MINERAL_LABELS[mineral]}`}>
          Go
        </button>
      </form>
    </div>
  );
}

// ---- jump to a country -------------------------------------------------------------------------

function CountryJump({ options }: { options: CountryOption[] | null | undefined }) {
  const navigate = useNavigate();
  const [pick, setPick] = useState('');
  if (options === null) {
    return (
      <p className="pb-2 text-sm">
        <Link className="link" to="/countries">
          All countries
        </Link>
      </p>
    );
  }
  const name = options?.find((o) => o.iso3c === pick)?.country;
  return (
    <form
      className="flex flex-wrap items-end gap-x-4 gap-y-3"
      aria-label="Jump to a country"
      onSubmit={(e) => {
        e.preventDefault();
        if (pick) navigate(`/countries/${pick}`);
      }}
    >
      <CountrySelect label="Country" value={pick} options={options ?? []} onChange={setPick} className="w-64 max-w-full" />
      <button type="submit" className="btn btn-ghost btn-sm" disabled={!pick} aria-label={name ? `Go to ${name}` : 'Go to the country'}>
        Go
      </button>
    </form>
  );
}

// ---- page --------------------------------------------------------------------------------------

// Chart of the Day (2026-11-17): today's chart under the entry points. Like the other prefetches it waits for idle
// (and never loads under Save-Data), so Home makes no request before idle; its own lazy chunk keeps Observable Plot
// out of Home's first load; nothing shows when no chart is published.
const ChartOfDayStrip = lazy(() => import('../chartOfDay/HomeStrip.tsx'));

export default function Home() {
  const [showChart, setShowChart] = useState(false);
  useEffect(() => (saveData() ? undefined : onIdle(() => setShowChart(true))), []);
  useTitle('');
  const manifest = useIdleSectorManifest();
  const countries = useIdleCountryOptions();
  return (
    <div className="mx-auto w-full max-w-7xl px-4 py-10 sm:px-6 lg:px-8">
      <header className="mb-10">
        <div className="eyebrow mb-3">{PRODUCT_EYEBROW}</div>
        <h1 className="rule-neis text-3xl font-medium text-paper sm:text-[2.25rem] sm:leading-tight">{MODULE_QUESTION.home}</h1>
        <p className="mt-3 max-w-3xl text-[0.9375rem] leading-relaxed text-paper-dim">
          From minerals to deployment: where dependence creates risk, where countries have a real industrial opportunity, and where trusted partners can
          build together. {FRAMING.noCountryMakesEverything}
        </p>
      </header>

      <section aria-label="Start here" className="grid gap-6 sm:grid-cols-2 xl:grid-cols-4">
        {MODULE_CARDS.map((c) => (
          <ModuleCard key={c.id} spec={c} manifest={manifest} />
        ))}
      </section>

      <p className="mt-6 max-w-3xl border-l-2 border-signal pl-4 text-sm leading-relaxed text-paper-dim" data-testid="aib-one-line">
        <span className="text-paper">The Allied Industrial Base in one line:</span> {AIB_EXPLAINER_SHORT} Partnerships and compacts apply it to specific
        countries and bottlenecks.{' '}
        <Link className="link" to="/aib">
          Allied Industrial Base overview &rarr;
        </Link>
      </p>

      {showChart && (
        <Suspense fallback={null}>
          <ChartOfDayStrip />
        </Suspense>
      )}

      <section aria-labelledby="home-questions" className="mt-12">
        <h2 id="home-questions" className="rule-neis-sm mb-5 text-xl font-medium text-paper">
          Or start with a strategic question
        </h2>
        <ul className="grid gap-4 sm:grid-cols-2 lg:grid-cols-3">
          {HOME_QUESTIONS.map((q) => (
            <li key={q.id}>
              <QuestionCard q={q} manifest={manifest} />
            </li>
          ))}
        </ul>
      </section>

      <section aria-labelledby="home-jump" className="mt-12">
        <h2 id="home-jump" className="rule-neis-sm mb-5 text-xl font-medium text-paper">
          Or go straight to a sector, a mineral or a country
        </h2>
        <div className="flex flex-wrap items-end gap-x-8 gap-y-5 border-b hairline pb-5">
          <JumpPicker />
          <CountryJump options={countries} />
        </div>
      </section>

      {/* change layer: which recommendations changed recently (lazy; nothing without change history) */}
      <HomeChanges />

      <p className="mt-6 text-sm text-paper-mute" data-testid="advanced-explorer-line">
        Want to inspect the underlying data?{' '}
        <Link className="link" to="/sector/explore">
          Advanced explorer &rarr;
        </Link>
      </p>
      <p className="mt-2 text-sm text-paper-mute" data-testid="how-to-use-line">
        First time here?{' '}
        <Link className="link" to="/how-to-use">
          How to use the Explorer &rarr;
        </Link>
      </p>

      <p className="mt-12 text-sm text-paper-mute">
        New to the terms? The{' '}
        <Link className="link" to="/glossary">
          glossary
        </Link>{' '}
        defines the strategic choices, the Allied Industrial Base concepts and the data measures in plain words;{' '}
        <Link className="link" to="/about">
          About
        </Link>{' '}
        explains how the Explorer moves from evidence to a choice, and where the data come from.
      </p>
    </div>
  );
}
