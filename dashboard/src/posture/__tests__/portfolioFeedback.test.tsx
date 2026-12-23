// The drawer's "What it would take to build this here" (BuildHereSection.tsx, portfolioFeedback.ts): the shipped file
// passes the check and names cells and layers the Explorer knows; the section shows for US batteries only, collapsed,
// with the marked layer's steps first; and with no file, or a bad one, the drawer is exactly the drawer without it.

import { existsSync, readFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { AVOID_RE } from '../../content/vocabulary.ts';
import { cellSlug, type SupplyStage } from '../../lib/stages.ts';
import { BUILD_HERE_NOTE, BUILD_HERE_TITLE } from '../BuildHereSection.tsx';
import { DRAWER_QUESTIONS, PostureNodeDrawer } from '../CellDrawer.tsx';
import { checkPostureManifest, decodeCore } from '../contract.ts';
import { checkFeedback, clearFeedbackCache, FEEDBACK_SCHEMA, layerFirst, type FeedbackStep } from '../portfolioFeedback.ts';
import { setPostureStore } from '../store.ts';
import { fixtureStore } from './fixture.ts';

const DATA = resolve(process.cwd(), 'public/data');
const readJson = (...f: string[]): unknown => JSON.parse(readFileSync(join(DATA, ...f), 'utf8'));
const FILE = 'portfolio-feedback/usa-batteries.json';

const step = (over: Partial<FeedbackStep>): FeedbackStep => ({
  id: 'A', label: 'Lithium chemicals', cell: 'batteries-refining', layer: 'li-chemicals', unit: '$/t', market_price: 15000, full_cost: 16500, gap_share: 0.1,
  after_support: 'keeps running', after_support_with_learning: 'keeps running', chance_running: 0.98, tool: 'Capital grant', tool_cost_usd_m: 205, tool_legal: 'needs new money', last_signing_year: null, kept_in_cutoff: 0.694, kept_in_cutoff_low: 0.694, kept_in_cutoff_once: 0.694, ...over,
});
const STEPS = [
  step({}),
  step({ id: 'B', label: 'LFP cathode material', layer: 'bess-cathode', market_price: 8000, full_cost: 11900, gap_share: 0.491, after_support: 'stops', chance_running: 0.21, tool: 'Price contract alone', tool_cost_usd_m: 1434, tool_legal: 'existing power, reach unsettled', last_signing_year: 2029, kept_in_cutoff: 0.351, kept_in_cutoff_low: 0.144, kept_in_cutoff_once: 0.012 }),
  step({ id: 'C', label: 'Anode graphite', layer: 'bess-anode', after_support: 'stops', after_support_with_learning: 'stops', tool: null, tool_cost_usd_m: null, tool_legal: null, kept_in_cutoff: null, kept_in_cutoff_low: null, kept_in_cutoff_once: null }),
  step({ id: 'D', label: 'Nickel-based cells', cell: 'batteries-assembly', layer: 'bess-cells', unit: '$/kWh', market_price: 90, full_cost: 81.6, gap_share: -0.093, after_support: 'stands alone', after_support_with_learning: 'stands alone', tool_legal: 'legal basis not shown' }),
];
const doc = (over: Record<string, unknown> = {}) => ({ schema: FEEDBACK_SCHEMA, release_id: 'fb-test', status: 'descriptive_unreviewed', iso3: 'USA', technology: 'Batteries', steps: STEPS, ...over });

const fetchMock = vi.fn<(url: string) => Promise<Response>>();
const FEEDBACK_RE = /data\/portfolio-feedback\//;
// The drawer also asks for other documents (the change layer's "since" panel); only the feedback file is served here,
// and only requests for it are counted.
const serve = (body: string, status = 200) =>
  fetchMock.mockImplementation(async (url) => (FEEDBACK_RE.test(String(url)) ? new Response(body, { status }) : new Response('', { status: 404 })));
const feedbackCalls = () => fetchMock.mock.calls.filter(([url]) => FEEDBACK_RE.test(String(url)));
beforeEach(() => {
  clearFeedbackCache();
  fetchMock.mockReset();
  vi.stubGlobal('fetch', fetchMock);
  setPostureStore(fixtureStore({ economies: { AAA: { iso3: 'USA', name: 'United States' } } }));
});
afterEach(() => {
  cleanup();
  setPostureStore(null);
  vi.unstubAllGlobals();
});

async function drawer(selected: string, iso3 = 'USA', layer: string | null = null): Promise<HTMLElement> {
  render(
    <MemoryRouter>
      <PostureNodeDrawer iso3={iso3} selected={selected} layer={layer} onClose={() => undefined} />
    </MemoryRouter>,
  );
  const d = await screen.findByTestId('cell-drawer');
  // the detail document is in: nothing is still loading in the five answers
  await waitFor(() => expect(within(d).queryByText(/Loading the details/)).toBeNull());
  return d;
}
/** Long enough for the answer to be read and drawn, so that an absent section is a decision, not a delay. */
const settle = () => new Promise((r) => setTimeout(r, 20));
const rows = (li: HTMLElement) => [...li.querySelectorAll('dd')].map((x) => x.textContent);

describe('the feedback document', () => {
  it('refuses another schema, another status and a malformed step', () => {
    expect(checkFeedback(doc()).steps).toHaveLength(4);
    expect(() => checkFeedback(doc({ schema: 'neis-pam-feedback-explorer/0.1.0' }))).toThrow(/0\.2\.0/);
    expect(() => checkFeedback(doc({ status: 'reviewed' }))).toThrow(/status/);
    expect(() => checkFeedback(doc({ steps: undefined }))).toThrow(/steps/);
    expect(() => checkFeedback(doc({ steps: [{ ...STEPS[0], full_cost: '16500' }] }))).toThrow(/full_cost/);
    expect(() => checkFeedback(doc({ steps: [{ ...STEPS[0], kept_in_cutoff: undefined }] }))).toThrow(/kept_in_cutoff/);
    expect(() => checkFeedback(null)).toThrow();
  });

  it('lists the marked layer first and otherwise keeps the order of the chain', () => {
    expect(layerFirst(STEPS, 'bess-anode').map((s) => s.id)).toEqual(['C', 'A', 'B', 'D']);
    expect(layerFirst(STEPS, null).map((s) => s.id)).toEqual(['A', 'B', 'C', 'D']);
    expect(layerFirst(STEPS, 'bess-comms').map((s) => s.id)).toEqual(['A', 'B', 'C', 'D']);
  });

  it.skipIf(!existsSync(join(DATA, FILE)) || !existsSync(join(DATA, 'posture/manifest.json')))('the shipped file passes, and its cells and layers are the Explorer\'s', () => {
    const d = checkFeedback(readJson(FILE));
    const core = decodeCore(readJson('posture', checkPostureManifest(readJson('posture', 'manifest.json')).core));
    const layers = new Set(Object.values(core.meta.yf_nodes).map((n) => `${cellSlug(n.tech, n.stage as SupplyStage)}|${n.layer}`));
    expect(d.iso3).toBe('USA');
    expect(d.steps.length).toBeGreaterThan(0);
    for (const s of d.steps) expect(layers.has(`${s.cell}|${s.layer}`), `${s.cell}|${s.layer}`).toBe(true);
  });
});

describe('the drawer section', () => {
  it('US batteries: one collapsed section after the five questions, with the four findings of each part', async () => {
    serve(JSON.stringify(doc()));
    const d = await drawer('Batteries|Refining');
    const sec = await within(d).findByTestId('drawer-build-here');
    expect(String(feedbackCalls()[0][0])).toMatch(/data\/portfolio-feedback\/usa-batteries\.json$/);
    expect(d.lastElementChild).toBe(sec);
    expect(within(d).getAllByTestId('drawer-question')).toHaveLength(DRAWER_QUESTIONS.length);
    expect(sec.querySelector('details')?.open).toBe(false);
    expect(sec.querySelector('summary')?.textContent).toContain(BUILD_HERE_TITLE);
    expect(within(sec).getByTestId('build-here-note').textContent).toBe(BUILD_HERE_NOTE);
    const [a, b, c, ...rest] = within(sec).getAllByTestId('build-here-step');
    expect(rest).toEqual([]);
    expect(rows(a)).toEqual([
      '10% above the market price before tariffs$16,500 against $15,000 a tonne',
      'Yes, on measured cost declines alone98% chance that the price covers its running cost',
      "Capital grant$205m new federal cost a plant, on top of the 45X tax credit in today's law, in 2027 dollars. Legal reading: needs new money.",
      'At most 69%',
    ]);
    expect(b.querySelector('h5')?.textContent).toBe('Lithium iron phosphate (LFP) cathode material');
    expect(rows(b)).toEqual([
      '49% above the market price before tariffs$11,900 against $8,000 a tonne',
      'No, on measured cost declines alone21% chance that the price covers its running cost. Yes, if costs fall as the Portfolio Allocation Model assumes',
      "Price contract alone$1.4bn new federal cost a plant, on top of the 45X tax credit in today's law, in 2027 dollars. Legal reading: a power exists, but it is unsettled whether it covers plants that sell mostly to commercial buyers. Can be signed until 2029 under today's law and money.",
      'At most 35%14% if little allied graphite proves usable. 1% if allied precursor already used in allied cathode is not counted again',
    ]);
    expect(rows(c).slice(1)).toEqual(['No, on measured cost declines alone98% chance that the price covers its running cost', 'None of the tools tested is strong enough', 'not assessed']);
    expect(sec.textContent).not.toMatch(AVOID_RE);
  });

  it('the marked layer comes first; another cell shows its own parts from the same request', async () => {
    serve(JSON.stringify(doc()));
    const d = await drawer('Batteries|Refining', 'USA', 'bess-cathode');
    await within(d).findByTestId('drawer-build-here');
    expect(within(d).getAllByTestId('build-here-step').map((x) => x.dataset.step)).toEqual(['B', 'A', 'C']);
    cleanup();
    const e = await drawer('Batteries|Assembly');
    const li = await within(e).findByTestId('build-here-step');
    expect(rows(li).slice(0, 2)).toEqual(['9% below the market price before tariffs$81.6 against $90 per kWh', 'Yes, and the next plant needs no support, on measured cost declines alone98% chance that the price covers its running cost']);
    expect(li.textContent).toContain('no legal basis shown in the sources read');
    expect(feedbackCalls()).toHaveLength(1);
  });

  it('a plant whose running cost is barely below the price is not a plain yes', async () => {
    serve(JSON.stringify(doc({ steps: [{ ...STEPS[0], chance_running: 0.49 }] })));
    const d = await drawer('Batteries|Refining');
    const li = await within(d).findByTestId('build-here-step');
    expect(rows(li)[1]).toBe('Only just, on measured cost declines alone49% chance that the price covers its running cost');
  });

  it('no request and no section for another economy or technology; no section for a US battery cell without findings', async () => {
    serve(JSON.stringify(doc()));
    expect(within(await drawer('Batteries|Refining', 'BBB')).queryByTestId('drawer-build-here')).toBeNull();
    cleanup();
    expect(within(await drawer('Solar|Refining')).queryByTestId('drawer-build-here')).toBeNull();
    expect(feedbackCalls()).toHaveLength(0);
    cleanup();
    const d = await drawer('Batteries|Deployment');
    await waitFor(() => expect(feedbackCalls()).toHaveLength(1));
    await settle();
    expect(within(d).queryByTestId('drawer-build-here')).toBeNull();
  });

  it.each([
    ['missing', '', 404],
    ['a page instead of JSON (a host that answers every path)', '<!doctype html><title>x</title>', 200],
    ['another schema', JSON.stringify(doc({ schema: 'x' })), 200],
    ['a malformed step', JSON.stringify(doc({ steps: [{ id: 'A', cell: 'batteries-refining' }] })), 200],
    ['another economy', JSON.stringify(doc({ iso3: 'CAN' })), 200],
  ])('a file that is %s leaves the drawer as it was', async (_what, body, status) => {
    serve(body, status);
    const d = await drawer('Batteries|Refining');
    await waitFor(() => expect(feedbackCalls()).toHaveLength(1));
    await settle();
    expect(within(d).queryByTestId('drawer-build-here')).toBeNull();
    expect(d.textContent).not.toMatch(/could not be loaded/);
    expect(d.lastElementChild?.getAttribute('data-question')).toBe('policy');
  });
});
