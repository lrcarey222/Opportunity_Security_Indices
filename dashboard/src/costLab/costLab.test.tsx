// Cost evidence test page (/lab/cost-evidence): the shipped file keeps its contract, the words match the numbers, and
// the page never counts a figure after credits, or against a price, in a range.

import { afterEach, describe, expect, it } from 'vitest';
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { MemoryRouter } from 'react-router';
import { labRoute } from '../policyLab/routes.tsx';
import { SUPPLY_STAGES } from '../lib/stages.ts';
import { CostLab } from './CostLabView.tsx';
import { capacityText, gapText, rangeText, shownOnly, STATUS_LABEL, valueText, type CostBundle } from './data.ts';
import { DOMAIN, DOT_PX } from './GapStrip.tsx';

const b = JSON.parse(readFileSync(join(__dirname, '..', '..', 'public', 'data', 'cost-evidence', 'cost-evidence.json'), 'utf8')) as CostBundle;

afterEach(() => cleanup());

const at = (search = '') =>
  render(
    <MemoryRouter initialEntries={[`/lab/cost-evidence${search}`]}>
      <CostLab bundle={b} />
    </MemoryRouter>,
  );

describe('wording', () => {
  it('states gaps and ranges plainly', () => {
    expect(gapText(16.4)).toBe('16% more');
    expect(gapText(-7.4)).toBe('7% less');
    expect(gapText(-0.2)).toBe('about the same');
    expect(rangeText({ low: 16.4, high: 50 })).toBe('16% to 50% more');
    expect(rangeText({ low: -2.8, high: 5.6 })).toBe('3% less to 6% more');
    expect(rangeText({ low: -0.2, high: 14.1 })).toBe('0% to 14% more');
    expect(rangeText({ low: 13.4, high: 13.4 })).toBe('13% more');
    expect(rangeText({ low: null, high: null })).toBe('No figure');
    expect(valueText({ value: 12300, unit: 'USD/t' })).toBe('12,300 USD/t');
    expect(valueText({ value: 0.2616, unit: 'USD/W' })).toBe('0.262 USD/W');
    expect(valueText({ value: 141.1, unit: 'index' })).toBe('141 (China = 100)');
    expect(capacityText(0.51, 'TWh per year')).toBe('510 GWh a year');
    expect(capacityText(0.26, 'TW per year')).toBe('260 GW a year');
  });
});

describe('the shipped file', () => {
  it('ranges cover exactly the like-for-like figures', () => {
    expect(b.schema).toBe('osi-cost-evidence');
    for (const p of b.products) {
      expect(SUPPLY_STAGES).toContain(p.stage);
      expect(Array.isArray(p.hs6)).toBe(true);
      for (const g of b.groups) {
        const counted = p.rows.filter((r) => r.group === g.id && r.role === 'estimate');
        const r = p.readings[g.id];
        expect(r.n_estimates).toBe(counted.length);
        expect(Object.keys(STATUS_LABEL)).toContain(r.status);
        expect(counted.every((x) => x.basis === 'cost_vs_cost' && x.case === 'baseline')).toBe(true);
        if (!counted.length) expect(r.status).toBe('not_measured');
        else {
          const gaps = counted.map((x) => x.gap as number);
          expect([r.low, r.high]).toEqual([Math.min(...gaps), Math.max(...gaps)]);
          expect(Math.min(...gaps)).toBeGreaterThanOrEqual(DOMAIN[0]); // nothing is drawn off the scale
          expect(Math.max(...gaps)).toBeLessThanOrEqual(DOMAIN[1]);
        }
      }
    }
  });
  it('labels every row that is shown and not counted, and no other', () => {
    for (const r of b.products.flatMap((p) => p.rows)) {
      const counted = r.role === 'estimate' || r.role === 'china';
      expect(shownOnly(r) === null, r.id).toBe(counted || (r.role === 'home' && r.case === 'baseline' && r.basis === 'cost_vs_cost'));
    }
  });
  it('every row names a known source and says where the figure is', () => {
    const ids = new Set(b.sources.map((s) => s.id));
    for (const r of b.products.flatMap((p) => p.rows)) {
      expect(ids.has(r.source)).toBe(true);
      expect(r.locator.length).toBeGreaterThan(3);
    }
  });
});

describe('the page', () => {
  it('has a route in the lab', () => {
    expect(labRoute.children?.some((r) => r.path === 'cost-evidence')).toBe(true);
  });
  it('opens on the United States and battery cells, and says it changes no choice', () => {
    at();
    expect(screen.getByText('This page does not change any choice')).toBeTruthy();
    expect(screen.getByRole('heading', { name: 'Battery cells, United States' })).toBeTruthy();
    expect(screen.getByTestId('cost-reading').textContent).toBe('16% to 49% more');
    // after credits: listed on its own with its year, never inside the range
    expect(screen.getByTestId('cost-home').textContent).toMatch(/After tax credits, 2024: 4% less \(IEA 2026\)/);
    expect(screen.getByTestId('cost-home').textContent).toMatch(/After tax credits, 2025: 10% more \(IEA 2026\)/);
    // the newer IEA edition counts, the older one is only listed
    expect(screen.getByTestId('cost-others').textContent).toContain('Korea: 8% to 21% more');
    expect(screen.getByTestId('cost-others').textContent).not.toContain('India'); // only a figure that assumes Chinese parts
    expect(screen.getByTestId('cost-detail').textContent).toContain('85% of world capacity of battery cells of every type (2024). About 510 GWh a year sits elsewhere, applying that share to 2025 capacity.');
  });
  it('changes product and economy, and keeps both in the address', () => {
    at('?economy=EUR&product=polysilicon');
    expect(screen.getByRole('heading', { name: 'Polysilicon, Europe' })).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: /^Wafers/ }));
    expect(screen.getByRole('heading', { name: 'Wafers, Europe' })).toBeTruthy();
    fireEvent.change(screen.getByLabelText('Economy'), { target: { value: 'KOR' } });
    expect(screen.getByRole('heading', { name: 'Wafers, Korea' })).toBeTruthy();
    expect(screen.getByTestId('cost-detail').textContent).toContain('Not measured. No like-for-like figure was found for Korea.');
  });
  it('flags a disagreement and never gives one number for it', () => {
    at('?product=polysilicon');
    expect(screen.getByTestId('cost-reading').textContent).toBe('15% to 140% more');
    expect(screen.getByTestId('cost-detail').textContent).toMatch(/Sources disagree, from 3 sources\..*Do not quote a single figure/);
    expect(screen.getByTestId('cost-detail').textContent).toContain('This table holds no figure after support or improvements.');
  });
  it('leaves a module assembled from Chinese cells out of the whole-module range', () => {
    at('?product=module-chain');
    expect(screen.getByTestId('cost-reading').textContent).toBe('45% to 88% more');
    expect(screen.getByTestId('cost-table').textContent).toContain('14% moreNot counted, see note');
    expect(screen.getByTestId('cost-home').textContent).toContain('Cost here against the Chinese selling price, 2025: 133% more');
    expect(screen.getByTestId('cost-detail').textContent).not.toContain('sits elsewhere'); // no source gives whole-chain capacity
  });
  it("shows Roland Berger's European turbine beside the IEA's and does not count it", () => {
    at('?product=wind-turbine&economy=EUR');
    expect(screen.getByRole('heading', { name: 'Whole wind turbine, Europe' })).toBeTruthy();
    expect(screen.getByTestId('cost-reading').textContent).toBe('65% more');
    expect(screen.getByTestId('cost-detail').textContent).toContain('Large, from one source.');
    expect(screen.getByTestId('cost-detail').textContent).toContain('Read the 65% with care');
    expect(screen.getByTestId('cost-strips').textContent).toContain('65% more, one source, 3 more not counted');
    expect(screen.getByTestId('cost-matrix').textContent).toContain('Large, one source, 3 more not counted');
    expect(screen.getByTestId('cost-table').textContent).toContain('14% moreNot counted, see note');
    expect(screen.getByTestId('cost-others').textContent).toBe('Brazil: 31% more');
    // with parts from India, or from the older edition: listed, never in the range
    expect(screen.getByTestId('cost-table').textContent).toContain('15% moreNot counted, see note');
  });
  it("shows Roland Berger's module and both cells for Europe without counting them", () => {
    at('?product=module-chain&economy=EUR');
    expect(screen.getByTestId('cost-reading').textContent).toBe('57% to 110% more');
    expect(screen.getByTestId('cost-detail').textContent).toContain('Large, from 3 sources.');
    expect(screen.getByTestId('cost-table').textContent).toContain('34% moreNot counted, see note');
    cleanup();
    at('?product=battery-cells&economy=EUR');
    expect(screen.getByTestId('cost-reading').textContent).toBe('33% to 52% more');
    for (const cost of ['112 EUR/kWh', '90 EUR/kWh']) {   // nickel and LFP
      const row = within(screen.getByTestId('cost-table')).getAllByRole('row').find((r) => r.textContent?.includes(cost));
      expect(row?.textContent).toContain('Not counted, see note');
    }
  });
  it('says when figures were found and none of them counts', () => {
    at('?product=wind-turbine');
    expect(screen.queryByTestId('cost-reading')).toBeNull();
    expect(screen.getByTestId('cost-detail').textContent).toContain('Not measured. None of the figures found for the United States counts. They are in the table below, with the reason.');
    expect(within(screen.getByTestId('cost-strips')).getAllByText('Figures found, none counted').length).toBe(2); // whole turbines and towers
    expect(within(screen.getByTestId('cost-strips')).getAllByText('No published figure').length).toBe(2); // nacelles and blades
  });
  it('shows a tooltip for each dot by pointer and by keyboard', () => {
    at();
    const dot = within(screen.getByTestId('cost-strips')).getByRole('button', { name: /^Stanford, United States: 16% more than China, 92 USD\/kWh$/ });
    fireEvent.focus(dot);
    expect(within(screen.getByTestId('cost-strips')).getByText('16% more')).toBeTruthy();
    fireEvent.blur(dot);
    expect(within(screen.getByTestId('cost-strips')).queryByText('16% more')).toBeNull();
  });
  it('names every figure under a dot when dots overlap', () => {
    at('?product=pv-cell&economy=SEA');
    const strip = screen.getByTestId('cost-strips');
    const dots = within(strip).getAllByRole('button', { name: /^(NLR|IRENA), .*than China|^(NLR|IRENA), .*as China/ });
    const cell = dots.filter((d) => /39 USD\/kW|0\.04 USD\/W/.test(d.getAttribute('aria-label') ?? ''));
    expect(cell.length).toBe(2);
    Object.defineProperty(cell[0].parentElement as HTMLElement, 'clientWidth', { value: DOT_PX * 20, configurable: true });
    fireEvent.focus(cell[0]);
    expect(within(strip).getByText('NLR, ASEAN')).toBeTruthy();
    expect(within(strip).getByText('IRENA, Viet Nam')).toBeTruthy();
  });
  it('lists every economy, the missing products and every source', () => {
    at();
    expect(within(screen.getByTestId('cost-matrix')).getAllByRole('row').length).toBe(b.products.length + 1);
    expect(screen.getByTestId('cost-not-found').textContent).toContain('Large transformers');
    expect(within(screen.getByTestId('cost-sources')).getAllByRole('listitem').length).toBe(b.sources.length);
  });
});
