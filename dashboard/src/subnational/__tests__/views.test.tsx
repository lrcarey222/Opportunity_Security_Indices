// The "Where in the US" page on the synthetic sub-national bundle: the US choice header, the legend counts,
// the ranked table (Established, Emerging, Ready only), the region drawer, a step that is not covered, the
// technology switch, a non-US country, and a build without the data.

import { afterEach, beforeAll, describe, expect, it } from 'vitest';
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { createMemoryRouter, RouterProvider } from 'react-router';
import PlacesView from '../PlacesView.tsx';
import { setSubnationalSource, SubnationalLoadError } from '../data.ts';
import { syntheticSource } from './fixture.ts';

const T = { timeout: 30_000 };

beforeAll(() => {
  Object.defineProperty(HTMLElement.prototype, 'clientWidth', { configurable: true, get: () => 900 });
  window.scrollTo = (() => undefined) as typeof window.scrollTo;
});

afterEach(() => {
  cleanup();
  setSubnationalSource(null);
});

function open(url: string) {
  const router = createMemoryRouter([{ path: '/countries/:iso3/places', element: <PlacesView /> }, { path: '*', element: <div>elsewhere</div> }], { initialEntries: [url] });
  render(<RouterProvider router={router} />);
  return router;
}

describe('Where in the US', () => {
  it('shows the US choice, the legend and the ranked regions for a step', async () => {
    setSubnationalSource(syntheticSource());
    open('/countries/USA/places?tech=batteries&stage=assembly');
    const head = await screen.findByLabelText('US choice for this step', {}, T);
    expect(within(head).getByText('Preserve')).toBeTruthy();
    expect(within(head).getByText(/Batteries · Assembly/)).toBeTruthy();
    const legend = screen.getByLabelText('Labels');
    expect(within(legend).getByText('Established')).toBeTruthy();
    const table = screen.getByRole('table');
    const rows = within(table).getAllByRole('row');
    expect(rows).toHaveLength(3); // header + Established + Ready (Weak is not listed)
    expect(within(rows[1]).getByText('Nashville, TN')).toBeTruthy();
    expect(within(rows[1]).getByText('48 GWh / –')).toBeTruthy();
    expect(screen.getByText('Synthetic credit line.')).toBeTruthy();
  });

  it('opens a region drawer that explains its label for the step and jumps to another step', async () => {
    setSubnationalSource(syntheticSource());
    const router = open('/countries/USA/places?tech=batteries&stage=assembly');
    fireEvent.click(await screen.findByRole('button', { name: 'Savannah, GA' }, T));
    const drawer = screen.getByLabelText('Savannah, GA: evidence for Batteries Assembly');
    const why = within(drawer).getByLabelText('Why this label');
    expect(within(why).getByText('Ready')).toBeTruthy();
    expect(within(why).getByText('Industrial site')).toBeTruthy();
    expect(within(why).getByText('Neighbouring-stage plants')).toBeTruthy();
    expect(within(drawer).getByLabelText('US choice')).toBeTruthy();
    expect(router.state.location.search).toContain('region=GA-M42340');
    fireEvent.click(within(drawer).getByTitle(/^Assembly: Emerging/));
    expect(router.state.location.search).toContain('tech=solar');
  });

  it('switches the table bars to the AIZ ratings and shows them in the drawer', async () => {
    setSubnationalSource(syntheticSource());
    const router = open('/countries/USA/places?tech=batteries&stage=assembly');
    fireEvent.click(await screen.findByRole('radio', { name: 'AIZ ratings' }, T));
    expect(router.state.location.search).toContain('bars=aiz');
    const table = screen.getByRole('table');
    expect(within(table).getByText('Fit /10')).toBeTruthy();
    expect(within(table).getAllByLabelText(/Industrial Competitiveness & Growth Potential: High/).length).toBe(1);
    fireEvent.click(within(table).getByRole('button', { name: 'Savannah, GA' }));
    const sec = await screen.findByLabelText('AIZ assessment', {}, T);
    expect(within(sec).getByText(/Readiness High \(7\/10\)/)).toBeTruthy();
    expect(await within(sec).findByText(/strengths: port \(p80\)/, {}, T)).toBeTruthy();
  });

  it('sorts the table by a column', async () => {
    setSubnationalSource(syntheticSource());
    const router = open('/countries/USA/places?tech=batteries&stage=assembly');
    fireEvent.click(await screen.findByRole('button', { name: /^Region/ }, T));
    expect(router.state.location.search).toContain('sort=name');
  });

  it('shows the Deployment plants by MW and the high-voltage lines when switched on', async () => {
    setSubnationalSource(syntheticSource());
    const { container } = render(<div />);
    void container;
    open('/countries/USA/places?tech=batteries&stage=deployment&plants=1&lines=1');
    const head = await screen.findByLabelText('US choice for this step', {}, T);
    expect(within(head).getByText('Medium deployment priority')).toBeTruthy();
    await screen.findByLabelText('Transmission lines >= 230 kV', {}, T);
    const plants = await screen.findByLabelText('Plants', {}, T);
    expect(plants.querySelectorAll('circle')).toHaveLength(2);
    expect(screen.getAllByText('250 MW / 100 MW').length).toBeGreaterThan(0);
  });

  it('says when a step is not covered and switches technology', async () => {
    setSubnationalSource(syntheticSource());
    open('/countries/USA/places?tech=batteries&stage=extraction');
    expect(await screen.findByText('Not covered yet', {}, T)).toBeTruthy();
    expect(screen.getByText('No mine data in the fixture.')).toBeTruthy();
    fireEvent.click(screen.getByRole('radio', { name: 'Solar' }));
    expect(await screen.findByText('Watch', {}, T)).toBeTruthy();
  });

  it('covers the United States only and handles a build without the data', async () => {
    open('/countries/DEU/places');
    expect(screen.getByText('Only the United States for now')).toBeTruthy();
    cleanup();
    setSubnationalSource({ manifest: () => Promise.reject(new SubnationalLoadError('NO_DATA', 'No sub-national data.')), json: () => Promise.reject(new Error('no')) });
    open('/countries/USA/places');
    expect(await screen.findByText('The sub-national data is not in this build', {}, T)).toBeTruthy();
  });
});
