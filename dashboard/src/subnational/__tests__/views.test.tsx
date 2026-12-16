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

  it('opens a region drawer with its evidence at every step and jumps to a step', async () => {
    setSubnationalSource(syntheticSource());
    const router = open('/countries/USA/places?tech=batteries&stage=assembly');
    fireEvent.click(await screen.findByRole('button', { name: 'Savannah, GA' }, T));
    const drawer = screen.getByLabelText('Savannah, GA: evidence by step');
    expect(within(drawer).getByText('Ready')).toBeTruthy();
    expect(within(drawer).getByText('Emerging')).toBeTruthy();
    expect(router.state.location.search).toContain('region=GA-M42340');
    fireEvent.click(within(drawer).getAllByRole('button', { name: 'Assembly' })[1]);
    expect(router.state.location.search).toContain('tech=solar');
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
