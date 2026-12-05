// Policy strength in the Country and Sector policy sections: the slices written by scripts/46 keep their contract, the
// gap reading classes by the files' thresholds, and the two cards render from the real files (fetch reads them from disk).

import { afterEach, beforeAll, describe, expect, it, vi } from 'vitest';
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import { existsSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { MemoryRouter } from 'react-router';
import CountryPolicyStrength from './CountryPolicyStrength.tsx';
import SectorPolicyStrength from './SectorPolicyStrength.tsx';
import { gapReading, gapText, type CountrySlice, type StrengthCell } from './data.ts';

const dir = join(__dirname, '..', '..', 'public', 'data', 'policy-strength', 'explorer');
const indexFile = join(dir, 'index.json');
const index = existsSync(indexFile) ? (JSON.parse(readFileSync(indexFile, 'utf8')) as { countries: Record<string, string>; techs: Record<string, string> }) : null;

beforeAll(() => {
  vi.stubGlobal('fetch', async (url: string) => {
    const f = join(dir, String(url).split('/explorer/')[1] ?? '');
    return existsSync(f) ? new Response(readFileSync(f, 'utf8'), { status: 200 }) : new Response('', { status: 404 });
  });
});
afterEach(() => cleanup());

const classes = {
  thresholds: { beyond_excess_min: 20, little_required_max: 25, large_gap_min: 30, partial_gap_min: 10 },
  order: [], labels: {},
} as unknown as CountrySlice['classes'];
const cell = (s: number | null, req: number | null, n = 2): StrengthCell =>
  ({ s, i: s, n, req: { choice: req, need: req, competitiveness: req, aib_role: req } }) as unknown as StrengthCell;

describe('gapReading', () => {
  it('reads measured policy against what a goal asks for', () => {
    expect(gapReading(cell(20, 70), 'choice', 'strength', classes).cls).toBe('large_gap');
    expect(gapReading(cell(55, 70), 'choice', 'strength', classes).cls).toBe('partial_gap');
    expect(gapReading(cell(66, 70), 'choice', 'strength', classes).cls).toBe('on_track');
    expect(gapReading(cell(70, 45), 'choice', 'strength', classes).cls).toBe('beyond_goal');
    expect(gapReading(cell(3, 15), 'choice', 'strength', classes).cls).toBe('little_required');
    expect(gapReading(cell(40, null), 'choice', 'strength', classes).cls).toBe('not_assessed');
    expect(gapReading(cell(null, 70, 0), 'choice', 'strength', classes)).toMatchObject({ measured: 0, gap: 70 }); // no record = no policy
    expect(gapText(gapReading(cell(69.6, 70), 'choice', 'strength', classes))).toBe('0');
    expect(gapText(gapReading(cell(20, 70), 'choice', 'strength', classes))).toBe('−50');
  });
});

describe.skipIf(!index)('policy-strength slices', () => {
  it('cover every G20 economy with 66 steps and every technology with one row per economy and stage', () => {
    const ix = index as NonNullable<typeof index>;
    expect(Object.keys(ix.countries).length).toBeGreaterThanOrEqual(19);
    for (const f of Object.values(ix.countries)) {
      const d = JSON.parse(readFileSync(join(dir, f), 'utf8')) as CountrySlice;
      expect(d.schema).toBe('osi-policy-strength-explorer');
      expect(d.cells).toHaveLength(66);
      for (const c of d.cells) {
        expect(Array.isArray(c.roles)).toBe(true);
        expect(Array.isArray(c.top)).toBe(true);
        if (c.stage === 'Deployment' || c.stage === 'Recovery') expect(c.req.competitiveness).toBeNull();
      }
    }
    for (const f of Object.values(ix.techs)) {
      const d = JSON.parse(readFileSync(join(dir, f), 'utf8')) as { rows: unknown[]; countries: unknown[] };
      expect(d.rows).toHaveLength(d.countries.length * 6);
    }
  });

  it('the Country card shows the step grid, the shortfalls and a step read against every goal', async () => {
    render(
      <MemoryRouter>
        <CountryPolicyStrength iso3="JPN" name="Japan" />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByTestId('strength-grid')).toBeTruthy());
    expect(screen.getAllByRole('button', { pressed: false }).length).toBeGreaterThan(30);
    expect(screen.getByTestId('detail-goals').textContent).toContain('Choice');
  });

  it('the Country card says when an economy is not covered', async () => {
    render(
      <MemoryRouter>
        <CountryPolicyStrength iso3="NOR" name="Norway" />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByTestId('strength-not-covered').textContent).toContain('Norway'));
  });

  it('the Sector card ranks every covered economy for a technology and stage, and narrows to one on a country page', async () => {
    const { unmount } = render(
      <MemoryRouter>
        <SectorPolicyStrength tech="Solar" stage="Assembly" highlightIso="IND" />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByTestId('sector-strength')).toBeTruthy());
    expect(screen.getByTestId('sector-strength').textContent).toContain('United States');
    expect(screen.getByTestId('strength-detail').textContent).toContain('India');
    unmount();
    render(
      <MemoryRouter>
        <SectorPolicyStrength tech="Solar" stage="Assembly" scopeIso="CHN" />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByTestId('sector-strength-one').textContent).toContain('China'));
  });
});
