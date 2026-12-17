// Policy-module sandbox (/lab/policy-module): the bundle written by scripts/46 keeps its contract, assess() classes
// gaps by the bundle's thresholds, and the country, sector and goal views render from it.

import { afterEach, describe, expect, it } from 'vitest';
import { cleanup, render, screen } from '@testing-library/react';
import { existsSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { MemoryRouter } from 'react-router';
import { PolicyModule } from './PolicyModuleView.tsx';
import { CellPanel } from './parts.tsx';
import { assess, moduleCellKey, type ModuleCell, type PolicyModuleBundle } from './data.ts';

const file = join(__dirname, '..', '..', 'public', 'data', 'policy-module', 'policy-module.json');
const bundle = existsSync(file) ? (JSON.parse(readFileSync(file, 'utf8')) as PolicyModuleBundle) : null;

afterEach(() => cleanup());

const at = (search: string) =>
  render(
    <MemoryRouter initialEntries={[`/lab/policy-module${search}`]}>
      <PolicyModule bundle={bundle as PolicyModuleBundle} />
    </MemoryRouter>,
  );

const classes = {
  thresholds: { beyond_excess_min: 20, little_required_max: 25, large_gap_min: 30, partial_gap_min: 10 },
  order: [], labels: {},
} as unknown as PolicyModuleBundle['classes'];
const cell = (strength: number | null, required: number | null, n = 3): ModuleCell =>
  ({ strength, intensity: strength, n_records: n, required: { need: required, choice: required, competitiveness: required, aib_role: required } }) as unknown as ModuleCell;

describe('assess', () => {
  it('classes the gap between measured policy and the goal', () => {
    expect(assess(cell(20, 70), 'choice', 'strength', { classes }).cls).toBe('large_gap');
    expect(assess(cell(50, 70), 'choice', 'strength', { classes }).cls).toBe('partial_gap');
    expect(assess(cell(65, 70), 'choice', 'strength', { classes }).cls).toBe('on_track');
    expect(assess(cell(80, 45), 'choice', 'strength', { classes }).cls).toBe('beyond_goal');
    expect(assess(cell(5, 15), 'choice', 'strength', { classes }).cls).toBe('little_required');
    expect(assess(cell(40, null), 'choice', 'strength', { classes }).cls).toBe('not_assessed');
    expect(assess(cell(null, 70, 0), 'choice', 'strength', { classes })).toMatchObject({ measured: 0, gap: 70, cls: 'large_gap' }); // no records = no policy
    expect(assess(cell(20, 70), 'choice', 'strength', { classes }).gap).toBe(50);
  });
});

describe.skipIf(!bundle)('policy module bundle contract', () => {
  const b = bundle as PolicyModuleBundle;
  it('holds every country x technology x stage once, with the four lenses', () => {
    expect(b.schema).toBe('osi-policy-module');
    expect(b.lenses.map((l) => l.id).sort()).toEqual(['aib_role', 'choice', 'competitiveness', 'need']);
    expect(b.cells.length).toBe(b.countries.length * b.techs.length * b.stages.length);
    expect(new Set(b.cells.map(moduleCellKey)).size).toBe(b.cells.length);
    for (const c of b.cells) {
      expect(Array.isArray(c.roles)).toBe(true);
      expect(Array.isArray(c.top)).toBe(true);
      if (c.stage === 'Deployment' || c.stage === 'Recovery') expect(c.required.competitiveness).toBeNull();
    }
  });
});

describe.skipIf(!bundle)('policy module views', () => {
  const b = bundle as PolicyModuleBundle;
  it('shows a country across technologies and stages, and a picked cell against every goal', () => {
    const c = b.cells.find((x) => x.iso3 === 'USA' && x.tech === 'Batteries' && x.stage === 'Assembly') ?? b.cells[0];
    at(`?view=country&iso=${c.iso3}&cell=${encodeURIComponent(moduleCellKey(c))}`);
    expect(screen.getByTestId('module-notice').textContent).toMatch(/not authoritative/);
    expect(screen.getByTestId('country-matrix')).toBeTruthy();
    expect(screen.getByTestId('lens-table').textContent).toContain('Country choice');
    expect(screen.getByTestId('panel-method-link')).toBeTruthy();
  });
  it('shows one technology across every country', () => {
    at('?view=sector&tech=Solar&stage=all');
    const m = screen.getByTestId('sector-matrix');
    for (const ct of b.countries) expect(m.textContent).toContain(ct.label);
  });
  it('steps through to the goals for a cell', () => {
    const c = b.cells.find((x) => x.iso3 === 'CHN' && x.tech === 'Solar' && x.stage === 'Assembly') ?? b.cells[0];
    at(`?view=method&cell=${encodeURIComponent(moduleCellKey(c))}&step=8`);
    expect(screen.getByTestId('step-title').textContent).toContain('Against the strategic goals');
    expect(screen.getByTestId('lens-table')).toBeTruthy();
  });
});

describe.skipIf(!bundle)('time-limited authority caveats in the cell panel', () => {
  const b = bundle as PolicyModuleBundle;
  it('marks EXIM programmes with a dated chip and note', () => {
    const c = b.cells.find((x) => x.top.some((t) => t.policy_id.startsWith('US-EXIM-')));
    expect(c).toBeTruthy();
    const cell = c as ModuleCell;
    render(
      <MemoryRouter>
        <CellPanel cell={cell} b={b} measure="strength" labHref="/lab/policy-strength" />
      </MemoryRouter>,
    );
    const exim = cell.top.find((t) => t.policy_id.startsWith('US-EXIM-'))!;
    expect(screen.getByTestId(`caveat-chip-${exim.policy_id}`).textContent).toContain('31 Dec 2026');
    expect(screen.getAllByTestId('panel-caveat').some((n) => /635f/.test(n.textContent ?? ''))).toBe(true);
  });
});
