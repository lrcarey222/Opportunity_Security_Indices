// The cost model's part of /lab/cost-evidence: the shipped file adds up, the words match it, and no modelled cost shows.

import { afterEach, describe, expect, it } from 'vitest';
import { cleanup, render, screen, within } from '@testing-library/react';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { MemoryRouter } from 'react-router';
import { CostLab } from './CostLabView.tsx';
import type { CostBundle } from './data.ts';
import { CHECKS, INPUTS, type ModelBundle } from './model.ts';

const read = (f: string) => JSON.parse(readFileSync(join(__dirname, '..', '..', 'public', 'data', 'cost-evidence', f), 'utf8')) as unknown;
const b = read('cost-evidence.json') as CostBundle;
const m = read('cost-model.json') as ModelBundle;

afterEach(() => cleanup());

const page = (model?: ModelBundle) => render(<MemoryRouter><CostLab bundle={b} model={model} /></MemoryRouter>);

describe('the shipped file', () => {
  it('has a full cost make-up for every product, each with a source', () => {
    expect(m.schema).toBe('osi-cost-model');
    for (const x of m.makeup) {
      expect(Math.abs(INPUTS.reduce((a, k) => a + x[k.id], 0) - 100)).toBeLessThan(0.3);
      expect(x.sources.length).toBeGreaterThan(0);
      for (const id of x.sources) expect(m.sources.some((s) => s.id === id)).toBe(true);
      expect(m.groups.some((g) => g.id === x.group)).toBe(true);
    }
  });

  it('carries no modelled cost, and every run of the test', () => {
    expect(Object.keys(m).sort()).toEqual(['as_of', 'groups', 'makeup', 'runs', 'schema', 'sources', 'version']);
    expect(m.runs.map((r) => r.label)).toEqual(['First run: the result of the test', 'Corrected run: not a fresh test', 'Third run, with two more published gaps: not a fresh test']);
    for (const r of m.runs) for (const g of r.groups) for (const v of g.versions) {
      expect(v.checks.map((c) => c.id)).toEqual(CHECKS.map((c) => c.id));
      expect(v.passed).toBe(v.checks.every((c) => c.passed));
    }
  });

  it('supports what the page says about the runs', () => {
    const passed = (i: number) => m.runs[i].groups.flatMap((g) => g.versions.filter((v) => v.passed).map((v) => `${g.id} ${v.id}`));
    expect(passed(0)).toEqual([]);
    for (const [i, n] of [[1, 10], [2, 11]]) {
      expect(passed(i)).toEqual(['batteries location_only']);
      const g = m.runs[i].groups.find((x) => x.id === 'batteries');
      const v = g?.versions.find((x) => x.id === 'location_only');
      const c = v?.checks.find((x) => x.id === 'band_or_range');
      expect(v?.comparisons).toBe(n);
      expect(g?.from_one_study).toBe(9);
      expect(c?.result).toBeGreaterThanOrEqual(c?.mark ?? 0);
      expect((c?.result ?? 0) - 100 / n).toBeLessThan(c?.mark ?? 0);   // one comparison fewer and it misses
    }
  });

  it('supports what the page says about the make-up', () => {
    const top = (id: string) => { const x = m.makeup.find((y) => y.id === id) as ModelBundle['makeup'][number]; return [...INPUTS].sort((a, c) => x[c.id] - x[a.id])[0].id; };
    expect([top('polysilicon'), top('wafer')]).toEqual(['energy', 'energy']);
    expect(m.makeup.filter((x) => x.materials > 50).length).toBeGreaterThanOrEqual(m.makeup.length - 3);   // "most products"
  });
});

describe('the page', () => {
  it('shows one bar a product and the results of every run', () => {
    page(m);
    expect(within(screen.getByTestId('cost-makeup')).getAllByRole('img')).toHaveLength(m.makeup.length);
    const t = within(screen.getByTestId('cost-model-test'));
    expect(t.getByRole('heading', { name: /Not yet$/ })).toBeTruthy();
    const checks = m.runs.flatMap((r) => r.groups.flatMap((g) => g.versions.flatMap((v) => v.checks)));
    expect(t.getAllByRole('table')).toHaveLength(m.runs.length);
    expect(t.getAllByText('✓ Met')).toHaveLength(checks.filter((c) => c.passed).length);
    expect(t.getAllByText('✗ Missed')).toHaveLength(checks.filter((c) => !c.passed).length);
  });

  it('keeps the published figures when the model file is missing', () => {
    page();
    expect(screen.getByTestId('cost-strips')).toBeTruthy();
    expect(screen.queryByTestId('cost-model-test')).toBeNull();
  });
});
