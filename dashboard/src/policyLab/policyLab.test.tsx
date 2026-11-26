// Industrial Policy Strength lab (/lab/policy-strength): the bundle written by scripts/44 keeps its contract, and
// the three views render the decomposed scores from it.

import { afterEach, describe, expect, it } from 'vitest';
import { cleanup, render, screen } from '@testing-library/react';
import { existsSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { MemoryRouter } from 'react-router';
import { PolicyLab } from './PolicyLabView.tsx';
import { cellKey, policyCellOptions, type PolicyStrengthBundle } from './data.ts';

const file = join(__dirname, '..', '..', 'public', 'data', 'policy-strength', 'policy-strength.json');
const bundle = existsSync(file) ? (JSON.parse(readFileSync(file, 'utf8')) as PolicyStrengthBundle) : null;

afterEach(() => cleanup());

const at = (search: string) =>
  render(
    <MemoryRouter initialEntries={[`/lab/policy-strength${search}`]}>
      <PolicyLab bundle={bundle as PolicyStrengthBundle} />
    </MemoryRouter>,
  );

const indexFile = join(__dirname, '..', '..', 'public', 'data', 'policy-strength', 'policy-strength-sets.json');
const index = existsSync(indexFile)
  ? (JSON.parse(readFileSync(indexFile, 'utf8')) as { schema: string; sets: { set: string; country: string; label: string; file: string; cells: number }[] })
  : null;

describe.skipIf(!index)('policy strength country sets', () => {
  it('lists each country once with a bundle of the same country and methodology', () => {
    const i = index as NonNullable<typeof index>;
    expect(i.schema).toBe('osi-policy-strength-sets');
    expect(new Set(i.sets.map((s) => s.set)).size).toBe(i.sets.length);
    for (const s of i.sets) {
      const p = join(__dirname, '..', '..', 'public', 'data', 'policy-strength', s.file);
      expect(existsSync(p)).toBe(true);
      const b = JSON.parse(readFileSync(p, 'utf8')) as PolicyStrengthBundle;
      expect(b.schema).toBe('osi-policy-strength');
      expect(b.cells.length).toBe(s.cells);
      expect(new Set(b.cells.map((c) => c.country))).toEqual(new Set([s.country]));
      expect(b.methodology_version).toBe(bundle?.methodology_version);
    }
  });
  it('shows a country picker when several sets exist', () => {
    const i = index as NonNullable<typeof index>;
    render(
      <MemoryRouter initialEntries={['/lab/policy-strength']}>
        <PolicyLab bundle={bundle as PolicyStrengthBundle} sets={i.sets as never} />
      </MemoryRouter>,
    );
    if (i.sets.length > 1) expect(screen.getByLabelText('Country')).toBeTruthy();
  });
});

describe.skipIf(!bundle)('policy strength bundle contract', () => {
  const b = bundle as PolicyStrengthBundle;
  it('is a versioned bundle with arrays kept as arrays', () => {
    expect(b.schema).toBe('osi-policy-strength');
    expect(b.methodology_version).toMatch(/^\d+\.\d+\.\d+$/);
    for (const r of b.records) {
      expect(Array.isArray(r.source_ids)).toBe(true);
      expect(Array.isArray(r.stated_objectives)).toBe(true);
      expect(Array.isArray(r.mappings)).toBe(true);
    }
    for (const c of b.cells) {
      expect(Array.isArray(c.objectives)).toBe(true);
      for (const p of c.policy_scores) {
        expect(p.subscores).toHaveLength(13);
        for (const s of p.subscores) {
          expect(Array.isArray(s.missing_fields)).toBe(true);
          if (s.status === 'unknown') expect(s.score).toBeNull();
        }
      }
    }
  });
  it('scores cells as need-weighted coverage within their range', () => {
    for (const c of b.cells.filter((x) => x.status === 'scored')) {
      const w = c.coverage.reduce((a, r) => a + r.weight, 0);
      expect(w).toBeCloseTo(1, 6);
      const s = c.summary;
      expect(s.strength).toBeGreaterThanOrEqual(0);
      expect(s.strength).toBeLessThanOrEqual(100);
      if (s.strength_lower != null && s.strength != null) expect(s.strength_lower).toBeLessThanOrEqual(s.strength + 1e-9);
    }
  });
});

describe.skipIf(!bundle)('lab views', () => {
  const b = bundle as PolicyStrengthBundle;
  it('shows a cell: strength, coverage by constraint and the notice', () => {
    const cell = b.cells.find((c) => c.tech === 'Batteries' && c.stage === 'Assembly') ?? b.cells[0];
    at(`?view=cell&cell=${encodeURIComponent(cellKey(cell))}`);
    expect(screen.getByTestId('lab-notice').textContent).toMatch(/not authoritative/);
    expect(screen.getByTestId('cell-strength').textContent).toBe(String(Math.round(cell.summary.strength ?? NaN)));
    expect(screen.getByTestId('coverage-table').textContent).toContain(cell.coverage[0].label);
    if (cell.summary.intensity != null) {
      expect(screen.getByTestId('cell-intensity').textContent).toBe(String(Math.round(cell.summary.intensity)));
      if (cell.intensity?.length) expect(screen.getByTestId('intensity-table').textContent).toContain(cell.intensity[0].policy_id);
    }
  });
  it('keeps support intensity between 0 and 100 with a pattern for every scored cell', () => {
    for (const c of b.cells) {
      const s = c.summary;
      if (s.intensity == null) continue;
      expect(s.intensity).toBeGreaterThanOrEqual(0);
      expect(s.intensity).toBeLessThanOrEqual(100);
      expect(['none', 'light', 'heavy_matched', 'heavy_unmatched']).toContain(s.support_pattern);
      expect(s.intensity === 0).toBe((c.intensity ?? []).every((r) => r.i === 0));
    }
  });
  it('shows a policy with its sub-scores, unknowns and caps', () => {
    const opt = policyCellOptions(b).find((o) => o.score.caps_triggered.length > 0) ?? policyCellOptions(b)[0];
    at(`?view=policy&policy=${encodeURIComponent(opt.key)}`);
    expect(screen.getByTestId('policy-inspector')).toBeTruthy();
    expect(screen.getByTestId('sub-binding_constraint').textContent).toContain('Binding-constraint fit');
    if (opt.score.caps_triggered.length) expect(screen.getByTestId('policy-caps').textContent).toContain(opt.score.caps_triggered[0].label);
    const unknown = opt.score.subscores.find((s) => s.status === 'unknown');
    if (unknown) expect(screen.getByTestId(`sub-${unknown.id}`).textContent).toContain('UNKNOWN');
  });
  it('shows the methodology, the matrices and the review queue', () => {
    at('?view=method');
    expect(screen.getByTestId('matrix-maturity').textContent).toContain('foak_commercial_support');
    expect(screen.getByTestId('matrix-stage')).toBeTruthy();
    expect(screen.getByTestId('review-queue')).toBeTruthy();
  });
});
