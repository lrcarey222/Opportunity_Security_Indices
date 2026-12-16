// The sub-national contract and derive helpers on the synthetic bundle (and on the real export when present).

import { existsSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { describe, expect, it } from 'vitest';
import { checkPlaces, checkSubnationalManifest, PLACE_LABELS } from '../contract.ts';
import { adjacentWords, cellRange, criteria, fmtCap, fmtCapex, regionStages, sortRows, stagePlants, stageRows } from '../derive.ts';
import { loadSubnational, SubnationalLoadError } from '../data.ts';
import { syntheticManifest, syntheticPlaces, syntheticSource } from './fixture.ts';

describe('sub-national contract', () => {
  it('accepts the synthetic bundle', () => {
    expect(checkSubnationalManifest(syntheticManifest)).toEqual([]);
    expect(checkPlaces(syntheticPlaces())).toEqual([]);
  });

  it('reports short columns, bad labels, out-of-range indices and a newer version', () => {
    const short = syntheticPlaces();
    short.cells.e.pop();
    expect(checkPlaces(short).join(' ')).toMatch(/cells\.e must have 12 entries/);
    const lab = syntheticPlaces();
    lab.labels = ['Has plants'];
    expect(checkPlaces(lab).join(' ')).toMatch(/labels must be/);
    const idx = syntheticPlaces();
    idx.cells.r[0] = 99;
    expect(checkPlaces(idx).join(' ')).toMatch(/index out of range/);
    expect(checkSubnationalManifest({ ...syntheticManifest, version: 2 }).join(' ')).toMatch(/needs a newer app/);
  });

  it('loads through a source and turns contract problems into load errors', async () => {
    const d = await loadSubnational(syntheticSource());
    expect(d.places.regions.id).toHaveLength(3);
    const bad = syntheticPlaces();
    bad.cells.l[0] = 42;
    await expect(loadSubnational(syntheticSource({ places: bad }))).rejects.toBeInstanceOf(SubnationalLoadError);
  });

  it('checks the real export when it is present', () => {
    const dir = join(__dirname, '..', '..', '..', 'public', 'data', 'subnational');
    if (!existsSync(join(dir, 'manifest.json'))) return;
    const m = JSON.parse(readFileSync(join(dir, 'manifest.json'), 'utf-8'));
    expect(checkSubnationalManifest(m)).toEqual([]);
    const p = JSON.parse(readFileSync(join(dir, m.files.places), 'utf-8'));
    expect(checkPlaces(p)).toEqual([]);
    expect(p.regions.id.length).toBe(m.regions);
  });
});

describe('sub-national derive', () => {
  const doc = syntheticPlaces();

  it('finds a stage block and ranks it by label then evidence', () => {
    expect(cellRange(doc, 0, 1)).toEqual([3, 6]);
    const rows = stageRows(doc, 0, 1);
    expect(rows.map((r) => r.label)).toEqual(['Established', 'Ready', 'Weak']);
    expect(rows[0].name).toBe('Nashville, TN');
    expect(rows[0].capOp).toBe(48);
  });

  it('collects a region across stages and a stage plant list', () => {
    const items = regionStages(doc, 1);
    expect(items.map((x) => `${x.tech}:${x.stage.osi_stage}:${x.row.label}`)).toEqual(['Batteries:Extraction:Not covered', 'Batteries:Assembly:Ready', 'Batteries:Deployment:Weak', 'Solar:Assembly:Emerging']);
    expect(stagePlants(doc, 0, 1)).toHaveLength(1);
    expect(stagePlants(doc, 1, 0)).toHaveLength(0);
  });

  it('parses the industries and explains a label with its criteria', () => {
    const row = stageRows(doc, 0, 1).find((x) => x.name === 'Savannah, GA')!;
    expect(row.naics).toEqual([{ code: '3361', lq: 0.5, jobs: 300 }, { code: '3363', lq: 1.5, jobs: 2000 }]);
    expect(row.comps.workforce).toBe(60);
    const cr = criteria(doc.techs[0].stages[1], row);
    expect(cr.map((c) => `${c.key}:${c.met}`)).toEqual(['plants:false', 'site:true', 'signal:true', 'neighbours:true']);
    expect(cr[2].detail).toMatch(/specialised in 3363/);
    expect(adjacentWords('ev_customers <= 50 mi; refining <= 150 mi')).toBe('EV assembly plants within 50 mi, refining plants within 150 mi');
    const sorted = sortRows(stageRows(doc, 0, 1), 'name', false);
    expect(sorted.map((x) => x.name)).toEqual(['Nashville, TN', 'Non-metro WY', 'Savannah, GA']);
  });

  it('formats money and capacity', () => {
    expect(fmtCapex(3431)).toBe('US$3.4bn');
    expect(fmtCapex(80)).toBe('US$80m');
    expect(fmtCapex(0)).toBe('–');
    expect(fmtCap(48, 'GWh/yr')).toBe('48 GWh');
    expect(fmtCap(null, 'GWh/yr')).toBe('–');
    expect(PLACE_LABELS).toHaveLength(7);
  });
});
