// A tiny synthetic sub-national bundle for the tests: two technologies, three regions, a handful of cells.

import type { PlacesDoc, SubnationalManifest } from '../contract.ts';
import type { SubnationalSource } from '../data.ts';
import type { FeatureCollection } from 'geojson';

const stage = (id: string, osi: string, over: Partial<PlacesDoc['techs'][number]['stages'][number]> = {}) => ({
  id, name: `${osi} (synthetic)`, osi_stage: osi, osi_node: `x:${id}:stage`, us_choice: 'Preserve', us_variant: 'compete_preserve',
  choice_means: 'a strong position worth keeping: expand where it already is', us_confidence: 'high', us_need: 0.7, us_prize: 0.8, us_position: 0.9,
  covered: true, plant_data: true, capacity_unit: null, site_bar_acres: 100, adjacent_rule: 'refining <= 150 mi', note: '', home_gap: '',
  counts: {}, ...over,
});

export function syntheticPlaces(): PlacesDoc {
  const techs = [
    {
      id: 'batteries', name: 'Batteries', osi_tech: 'Batteries',
      stages: [
        stage('extraction', 'Extraction', { covered: false, us_choice: 'Partner', note: 'No mine data in the fixture.', counts: { 'Not covered': 3 } }),
        stage('assembly', 'Assembly', { capacity_unit: 'GWh/yr', counts: { Established: 1, Ready: 1, Weak: 1 } }),
      ],
    },
    { id: 'solar', name: 'Solar', osi_tech: 'Solar', stages: [stage('assembly', 'Assembly', { us_choice: 'Watch', counts: { Emerging: 1, Weak: 2 } })] },
  ];
  // cells, block by block: (t, s) = (0,0), (0,1), (1,0); regions 0..2
  const t = [0, 0, 0, 0, 0, 0, 1, 1, 1];
  const s = [0, 0, 0, 1, 1, 1, 0, 0, 0];
  const r = [0, 1, 2, 0, 1, 2, 0, 1, 2];
  const l = [6, 6, 6, 0, 2, 5, 5, 1, 5];
  const n = t.length;
  const z = (v: number | null = 0) => Array<number | null>(n).fill(v);
  const e = (v = '') => Array<string>(n).fill(v);
  return {
    version: 1,
    labels: ['Established', 'Emerging', 'Ready', 'Partial', 'Site only', 'Weak', 'Not covered'],
    techs,
    regions: {
      id: ['TN-M34980', 'GA-M42340', 'WY-R001'], name: ['Nashville, TN', 'Savannah, GA', 'Non-metro WY'], state: ['TN', 'GA', 'WY'],
      settlement: ['Metro', 'Metro', 'Non-metro'], population: [2000000, 400000, 50000], lat: [36.1, 32.1, 42.8], lon: [-86.8, -81.1, -107.5],
      tier: ['Tier 1', 'Tier 2', ''], shortlisted: [true, true, false],
    },
    cells: {
      t, s, r, l,
      e: [null, null, null, 90, 60, 5, 1, 70, 2], po: [0, 0, 0, 3, 0, 0, 0, 0, 0], pp: [0, 0, 0, 1, 0, 0, 0, 2, 0],
      xo: [0, 0, 0, 3351, 0, 0, 0, 0, 0], xp: [0, 0, 0, 80, 0, 0, 0, 900, 0], go: [null, null, null, 48, null, null, null, null, null],
      gp: z(null), a: [0, 0, 0, 4, 2, 0, 0, 1, 0],
      si: ['', '', '', '3361 (LQ 2.0, 9,000 jobs)', '3363 (LQ 1.5, 2,000 jobs)', '', '', '', ''], ls: e(), ly: ['', '', '', 'cells, modules-packs', '', '', '', 'modules', ''],
      lq: z(1), fs: z(1), fa: z(500), sd: e(),
    },
    plants: {
      t: [0], s: [1], r: [0], name: ['Ultium Spring Hill'], company: ['Ultium'], status: ['Operating'], operating: [true], capex: [2300],
      lat: [35.7], lon: [-86.9], layer: ['cells'], source: ['CIM'],
    },
    credits: ['Synthetic credit line.'],
  };
}

export const syntheticStates: FeatureCollection = {
  type: 'FeatureCollection',
  features: [{ type: 'Feature', id: '47', properties: { state: 'TN' }, geometry: { type: 'Polygon', coordinates: [[[-90, 35], [-81.6, 35], [-81.6, 36.6], [-90, 36.6], [-90, 35]]] } }],
};

export const syntheticManifest: SubnationalManifest = {
  version: 1, created: '2026-12-16T00:00:00Z', git_commit: 'synthetic', posture: { bundle: 'posture-detail-USA.synthetic.json' },
  regions: 3, cells: 9, plants: 1, files: { places: 'places.x.json', states: 'us-states.x.json' }, credits: ['Synthetic credit line.'],
};

export function syntheticSource(over: { places?: unknown } = {}): SubnationalSource {
  return {
    manifest: () => Promise.resolve(syntheticManifest),
    json: (f) => Promise.resolve(f === 'places.x.json' ? (over.places ?? syntheticPlaces()) : syntheticStates),
  };
}
