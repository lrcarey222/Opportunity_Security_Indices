// The Methods page's placeholders (content/methods.md) are all filled from the data build, and the
// build counts (coalition tiers, Policy bases, the endowment screen) are computed from
// the shipped tables as stated.

import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import { NA_BOOL } from '../../engine/numeric.ts';
import { table } from '../../engine/table.ts';
import type { BaselineInputs } from '../../engine/types.ts';
import { buildFacts, excludedSectorsText, fillPlaceholders, methodsValues, stageWeightsText } from './methodsFill.ts';
import { AVOID_RE, YARD_DEFINITION } from '../../content/vocabulary.ts';

const md = readFileSync(fileURLToPath(new URL('../../content/methods.md', import.meta.url)), 'utf8');

const bi = {
  policy_weights: { 'CAT Policy Index': 2, 'IEA PAMS Policy Index': 3 },
  fs_weights: { geo_alignment: 1, chinese_parent_exposure: 1 },
  fs_penalty: 0.1,
  po_penalty: 0.2,
  tau: 0.5,
  psi_view: 'coalition',
  require_resource_base: true,
  // the six-stage baseline (R SUPPLY_CHAIN_STAGE_SI_WEIGHTS; the shipped manifest's baseline_inputs)
  stage_weights: { Extraction: 0.5 / 3, Refining: 0.5 / 3, Components: 0.375, Assembly: 0.375, Deployment: 0.25, Recovery: 0.5 / 3 },
  excluded_sectors: ['Coal - Recovery', 'Geothermal - Assembly', 'Geothermal - Extraction', 'Green Hydrogen - Components', 'Green Hydrogen - Recovery', 'Wind - Recovery'],
} as unknown as BaselineInputs;

const facts = buildFacts({
  countries: [
    { tier: 'core' },
    { tier: 'core' },
    { tier: 'core' },
    { tier: 'partner' },
    { tier: 'none' },
    { tier: 'none' },
  ],
  eligibility: table({
    Country: ['A', 'B', 'C', 'D'],
    eligible: Uint8Array.from([1, 1, 1, 0]),
    policy_basis: ['IEA PAMS + CAT', 'IEA PAMS only', 'IEA PAMS + CAT', null],
  }),
  siCells: table({
    Country: ['A', 'A', 'B', 'C'],
    supply_chain: ['Extraction', 'Assembly', 'Extraction', 'Extraction'],
    strategic_index: Float64Array.from([0.5, 0.4, 0.3, NaN]),
    resource_base: Uint8Array.from([0, NA_BOOL, 1, 0]),
  }),
  allied: table({ Country: ['A', 'B', 'B'], supply_chain: ['Refining', 'Extraction', 'Components'] }),
});

describe('Methods placeholders', () => {
  it('every {{placeholder}} of methods.md has a value', () => {
    const values = methodsValues(bi, { flags: { geo_alignment_in_fs: true } }, facts);
    const keys = Array.from(md.matchAll(/\{\{(\w+)\}\}/g), (m) => m[1]);
    expect(keys.length).toBeGreaterThan(10);
    expect(keys.filter((k) => !(k in values))).toEqual([]);
    expect(fillPlaceholders(md, values)).not.toMatch(/\{\{\w+\}\}/);
  });

  it('counts the coalition, the Policy bases, the screen and the picks from the build', () => {
    expect(facts).toMatchObject({
      n_coalition: '4', n_core: '3', n_partners: '1',
      n_policy: '3', n_policy_both: '2', n_policy_pams_only: '1', n_policy_none: '1',
      n_si_cells: '3', n_si_countries: '2', n_screened: '2', n_screened_out: '1',
      n_picked: '2', n_picked_extraction: '1',
    });
    expect(facts).not.toHaveProperty('n_picked_upstream');
    const v = methodsValues(bi, { flags: {} }, facts);
    expect(v.lambda0).toBeUndefined(); // the retired network design's lambda is gone
    expect(v.screen_default).toBe('on');
    // the ownership component's weight and its hawkishness range (x 0.25 / x 4)
    expect([v.cpe_weight, v.cpe_lo, v.cpe_hi]).toEqual(['1', '0.25', '4']);
    expect(methodsValues({ ...bi, fs_weights: { geo_alignment: 1 } } as BaselineInputs, { flags: {} }).cpe_weight).toBe('not in this build');
    expect(methodsValues(bi, { flags: { fs_cmfdi: false } }).cpe_weight).toBe('not in this build');
    expect(methodsValues({ ...bi, require_resource_base: false } as BaselineInputs, { flags: {} }).screen_default).toBe('off (this build)');
  });

  it('the method facts of the final build are in the text', () => {
    for (const s of ['IEA PAMS is required', 'IEA PAMS + CAT', 'IEA PAMS only', 'endowment screen', 'Mineral Commodity Summaries 2026',
      'copper and aluminium', 'HS 851762', 'Hong Kong', '11 headline technologies', 'adds Brazil',
      // the final run (12 October 2026) and the CM-FDI parts of Friendshore (spec_country.md C4.4)
      '## The indices in plain words', 'The Allied Industrial Base section shows how the coalition absorbs a supply shock', '259 six-digit basket codes', 'EIA International Energy Statistics',
      'Chinese-parent ownership weight inside Friendshore', '{{cpe_weight}}', 'Semiconductors (gallium, germanium and indium']) {
      expect(md).toContain(s);
    }
  });

  it('the stage weights and their populism transform come from the build (six stages, chain order)', () => {
    const v = methodsValues(bi, { flags: {} }, facts);
    expect(v.stage_weights).toBe('Extraction, Refining and Recovery 0.167; Components and Assembly 0.375; Deployment 0.25');
    expect(v.stage_lambda_max).toBe('0.375');
    // lambda_max (w / lambda_max)^m: m(0) = 0.25 narrows the gap, m(100) = 4 widens it; the largest weight stays
    expect(v.stage_weights_lo).toBe('Extraction, Refining and Recovery 0.306; Components and Assembly 0.375; Deployment 0.339');
    expect(v.stage_weights_hi).toBe('Extraction, Refining and Recovery 0.0146; Components and Assembly 0.375; Deployment 0.0741');
    expect(stageWeightsText(null)).toBe('–');
    expect(stageWeightsText({ Recovery: 1, Extraction: 2 })).toBe('Extraction 2; Recovery 1');
    const none = methodsValues({ ...bi, stage_weights: undefined } as unknown as BaselineInputs, { flags: {} });
    expect([none.stage_weights, none.stage_weights_lo, none.stage_weights_hi, none.stage_lambda_max]).toEqual(['–', '–', '–', '–']);
  });

  it('the excluded sectors in words: technologies with the same stages together, more stages first', () => {
    const v = methodsValues(bi, { flags: {} }, facts);
    expect(v.n_excluded).toBe('6');
    expect(v.excluded_sectors).toBe('Geothermal (Extraction and Assembly); Green Hydrogen (Components and Recovery); Coal and Wind (Recovery)');
    expect(excludedSectorsText([])).toBe('–');
    expect(excludedSectorsText(['Oil - Recovery'])).toBe('Oil (Recovery)');
  });

  it('opens with the canonical framework (need, prize, position, choice, policy alignment), then the security and opportunity scores chapter before the indices (design 5)', () => {
    const at = (x: string) => md.indexOf(x);
    expect(at('<h2 id="framework">')).toBe(0);
    const steps = ['**Need: what problem has to be solved?**', '**Prize: is productive capability here strategically valuable?**', '**Position: how much real capability does the country have today?**', '**Choice: what should', '**Policy alignment: is policy focused on the right places?**'];
    expect(steps.map(at).every((v, k, a) => v > 0 && (k === 0 || v > a[k - 1]))).toBe(true);
    // the prize is the Strategic Industrial Value (2026-10-30): its three families, the cap, the large-yard case, the yards
    expect(md).toContain('*Strategic Industrial Value*, from three families. The market prize, *Industrial Opportunity*');
    expect(md).toContain('so market size alone never makes a prize high');
    expect(md).toContain('A *large-yard case* weighs against it');
    expect(md).toContain('a Small yard behind a High fence (Secure); a Medium yard behind a medium, permeable fence (Preserve, Catch Up, Partner, and a High or Medium Deploy priority at Deployment & Use); a Large yard behind a Low fence (Watch)');
    expect(md).toContain('Two separate measures, never combined into one score');
    expect(md).toContain('At Deployment & Use the choice is the **Deploy priority**');
    expect(md).toContain('a deployment step is never Partner');
    // the strategic meaning leads (the NEIS copy refresh, 2026-10-30): the canonical explainer before any step
    expect(md.indexOf('The strategy starts with evidence, not policy.')).toBeLessThan(at('**Need: what problem'));
    expect(md).toContain('No country needs to make everything');
    // the capability-anchor Catch Up and the need floor of the current method (2026-10-30)
    expect(md).toContain('a credible pathway is **Catch Up**: a capability anchor');
    expect(md).toContain('so Catch Up always has something real to build on');
    expect(md).not.toMatch(/at least two of feasibility/);
    expect(md).toContain('a high percentile counts only where the need score itself reaches 0.10');
    // the three yards in the user's words, and a technology is never in one yard
    for (const y of ['small', 'medium', 'large'] as const) expect(md).toContain(YARD_DEFINITION[y]);
    expect(md).toContain('A technology can sit in more than one yard.');
    expect(md).not.toMatch(AVOID_RE);
    expect(md).toContain('It is not the Economic Opportunity score described below');
    expect(md).toContain('Observed policy is compared afterwards and never enters the choice');
    expect(md).toContain('Partner met with heavy localization is the *wrong tool for the problem*');
    // the retired need x opportunity rule is gone
    expect(md).not.toMatch(/Competitive Position is a consistency check|high need and high opportunity, \*\*catch up\*\*|## Four steps/);
    expect(at('<h2 id="legacy-osi">')).toBeGreaterThan(at('**Policy alignment: is policy focused'));
    expect(md).toContain('These scores describe relative security and opportunity; the strategic choices above are the recommendation.');
    // demoted (external review readiness, 2026-11-23): marked as descriptive, the decision rule named, the detail collapsed
    expect(md).toContain('<h2 id="legacy-osi">Security and opportunity scores (descriptive, not the decision rule)</h2>');
    expect(md).toContain('the decision rule is Need → Prize → Position → Choice → Policy alignment');
    expect(at('<details')).toBeGreaterThan(at('<h2 id="legacy-osi">'));
    expect(at('<details')).toBeLessThan(at('## The indices in plain words'));
    expect(at('</details>')).toBeGreaterThan(at('## Exactness'));
    for (const doc of ['docs/strategic_position.md', 'docs/aib_methodology.md', 'docs/supply_chain_stages.md']) expect(at(doc), doc).toBeLessThan(at('**Need: what problem'));
    expect(at('<h2 id="legacy-osi">')).toBeLessThan(at('## The indices in plain words'));
    expect(md).toContain('Grow ≈ Preserve, Upgrade ≈ Catch Up, Exposed ≈ Partner, Stable ≈ Watch');
    expect(md).toContain('mixes capability, vulnerability, production, trade, investment, demand, reserves, concentration and deployment');
    expect(md).toMatch(/^## The indices in plain words\r?$/m);
    // readers come to the Explorer fresh (user, 2026-10-31): no earlier names, no versions, no "the paper" as if
    // known (the anchor ids, which readers never see, are left out)
    expect(md.replace(/id="[^"]*"/g, '')).not.toMatch(/\bOSI\b|\blegacy\b|paper baseline|kept for comparison|NEIS (baseline|default)|\bthe paper\b|original (framework|network)|is retired/i);
  });

  it('six stages only: no three-stage word, and no claim that the baseline is the paper exported exactly (S1, E3)', () => {
    expect(md).not.toMatch(/\b(upstream|midstream|downstream)\b/i);
    expect(md).not.toMatch(/three[- ]stage/i);
    expect(md).not.toMatch(/paper's (numbers|settings|weights|table|pillar)|reproduces the paper|the paper exactly|output for the paper/i);
    expect(md).toContain("At 50 every dial reproduces the pipeline's six-stage baseline exactly (the baseline)");
    expect(md).toContain('each of 66 sectors (11 energy technologies, each at the six stages of its supply chain');
    expect(md).toContain('{{n_picked_extraction}} of them at extraction');
    expect(md).toContain('an extraction sector qualifies only where the economy has recorded reserves or production');
    expect(md).toContain('at the components and assembly stages of Solar, Wind, Batteries and Electric Vehicles');
    expect(md).toContain('both stages carry the same projects, counted once');
    for (const k of ['{{stage_weights}}', '{{stage_weights_lo}}', '{{stage_weights_hi}}', '{{stage_lambda_max}}', '{{excluded_sectors}}']) expect(md).toContain(k);
  });
});
