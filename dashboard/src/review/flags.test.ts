// Intelligence flags (review/flags.ts): NEIS Intelligence's requests to review a posture cell. The validator rejects a
// malformed export, the published document lists the cases already covering each cell, and a missing export is
// "not present", not an error.

import { describe, expect, it } from 'vitest';
import { coveringCases, flagExplorerPath, flagsDoc, validateIntelligenceFlags, type IntelligenceFlag } from './flags.ts';

const flag = (over: Partial<IntelligenceFlag> = {}): IntelligenceFlag => ({
  flag_id: 'flag-0123456789',
  assessment_id: 'aib:posture:USA:electric-grid:components',
  iso3: 'USA',
  tech: 'Electric Grid',
  stage: 'Components',
  choice: 'watch',
  vintage: '2026-12-01-fc146037',
  n_items: 3,
  readings: { tests: 3 },
  window: { from: '2026-10-03T12:00:00Z', to: '2026-12-02T12:00:00Z', days: 60 },
  raised_at: '2026-11-22T10:00:00Z',
  summary: '3 reviewed items in 60 days question USA · Electric Grid · Component Manufacturing (Watch): 3 test it.',
  items: ['a', 'b', 'c'].map((s, i) => ({
    event_id: `e${i}`, event_slug: s, impact_id: `imp-${s}`, review_timestamp: '2026-11-20T10:00:00Z', reading: 'tests' as const, reading_text: 'x',
  })),
  ...over,
});

describe('intelligence flags', () => {
  it('accepts NEIS Intelligence\'s export and rejects a malformed one, naming the field', () => {
    expect(validateIntelligenceFlags({ flags: [flag()] }).errors).toEqual([]);
    const bad = validateIntelligenceFlags({
      flags: [flag({ flag_id: 'F1' }), flag({ iso3: 'JPN' }), flag({ n_items: 4 }), flag({ readings: { vibes: 1 } as never })],
    });
    expect(bad.flags).toEqual([]);
    expect(bad.errors.join('\n')).toMatch(/flag_id: flag-<10 hex>/);
    expect(bad.errors.join('\n')).toMatch(/iso3: must match the assessment id/);
    expect(bad.errors.join('\n')).toMatch(/3 listed, n_items says 4/);
    expect(bad.errors.join('\n')).toMatch(/readings: counts by/);
    expect(validateIntelligenceFlags({ flags: [flag(), flag()] }).errors.join('\n')).toMatch(/used more than once/);
  });

  it('lists the posture-cell cases already covering a flag\'s cell, and only those', () => {
    const cases = [
      { case_id: 'CASE_001', kind: 'posture_cell', key: { iso3: 'USA', tech: 'Electric Grid', stage: 'Components' } },
      { case_id: 'CASE_002', kind: 'posture_cell', key: { iso3: 'USA', tech: 'Electric Grid', stage: 'Assembly' } },
      { case_id: 'CASE_003', kind: 'sector', key: { tech: 'Electric Grid' } },
    ];
    expect(coveringCases(flag(), cases)).toEqual(['CASE_001']);
    const doc = flagsDoc([flag({ flag_id: 'flag-aaaaaaaaaa', raised_at: '2026-11-01T00:00:00Z', iso3: 'USA' }), flag()], cases);
    expect(doc.present).toBe(true);
    expect(doc.flags.map((f) => f.flag_id)).toEqual(['flag-0123456789', 'flag-aaaaaaaaaa']); // newest first
    expect(doc.flags[0]!.covered_by).toEqual(['CASE_001']);
  });

  it('a release without an export publishes an empty, not-present document', () => {
    expect(flagsDoc(null, [])).toEqual({ schema: 'aib-intelligence-flags', schema_version: 1, present: false, flags: [] });
  });

  it('links to the cell in the Country profile', () => {
    expect(flagExplorerPath(flag())).toBe('/countries/USA?node=Electric%20Grid%7CComponents');
  });
});
