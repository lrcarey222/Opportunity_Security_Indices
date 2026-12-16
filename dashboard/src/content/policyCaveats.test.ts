// Dated caveats on time-limited policy authorities (P02/I03): every EXIM and DPA Title III record of the shipped
// policy bundles has one, and the caveats are display-only (keyed by policy_id).
import { describe, expect, it } from 'vitest';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { caveatsFor, policyCaveat, POLICY_CAVEATS } from './policyCaveats.ts';

const dataDir = join(__dirname, '..', '..', 'public', 'data');

function shippedIds(): Set<string> {
  const out = new Set<string>();
  const walk = (d: string) => {
    if (!existsSync(d)) return;
    for (const f of readdirSync(d, { withFileTypes: true })) {
      const p = join(d, f.name);
      if (f.isDirectory()) walk(p);
      else if (f.name.endsWith('.json')) for (const m of readFileSync(p, 'utf8').matchAll(/US-(?:EXIM|DPA)[A-Z0-9-]*[A-Z0-9]/g)) out.add(m[0]);
    }
  };
  walk(join(dataDir, 'policy-strength'));
  walk(join(dataDir, 'policy-module'));
  return out;
}

describe('policy caveats', () => {
  it('cover the EXIM and DPA records named in the review, dated and sourced', () => {
    for (const id of ['US-EXIM-NUCLEAR', 'US-EXIM-SCRI', 'US-EXIM-VAULT', 'US-EXIM-DFC-LNG', 'US-DPA-T3-MATERIALS', 'US-DPA-DETERMINATIONS', 'US-DPA-FOSSIL-2026']) {
      const c = POLICY_CAVEATS[id];
      expect(c, id).toBeTruthy();
      expect(c.kind).toBe('time_limited_authority');
      expect(c.as_of).toBe('2026-12-15');
      expect(c.text.length).toBeGreaterThan(40);
      expect(c.source.length).toBeGreaterThan(10);
    }
    expect(POLICY_CAVEATS['US-EXIM-NUCLEAR'].text).toContain('635f');
    expect(POLICY_CAVEATS['US-DPA-T3-MATERIALS'].text).toContain('H.R. 1520');
  });
  it('fall back to the EXIM caveat for any other EXIM record and skip the rest', () => {
    expect(policyCaveat('US-EXIM-NEW-THING')).toBe(POLICY_CAVEATS['US-EXIM-NUCLEAR']);
    expect(policyCaveat('US-45X-BATT')).toBeUndefined();
    expect(policyCaveat(null)).toBeUndefined();
    expect(caveatsFor(['US-EXIM-NUCLEAR', 'US-EXIM-SCRI', 'US-DPA-FOSSIL-2026', 'US-45X-BATT'])).toHaveLength(2);
  });
  it('cover every EXIM and DPA record in the shipped policy bundles', () => {
    const ids = shippedIds();
    for (const id of ids) expect(policyCaveat(id), id).toBeTruthy();
  });
});
