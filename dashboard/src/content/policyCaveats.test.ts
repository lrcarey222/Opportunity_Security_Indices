// Dated caveats on time-limited policy authorities (P02/I03): every EXIM and DPA Title III record of the shipped
// policy bundles has one, and the caveats are display-only (keyed by policy_id).
import { describe, expect, it } from 'vitest';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { caveatsFor, policyCaveat, POLICY_CAVEATS } from './policyCaveats.ts';

const dataDir = join(__dirname, '..', '..', 'public', 'data');
const atlasAuthority = join(__dirname, '..', '..', '..', 'data', 'institutional_atlas', 'crosswalks', 'program_authority.csv');

/** Programmes the Institutional Atlas places under a time-limited authority (DPA Title III or the EXIM charter),
 * by an "establishes" or "terminates" row whose authority is not marked unconfirmed. The coverage test reads this
 * list, not an id prefix: a DoD record can rest on DPA Title III (US-DOD-REE-MAGNETS). */
function atlasTimeLimitedIds(): Set<string> {
  const out = new Set<string>();
  if (!existsSync(atlasAuthority)) return out;
  const lines = readFileSync(atlasAuthority, 'utf8').split(/\r?\n/).filter(Boolean);
  const head = lines[0].split(',');
  const col = (n: string) => head.indexOf(n);
  for (const line of lines.slice(1)) {
    const f = line.split(',');
    const authority = f[col('authority_id')];
    const relation = f[col('relation')];
    if (!['dpa_title_iii', 'exim_act_1945'].includes(authority)) continue;
    if (!['establishes', 'terminates'].includes(relation)) continue;
    if (/not confirmed/i.test(line)) continue;
    out.add(f[col('program_id')]);
  }
  return out;
}

function shippedText(): string {
  const parts: string[] = [];
  const walk = (d: string) => {
    if (!existsSync(d)) return;
    for (const f of readdirSync(d, { withFileTypes: true })) {
      const p = join(d, f.name);
      if (f.isDirectory()) walk(p);
      else if (f.name.endsWith('.json')) parts.push(readFileSync(p, 'utf8'));
    }
  };
  walk(join(dataDir, 'policy-strength'));
  walk(join(dataDir, 'policy-module'));
  return parts.join('\n');
}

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
  it('cover every shipped record the Institutional Atlas places under DPA Title III or the EXIM charter', () => {
    const atlas = atlasTimeLimitedIds();
    expect(atlas.has('US-DOD-REE-MAGNETS')).toBe(true);
    expect(atlas.has('US-DOD-MP-PRICE-FLOOR')).toBe(false); // its DPA basis is unconfirmed
    const text = shippedText();
    const shipped = [...atlas].filter((id) => text.includes(`"${id}"`));
    expect(shipped).toContain('US-DOD-REE-MAGNETS');
    for (const id of shipped) expect(policyCaveat(id), id).toBeTruthy();
    expect(policyCaveat('US-DOD-REE-MAGNETS')).toBe(POLICY_CAVEATS['US-DPA-T3-MATERIALS']);
  });
});
