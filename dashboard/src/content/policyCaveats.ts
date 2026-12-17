// Dated caveats on policy records whose legal authority is time-limited (handbook review P02/I03, 2026-12-15).
// Display only: keyed by the IPS policy_id, they add a note to the Policy cards and the policy-module panel and
// never touch a score (records.yml and config/industrial_policy stay under the IPS version lock).
// Re-check on `recheck`; if EXIM is reauthorised or the DPA extension gets its public law number, update or drop
// the entry.

export type PolicyCaveatKind = 'time_limited_authority';

export interface PolicyCaveat {
  kind: PolicyCaveatKind;
  /** ISO date the status was last checked. */
  as_of: string;
  /** ISO date to check it again. */
  recheck: string;
  /** Short chip label. */
  label: string;
  /** One-sentence note shown with the programme. */
  text: string;
  source: string;
}

export const CAVEAT_KIND_LABEL: Record<PolicyCaveatKind, string> = {
  time_limited_authority: 'Time-limited authority',
};

const EXIM: PolicyCaveat = {
  kind: 'time_limited_authority',
  as_of: '2026-12-15',
  recheck: '2027-01-02',
  label: 'EXIM charter lapses 31 Dec 2026',
  text:
    "EXIM's authority to approve new transactions lapses at close of business on 31 Dec 2026 unless Congress reauthorises it (12 U.S.C. 635f); no reauthorisation had been enacted when checked on 15 Dec 2026.",
  source: '12 U.S.C. 635f (Export-Import Bank charter sunset); congress.gov, checked 15 Dec 2026',
};

const DPA: PolicyCaveat = {
  kind: 'time_limited_authority',
  as_of: '2026-12-15',
  recheck: '2027-01-02',
  label: 'DPA extension: no public law number yet',
  text:
    'Defense Production Act Title III authority was due to sunset on 11 Dec 2026. Congress cleared the H.R. 1520 extension (to 30 Sep 2027) on 11 Dec 2026 and the White House says it was signed on 12 Dec 2026, but no public law number had been assigned when checked on 15 Dec 2026.',
  source: 'H.R. 1520 (congress.gov); White House statement, 12 Dec 2026; checked 15 Dec 2026',
};

/** Caveats by IPS policy_id. Any other US-EXIM-* record falls back to the EXIM caveat (policyCaveat). */
export const POLICY_CAVEATS: Readonly<Record<string, PolicyCaveat>> = {
  'US-EXIM-NUCLEAR': EXIM,
  'US-EXIM-SCRI': EXIM,
  'US-EXIM-VAULT': EXIM,
  'US-EXIM-DFC-LNG': EXIM,
  'US-DPA-T3-MATERIALS': DPA,
  'US-DPA-DETERMINATIONS': DPA,
  'US-DPA-FOSSIL-2026': DPA,
  // DoD DPA Title III and IBAS awards for rare-earth separation and magnets (Atlas program_authority:
  // dpa_title_iii). US-DOD-MP-PRICE-FLOOR stays out until its DPA basis is confirmed (2026-12-16 review).
  'US-DOD-REE-MAGNETS': DPA,
};

/** The caveat on one policy record, if any. */
export function policyCaveat(policyId: string | null | undefined): PolicyCaveat | undefined {
  if (!policyId) return undefined;
  return POLICY_CAVEATS[policyId] ?? (policyId.startsWith('US-EXIM-') ? EXIM : undefined);
}

/** The distinct caveats on a list of policy records, in first-seen order. */
export function caveatsFor(policyIds: readonly (string | null | undefined)[]): PolicyCaveat[] {
  const out: PolicyCaveat[] = [];
  for (const id of policyIds) {
    const c = policyCaveat(id);
    if (c && !out.includes(c)) out.push(c);
  }
  return out;
}
