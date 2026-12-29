# Industrial Policy Strength: import-duty credit at battery refining, US and EU sets (2026-12-28; draft for NEIS review)

Batteries | Refining got a high mark against cheap imports because of the 50% tariff on aluminum. The tariff reaches battery
foil. The need it was credited with meeting is about Chinese anode graphite. The duty that does cover Chinese graphite was
missing from this step. Germany, France and Italy gave the same credit to the EU duties on aluminum foil and on manganese
dioxide. All points are **already applied** in `data/reference/industrial_policy/{us_pilot,deu,fra,ita}/records.yml`. The
method is unchanged. An AI agent did the checking, not a researcher.

**This is a judgment about the need, not about the stage.** The scope of Batteries Refining lists foils and cathode materials,
so tagging these duties to the stage was defensible. The import-competition need inside that stage is written about anode
material, and that is the need the duties were credited with meeting.

## Applied

| # | Record | Change | Reason or source |
|---|---|---|---|
| U1 | US-232-ALUMINIUM | Batteries Refining removed. Its cost to cell makers is recorded as a negative spillover on Batteries Assembly, which is not scored. The Electric Grid Refining mapping stays | The need profile defines this barrier by dumped anode material. Credit is not split by product, so a foil tariff was credited in full |
| U2 | US-ADCVD-ALUMINIUM-FOIL | Kept with no mappings | Same product, same reason. The orders target general foil that shares its customs codes with battery foil |
| U3 | US-301-CHINA-BATT-MATERIALS | New record: 25% on Chinese artificial graphite, lithium chemicals, precursor and cathode chemicals | 83 FR 47974 (list), 84 FR 20459 (25% from 10 May 2019), 85 FR 32094 (anode graphite excluded), 89 FR 46948 (that exclusion lapsed on 14 June 2024) |
| U4 | US-ADCVD-EMD | Kept with no mappings | Same treatment as E2: manganese dioxide is not anode material. The US order is wider than the EU one. It covers all electrolytic manganese dioxide (73 FR 58537), so heat-treated material is not left out |
| E1 | EU-ADCVD-ALUMINIUM-FOIL (Germany, France, Italy) | Batteries Refining removed. The low-confidence Batteries Components mapping stays | Same reason. The EU Institutional Atlas had flagged the tag as too broad and found Components supported |
| E2 | EU-ADCVD-EMD (Germany, France, Italy) | Kept with no mappings | Commission Implementing Regulation (EU) 2024/844: covers manganese dioxide that is not heat-treated (art. 1). Over 90% of its use is in carbon-zinc and alkaline dry cells (recital 187). No lithium-ion use is named |

**Is the graphite duty really collected?** Yes. Census data for Chinese goods under HTS 3801.10.50 show duties of 6.8% of
value in June 2024, 24.1% in July and 24.8% in August. Other countries paid 0%. Trade no longer appears under
this code in 2026, so there is no matching rate for this year. USTR confirmed in October 2026 that the 2018 actions stay in
force.

## Effect on scores: United States

Only Batteries Refining moves. The other 65 US cells are identical.

| Batteries Refining | Draft method (0.10.0) | Dashboard method (0.9.0) |
|---|---|---|
| Strength | 50 -> 50 (capped: no policy lines up a buyer) | 50 -> 50 (capped) |
| Strength before the cap | 54.0 -> 51.7 | not compared |
| Range | 37 to 50 -> 36 to 50 | 49 to 50 -> 47 to 50 |
| Intensity | 83.8 -> 77.8 | 83.8 -> 77.8 |
| Mark against cheap imports | 90% -> 81% | 99% -> 92% |
| Policies counted | 14 -> 12 | 14 -> 12 |

The mark stays high, but it now rests on a duty that covers the right goods. U4 lowers intensity (81.8 -> 77.8) and the count of
policies (13 -> 12). On the dashboard method, where different kinds of policy add up, it also lowers the mark against cheap
imports (98% -> 92%). Strength stays at the cap on both.

## Effect on scores: Germany, France and Italy

Only Batteries Refining changes its scores. No duty on file now answers cheap imports at this step in the three countries, so
that mark goes to 0. All other strength and intensity scores in each set are identical.

| Batteries Refining | Dashboard method (0.9.0) | Draft method (0.10.0) |
|---|---|---|
| Germany, strength | 42.3 -> 28.5 | 43.9 -> 23.3 |
| France, strength | 52.7 -> 38.9 | 54.7 -> 34.1 |
| Italy, strength | 18.0 -> 8.0 | 25.7 -> 10.7 |
| Germany, intensity | 53.1 -> 42.8 | same |
| France, intensity | 72.6 -> 66.6 | same |
| Italy, intensity | 42.4 -> 29.7 | same |
| Mark against cheap imports, each country | 50% -> 0% | 75% -> 0% |
| Policies counted: Germany, France, Italy | 8 -> 6, 7 -> 5, 4 -> 2 | same |
| Mean strength of all cells: Germany, France, Italy | 15.6 -> 15.4, 18.4 -> 18.2, 13.2 -> 13.1 | 15.8 -> 15.5, 18.1 -> 17.8, 14.4 -> 14.2 |

- **All of the change comes from E2.** With E1 alone nothing moved, because the two duties earned the same mark and only the
  best policy counts.
- **Support labels.** Italy goes to "Light support" on both methods. Germany goes from "matched" to "weak fit" on the draft
  method only.
- **Batteries Components, draft method only.** A documented conflict between policies drops out in all three countries. The
  scores do not move.
- **With the separate German and French corrections** (`feat/ips-deu-fra-corrections`): the same falls in strength. That branch
  changes other records and merges without conflict.
- **Germany's upper range stays high** (73 on the dashboard method, 70 on the draft). DEU-TCTF-NET-ZERO-SCHEME also names cheap
  imports as a target, and the method has no rating for a capital grant against that need.

## Dashboard rebuilt (28 December 2026)

The policy scores in `dashboard/public/data/` now carry all six corrections, on the dashboard method (0.9.0):

- **Rebuilt files:** the four country sets, the set list, the policy module and the slices for the Explorer's Country and
  Sector policy sections. The other 15 sets are unchanged.
- **Compared value by value with the previous files.** Scores move at Batteries Refining only. US Batteries Assembly also gains
  two warnings, that the materials duty and the aluminum tariff raise costs for cell makers. Its scores do not move.
- **Top tool at this step:** the United States now shows the Section 301 materials duty. The foil and manganese dioxide duties
  no longer appear there for any of the four countries.
- **Rating on the Country and Sector pages.** The choice for this step asks for a strength of 70 in all four countries. Germany
  and France move from "Somewhat short" to "Well short". The United States stays "Somewhat short" and Italy "Well short".
- **Rebuild:** `scripts/44` from commit 31a37f63 (the 0.9.0 code) with these records and the strategic need table, one set at a
  time, then `scripts/46` with the cell scores of all 19 sets.

## Left as it is

- **The 12.5% forced-labor duty** (Section 301, from 24 July 2026) is not counted. It reportedly exempts lithium chemicals, its
  treatment of graphite is not confirmed, and it is under challenge in court.
- **The country briefs, the posture data and the Country page's lists of measures.** They stay on the December 2026 policy files
  until review round 1 closes (`docs/country_briefs.md`). The policy scores on the Country page are not part of that hold. Of the
  German, French and US briefs, only the US one prints policy scores.

## Open for NEIS

- **Is the import need too narrow?** Its text names anode material only. Reviewers who want it to cover all refined battery
  materials would need to widen it, and then revisit U1, U2, U4, E1 and E2.
- **Credit by product.** One duty can meet the need for one product in a step and not another. The method has no way to say so.
  A mapping-level target would fix it, but needs a new method version.
- **PAM's graphite duty may be 3.7 points too high.** `battery_chain.yml` uses 41.2% for Chinese anode graphite, which includes
  a 3.7% base duty. That base rate belongs to HTS 3801.10.10. Anode graphite enters under 3801.10.50, where other countries paid
  0%. On that line the total would be 37.5%, or 25% without the forced-labor duty. Not changed here.
