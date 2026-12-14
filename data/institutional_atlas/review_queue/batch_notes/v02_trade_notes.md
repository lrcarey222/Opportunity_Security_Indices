# Staging v0.2: trade measures (KEY = trade), 2026-12-14

Scope: 24 programs (Section 201/232/301, AD/CVD orders, BABA, BPS equipment EO, Buy American PV, FCC inverters, forced-labour exclusions, IEEPA tariffs).

Files:
- `program_sector_node.csv`: 79 rows, the complete replacement sector set for each of the 24 programs.
- `ips_mapping_review.csv`: 42 IPS mappings reviewed.
- `program_updates.yml`: status, status note, three snapshots and provenance for each of the 24 programs.
- `sources.csv`: 12 new sources.

Conventions:
- For trade measures, the product scope of a duty, order or rule is recorded as `formal_eligibility`, meaning the product is legally covered. It is not a benefit.
- `explicit_targeting` is used where the instrument names a sector as its purpose. Examples: the onshoring programmes, the UFLPA polysilicon priority, and the negotiation-only Section 232 actions.
- `observed_use` (forced labour only) cites UFLPA Entity List designations. The list does not state products, so linking each entity to a node is an analyst classification based on the company name.
- Inverters sit at Solar|Components and Electric Grid|Components, following the power_electronics cells in `config/institutional_atlas/sectors.csv`.
- No fiscal-tracker rows exist for these programs (`program_fiscal_attribution.csv` has none), so there are no tracker-based observed_use rows.

## Key findings (documented facts)
- The Section 232 refined-copper duty is not in force. Proclamation 10962 clause (7) only required a 2026-06-30 update so that the President could decide on a phased 15%/30% duty. No action was found in the Federal Register.
- The polysilicon onshoring programme opened for applications on 2026-12-08 (BIS, 91 FR 80146). Covered products are raw polysilicon, ingots, wafers and cells; modules are not covered.
- No application procedures were found for the aluminium onshoring programme (Proclamation 11045), either in the Federal Register or on bis.gov/232.
- The Section 232 processed critical minerals action (Proclamation 11001) and the wind turbines action (Proclamation 11074) direct negotiations only. Neither proclamation imposes a duty.
- Section 301 rates were confirmed against 89 FR 76581:
  - EVs: 100% from 2024-09-27.
  - Permanent magnets (8505.11.00): 25% from 2026-01-01.
  - 26 "other critical minerals" lines: 25% from 2024-09-27. These are ores and metals, including cobalt, manganese and aluminium ores, uranium compounds and indium.
  - Battery parts: only lead-acid parts (8507.90.40).
- The aluminium wire and cable orders cover only low-voltage (80-1,000 V) insulated cable.
- EO 14421 lists the covered bulk-power equipment (transformers, breakers, relays, meters, inverters, BESS, control systems). DOE implementing rules were due about 2026-12-24 and had not been found.
- The UFLPA Entity List now reaches beyond solar. Listings on 2026-08-03 cover lithium (SDIC Xinjiang Lithium), battery aluminium foil (Shihezi Xinren) and aluminium (Tianshan); a copper producer (Ashele) was listed on 2024-08-09.

## Unresolved
- Implementation status is still `unknown` for:
  - US-232-ALUMINIUM-ONSHORING: no procedures published.
  - US-BPS-EQUIPMENT-EO: no DOE rule found.
- Scope memoranda were not read, so these remain open:
  - whether battery current-collector foil falls within the aluminium foil AD/CVD scope;
  - the capacity threshold for large power transformers.
- The 232 annex HTS lists were not read, so these remain open:
  - aluminium foil and wire-rod coverage (rows marked `ai_extracted`);
  - whether cable or other grid assemblies are copper derivatives.
- OCTG/line pipe order lists and pre-2026 AD/CVD order dates come from `data/reference/adcvd_orders.csv` (`ai_extracted`). That table still lists the India, Indonesia and Laos solar orders as "order not yet published", but they were published on 2026-11-09.
- IEEPA records and the 232 autos/semiconductors/robotics rows were not re-fetched this session (`ai_extracted`).

## Recommended IPS corrections
These are recommendations only. No IPS files were edited.

**US-232-COPPER**
- Remove or flag the Electric Grid|Refining mapping. Refined copper is not dutiable; the 2027/2028 phase-in was only recommended.
- Reword policy_name: "refined copper phased in from 2027" should become "refined-copper duty under review".

**US-232-ALUMINIUM**
- Move the foil mapping from Batteries|Refining to Batteries|Components, using node battery-materials-foil-electrolyte.

**US-ADCVD-ALUMINIUM-FOIL**
- Move the mapping from Batteries|Refining to Batteries|Components.
- Change the reach to indirect: battery foil is not named in the orders.

**US-ADCVD-AL-WIRE-CABLE**
- Drop Electric Grid|Components. The scope is insulated cable assemblies, 80-1,000 V.

**US-232-ALUMINIUM-ONSHORING and US-232-POLY-ONSHORING**
- Change instrument_archetype from investment_tax_credit. These are conditional tariff reductions or exemptions tied to investment, not tax credits.
- Change US-232-POLY-ONSHORING status from signed to in force/implemented: applications have been open since 2026-12-08 (91 FR 80146).

**US-301-CHINA-EV-MAGNETS**
- Remove the "(verify)" flags. The rates and dates are confirmed in 89 FR 76581.
- Replace Electric Vehicles|Extraction (indirect) with:
  - Batteries|Extraction (cobalt and manganese ores);
  - Electric Grid|Extraction (aluminium ores);
  - Nuclear|Refining (uranium compounds), optionally.
- Remove the natural-graphite wording from the Electric Vehicles|Components note. Natural graphite is in US-301-CHINA-BATT.

**US-301-CHINA-BATT**
- Annotate Batteries|Components: only lead-acid battery parts (8507.90.40) are covered.
- Remove "(verify)" from the Electric Vehicles|Components note.

**US-FCC-COVERED-INVERTERS**
- Move Solar|Assembly and Electric Grid|Assembly to Components (node static-converters-and-inverters).
- Record the DA 26-870 narrowing: 45X-eligible inverters are excluded, and only inverters with remote communication or control components are covered.

**US-BUY-AMERICAN-PV**
- Cite DFARS 225.7017 / NDAA FY2011 sec. 846.
- Drop Solar|Components and add Solar|Deployment (DoD-owned installations under covered contracts).

**US-BPS-EQUIPMENT-EO**
- Correct the order number to EO 14421 (not 14420).
- Make the Electric Grid|Components reach direct: inverters and industrial control systems are named.
- Add Solar|Components (inverters) and Batteries|Deployment (BESS).
- Status "authorised" stands until DOE rules issue.

**US-FORCED-LABOUR-EXCLUSIONS**
- Add these mappings based on Entity List designations:
  - Batteries|Refining (lithium);
  - Batteries|Components (battery foil);
  - Electric Grid|Extraction (copper);
  - Electric Grid|Refining (aluminium).

**US-ADCVD-SILICON-METAL**
- Add the 2026 orders: Angola and Laos (2026-04-16), Australia and Norway (2026-08-21).
