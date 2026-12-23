# Audit 03: US Institutional Atlas

Read-only audit of worktree `C:/Users/LCarey/osi-worktrees/neisint`, HEAD `eed175df`, on 2026-12-22. Scope: what the Atlas says about who could deliver the battery policies in the portfolio model (PAM), with which money, until when.

"Atlas" facts below were read in the repository. No statute, budget document or agency page was opened for this audit, so every legal statement means "the Atlas records this". Items marked INFERENCE are mine. All of it needs legal review before use as a constraint.

## 1. Short version

- The Atlas already writes a file for PAM, `outputs/institutional_atlas/exports/pam_institutional_export.json`. Nothing in PAM reads it.
- 39 programs touch Batteries and 25 of them are active. This reproduces the battery memo's figures.
- The export says whether some linked law is in force. It does not say how much money is left, how long a contract may run, what share of a project a loan may cover, or when the program stops. Those facts are in the YAML registries.
- At commit `eed175df`, PAM treats authority as fixed over time. The authorities and money it relies on end between 2026-12-31 and 2031-12-31, and its follow-on projects start in 2029 to 2031.
- Two of PAM's five battery institution codes, `DOD_IBF` and `DLA`, are missing from the Atlas crosswalk. The Industrial Base Fund, which PAM uses for all materials contracts, has no authority record and no program record.
- PAM's "existing authority" label is only partly supported for US materials contracts, and is not supported for offtake from allied plants.
- All 151 exported programs carry `export_status: descriptive_unreviewed`. None has been reviewed by a person.

## 2. What the module does

Hand-kept YAML registries (`data/institutional_atlas/*.yml`) and crosswalk CSVs are compiled by pure functions in `R/institutional_atlas/ia_*.R`, called from `scripts/71_build_institutional_atlas.R`. Programs are tagged to `tech|stage` cells (stages Extraction, Refining, Components, Assembly, Deployment, Recovery, All), and often to a finer `node_id`.

| Export (under `outputs/institutional_atlas/`) | Contents | Vintage |
|---|---|---|
| `exports/pam_institutional_export.json` | 151 programs, 17-row PAM code crosswalk, 4 usage rules; schema `neis-institutional-atlas-pam/0.1.0` | as_of 2026-12-13 |
| `exports/sector_roadmap_export.json` | programs, institutions, authorities, committees by cell | same build |
| `tables/v02_financial_positions.csv` | 45 rows: caps, balances, budget lines by institution | budget data at 2025-09-30 |
| `tables/program_registry_funding.csv` | 143 funding rows with period and measure type | same build |
| `tables/program_fiscal_attribution.csv` | 4,545 observed or allocated fiscal rows | FY2018 to FY2026, plus projections |
| `tables/program_sector_node_all.csv` | program to cell to node, with coverage basis | same build |
| `atlas_bundle.json` | all registries for the Explorer | same build |

All are tracked in git (73 files across `exports`, `tables`, `queries`). The PAM export last changed in commit `66722f08` (2026-12-21), but its as_of date is still 2026-12-13.

**Who depends on the PAM export.** Only its generator, `tests/testthat/test-institutional-atlas.R` and `docs/institutional_atlas/EXPORT_SPECIFICATIONS.md`. No PAM script, function or config mentions it.

**How it is made.** `ia_pam_export()`, `R/institutional_atlas/ia_export.R:11-58`, called near `scripts/71_build_institutional_atlas.R:134-141`. The crosswalk comes from `external_ids.pam_code` in `institutions.yml`.

| Field | Rule in the code | What that means |
|---|---|---|
| `existing_statutory_authority` | "yes" if any linked authority, of any relation, is in force (:23-25) | "Some related law is live", not "this program can sign a deal" |
| `appropriation_status` | from funding measure types (:26-30) | "recorded" means an amount was once recorded, not that money remains |
| `eligible_cells` | rows with a blank `tech` are dropped (:40) | critical-minerals programs without a technology tag lose their cells |
| `export_status` | "reviewed" only if a researcher verified it (:48) | 0 of 151 |

**Not in the export.** Funding amounts, program end dates, contract-length and loan-share limits, eligibility text, geographic restrictions, legal conflict flags, committees, node ids and review-queue ids. `EXPORT_SPECIFICATIONS.md` says the PAM authority enum, prerequisites and start limits are deliberately not exported and need NEIS legal review.

## 3. The 39 battery programs

Authority is the export's own field. Cells are Batteries stages: Ext, Ref, Comp, Asm, Dep, Rec, All. "ai" marks records that are `ai_extracted`; the other 32 are `source_checked`. None is researcher-verified.

### Could finance or support PAM's stages

| Program | Status | Authority | Cells | Limits that matter |
|---|---|---|---|---|
| US-IRC-45X | active | yes, 26 U.S.C. 45X | Ref Comp Asm | US production only. Cells, modules and electrode materials 75/50/25% in 2030/31/32, then 0. Critical minerals 75/50/25% in 2031/32/33, then 0 |
| US-FEOC-45X-BATT | active | yes | Ref Comp Asm Dep | Condition on 45X and 48E, not money. Percentages not in the Atlas |
| US-DPA-T3-MATERIALS | active | yes, 50 U.S.C. 4531-4534 | Ext Ref | Law ends 2027-09-30. Contracts up to 10 years (50 U.S.C. 4533(b)). Works only with money appropriated in advance. Domestic only |
| US-DOD-OSC-LOANS | active | yes, 10 U.S.C. 149 | All | New loans end 2028-10-01. Direct loans need at least 80% non-federal capital |
| US-DOE-LPO-1706 | active | yes, 42 U.S.C. 16517 | Dep (minerals rows dropped) | To 2028-09-30. Processing and refining for energy and critical minerals |
| US-BIL-BATTERY-GRANTS | active | yes, IIJA 40207 | Ref Comp Asm Rec All | Domestic. Authorization period ended 2026-09-30; money available until expended |
| US-DOE-OFFICE-CRITICAL-MINERALS | active | yes | Ref All | Office, funding not recorded |
| US-EXIM-GENERAL, US-EXIM-CTEP | active | yes | All | Charter ends 2026-12-31. Domestic loans need an export link of 15% or 25% |
| US-EXIM-SCRI | active | yes | Asm (indirect) | Charter ends 2026-12-31. Foreign minerals tied to US manufacturers. No transaction found |
| US-USG-EQUITY-MINERALS (ai) | active | yes | Ext | Equity stakes. Funding not recorded |
| US-ARC-POWER | active | unknown | Comp | Workforce grants for coal communities, up to $65m in the FY2026 round. No authority linked |
| US-NSF-ENGINES | active | yes | All | Research clusters |
| US-48C-ALLOCATIONS | funding_exhausted | yes | Ref Comp Asm Rec All | $10bn cap fully allocated; revoked amounts cannot be reused |
| US-DOE-2026-BATTERY-MATERIALS-GRANTS | closed_to_new_awards | yes | Ref Comp Asm Rec | Third round: $500m, seven selections, 2026-08-20 |
| US-DOE-ATVM | active_legacy_only | yes | Comp Asm | Loan subsidy repealed. FY2026 administration money only |
| US-DOE-LOANS-BATT | active_legacy_only | yes | Ext Ref Comp Asm | Past loans, many being restructured |
| US-DOE-MFG-GRANTS-OTHER | unknown | yes, IIJA 40209 | All | $750m original money |
| US-IRA-DPA-30001 | active_legacy_only | yes in the export; the IRA money expired 2024-09-30 | Ext | No new awards |
| US-STATE-BATTERY-INCENTIVES (ai) | unknown | unknown | Comp | About 20 plants, $4.36bn, 10 states. One-off deals, not a national tool |
| US-IRC-30D | terminated | lapsed | Ext Ref Comp Rec | Ended |

### Trade measures, demand-side and other

| Program | Status | Authority | Cells |
|---|---|---|---|
| US-301-CHINA-BATT | active | yes | Ext Comp Asm |
| US-301-CHINA-EV-MAGNETS | active | yes | Ext (cobalt ores) |
| US-AUTO-232 | active | yes | Asm |
| US-232-ALUMINIUM | active | yes | Comp (foil) |
| US-ADCVD-ALUMINIUM-FOIL | active | yes | Comp (potential applicability only) |
| US-ADCVD-EMD | active | yes | Ref (manganese dioxide) |
| US-FORCED-LABOUR-EXCLUSIONS | active | yes | Ref Comp |
| US-BIS-BLACKMASS-EXPORTS | active, to 2027-08-27 | yes | Rec |
| US-NDAA-FY26-BATTERY-FEOC | unknown | yes, 10 U.S.C. 4865 | Comp Asm; DoD buying ban phased in 2028 to 2031 |
| US-IRC-48E | active | yes | Comp Dep |
| US-FERC-INTERCONNECTION (ai) | active | yes | Dep |
| US-RURAL-TRIBAL-ENERGY-FINANCE (ai) | active | yes | Dep |
| US-RUS-NEW-ERA | unknown | yes | Dep |
| US-CA-SGIP | active | unknown | Dep |
| US-BPS-EQUIPMENT-EO | unknown | unknown | Dep |
| US-DOE-STORAGE-RDD (ai) | unknown | unknown | Comp Dep |
| US-DOE-VTO-RDD (ai) | unknown | unknown | Comp |
| US-DOE-BATTERY-WORKFORCE (ai) | unknown | unknown | All |

### Relevant to PAM but missed by a Batteries filter

| Program | Cells in the export | Why it matters |
|---|---|---|
| US-NDS-ACQUISITIONS | none | The only stockpile program. Its registry row has node `lithium-chemicals`, stage Refining, blank `tech` |
| US-DFC-FINANCE | `All\|All` | The only allied-plant finance program |
| US-EXIM-VAULT | `Electric Grid\|All` | Up to $10bn minerals reserve finance, approved 2026-02-02 |
| US-DOD-MP-PRICE-FLOOR (ai) | EV, Wind | Only US price-floor precedent. "Authorities used" marked not checked |
| US-DOW-SERRA-VERDE-OFFTAKE (ai) | EV, Wind | Only foreign 15-year offtake precedent. Authority unknown |
| US-DOD-REE-MAGNETS (ai) | EV, Wind | Only program carrying the $5bn Industrial Base Fund money |
| US-232-PROGRAM, US-DPA-DETERMINATIONS | `All\|All` plus non-battery cells | Processed critical minerals 232 (no duty imposed); DPA findings |

## 4. Institution codes

| PAM code | In crosswalk | Atlas institution | Program | Note |
|---|---|---|---|---|
| DOE_LPO | yes | `doe_lpo` | US-DOE-LPO-1706, US-DOE-ATVM, US-DOE-LOANS-BATT | PAM uses it for cells, but its own authority text names an OSC loan, which belongs to `dod_osc` |
| DOD_IBF | **no** | nearest is `dod_ibp` (INFERENCE) | none | The $3.3bn and $5bn provisions are in `legislation.yml` as `hr1-119:s20004b` and `hr1-119:s20004c`. Provision `s1071-119:s867` proposes the id `dod_industrial_base_fund_10usc4817` |
| DLA | **no** | `dla_sm` | US-NDS-ACQUISITIONS | The crosswalk spells it `DLA_SM` |
| DOD_DPA | yes | `dod_dpa_t3` | US-DPA-T3-MATERIALS | |
| DOS_DFC | yes | `dfc` | US-DFC-FINANCE | DFC is not part of the State Department; the code is only a label |

`DOD_OSC` to `dod_osc` is in the crosswalk but the battery model never uses it, although every "loan" option there is described as an OSC loan. The export has no PAM code for EXIM or CBP.

Graphite is a special case: `scripts/61_build_portfolio_battery_chain.R:246-247` moves domestic graphite options from `DOE_LPO` to `DOD_IBF`, while their label still says "DOE loan" (`config/portfolio/pilot_us/graphite_plants.yml:61`).

## 5. Money, by measure type

These types must not be added together. Figures are from `tables/v02_financial_positions.csv` and `programs.yml` unless stated.

| Source of money | Closest thing to money still available | Appropriated | Ceiling (not money) |
|---|---|---|---|
| DPA Purchases, 097-0360 | $1,705m unobligated at 2025-09-30, all sectors | FY2025 $463m + $1,000m (to 2027-09-30); FY2026 $321.9m | none |
| OSC, 097-0362 | $1,667m unobligated at 2025-09-30, but the budget expected FY2026 to use $1,760m and leave $7m | $500m minerals + $1,000m general, to 2029-09-30; $97.8m FY2026 | up to $100bn of loan principal for each of the two appropriations |
| Industrial Base Fund | **not recorded** | $5bn minerals + $3.3bn grants and purchase commitments, to 2029-09-30, all sectors | none |
| Stockpile fund, 097-4555 | **not recorded** | $2bn to 2029-09-30; $5.7m FY2026 | $1,003.5m authorized FY2023-32, not appropriated |
| DOE 1706 | loan limitation, not cash | $1bn to 2028-09-30 | $250bn commitments |
| DOE battery grants, 40207 | **not recorded** | $6bn over FY2022-26 | none |
| DFC | $162.9bn left under its exposure limit | $983.25m FY2026 gross, $547.45m net | $205bn exposure |
| EXIM | $100.2bn headroom (analyst calculation), only while the charter is in force | $20m program budget | $135bn |
| 48C | zero | not applicable | $10bn, used |
| 45X | no cap | none needed | none |

**Not available funding, although the Atlas holds the numbers:**

- principal and exposure ceilings: OSC $100bn, 1706 $250bn, DFC $205bn, EXIM $135bn;
- authorizations without appropriation: stockpile $1,003.5m, DFC equity $5bn;
- tax estimates: 45X $30.6bn over FY2022-31 (made before P.L. 119-21) and $30.1bn over FY2026-35;
- past spending: battery grants $4,684.6m obligated and $613.5m paid across all technologies, of which $2,576.5m and $337.4m are tagged to batteries; DPA account $4,159.4m over FY2018-25, of which $83.2m is tagged to batteries; $21.8bn of past DOE battery loans;
- FY2027 requests: DPA $477.3m plus a $29,954m legislative proposal, OSC $20bn, Title 17 $30bn.

**Rows that would double count.** A $2,069.8m line (PM0020) appears on three DOE grant programs, flagged `shared`. 45X outlays also appear on US-IRC-6417-6418. EXIM Vault shows $18.2bn of loan principal against a $10bn approval; two FY2026 award rows look like one deal booked twice (INFERENCE). $8,190m of it is tagged to Batteries from an assumed mineral mix, so a Batteries filter on this table picks it up.

## 6. Who could deliver each PAM policy family today

| Family (PAM label) | Could deliver today, on the Atlas record | Cannot, or not shown | New law or money needed |
|---|---|---|---|
| (a) Loan + 15-year CfD, US materials (existing) | Price support: DPA Title III to 2027-09-30, and Industrial Base Fund purchase commitments with money to 2029-09-30. Loan: OSC to 2028-10-01 | A 15-year term under DPA, which is capped at 10 years. LFP: iron and phosphate are not named in the 2022 determination. A 70% loan, if the 80% non-federal rule applies to it | A longer DPA term; DPA renewal past 2027-09-30; new appropriations for later projects |
| (b) CfD for cells (incremental) | No program does this | DOE LPO has no price-contract power on record | Yes for commercial volumes. Whether 10 U.S.C. 4817(g), which lists batteries, covers defence volumes is a legal question |
| (c) 45X, as enacted or extended | As enacted: Treasury and IRS, no appropriation, subject to the foreign-content test | Extension or restored rates | An amendment to 26 U.S.C. 45X(b)(3), through Ways and Means and Finance. No bill found in the Atlas |
| (d) Capital grant | DOE 40207 and 40209 from remaining money; DPA Title III; Industrial Base Fund | 48C: cap used, needs Congress | Appropriations for new DOE rounds after FY2026; possible reauthorization (IAQ-0060) |
| (e) Loan alone | OSC; DOE 1706 may fit lithium and graphite processing; EXIM until 2026-12-31 with an export link | ATVM: no subsidy left. 1706 for cathode and cells: unclear | More OSC subsidy if FY2026 went as budgeted |
| (f) Offtake from allied plants (existing, DPA) | Stockpile purchases abroad; EXIM supply-chain loans until 2026-12-31; DFC finance | **DPA as labelled.** Its purpose is domestic capability, the program is `domestic_only`, and the domestic-source definition was not read | Probably new authority for commercial cathode and cell offtake |
| (g) Co-funded allied plant (incremental, DFC) | DFC loans and equity to 2031-12-31 | A DFC price contract. Korea, Japan and Canada also face high-income limits: certification, 25% of project cost, 10% of the cap in total | New authority for the price-contract part |
| (h) Stockpile (existing, DLA) | DLA, from the $2bn to 2029-09-30 | Anode graphite as a listed shortfall material is not shown; only iso-molded graphite is named | New appropriation after 2029-09-30, or sooner if the balance is spent |
| (i) Tariffs | President and USTR under 301, Commerce under 232. No appropriation | Nothing in force for cathode, precursor, lithium chemicals or synthetic graphite in the China 301 record | None, but procedure: a 232 case takes up to 270 days plus 90 for a decision |

### PAM labels the Atlas does not support

1. **Allied offtake as "existing" under DPA Title III.** Evidence above. PAM's own research file `current_law.md:119` also says commercial-volume offtake needs new authority.
2. **15-year materials contracts as "existing" under DPA.** The Atlas records a 10-year limit (`authorities.yml:829`). The waiver it describes covers 4533(a)(1)-(6), not this limit. The graphite price floor in PAM already uses 10 years.
3. **`DOE_LPO` for cells.** The loan named is an OSC loan, and LPO has no price-contract power on record.
4. **"Existing" with no end date.** At `eed175df`, `R/portfolio/pm_scenario.R:95` compares only the authority level, not the year. Uncommitted edits seen in this worktree on 2026-12-22 add an optional whole-year field, `authority_ends`, applied only to "existing" options and only when a scenario sets `enforce_end_dates`. This audit did not test them.
5. **Loan terms.** PAM uses a 70% loan share (73.3% for graphite) and a 7.8% subsidy rate. The Atlas records an 80% non-federal rule for OSC direct loans, and OSC subsidy rates of 13.64% (FY2025) and 9.97% (FY2026 estimate).

"Incremental" for cell contracts and for the allied-plant price contract is consistent with the Atlas.

### Timing

| Authority or money | Ends | PAM projects it could still reach |
|---|---|---|
| EXIM charter | 2026-12-31; no enacted extension found | none, unless extended |
| DPA Title III | 2027-09-30 | first wave only (start 2027) |
| DOE 1706 | 2028-09-30 | first wave |
| OSC new loans | 2028-10-01 | first wave |
| Industrial Base Fund and stockpile money | 2029-09-30 | first wave; LFP cell follow-on (2029) only if signed in time and if cells qualify |
| DFC | 2031-12-31 | first wave and most follow-on projects (2030 to 2031) |
| 45X | cells and electrode materials after 2032; critical minerals after 2033 | value depends on first production year; PAM already models this |

PAM follow-on waves start in 2030 (LFP cells 2029), late allied graphite offtake in 2031, and the last start year is 2033.

**DPA date risk.** The Atlas records the extension to 2027-09-30 from H.R. 1520, signed 2026-12-12 according to the White House, with no public law number. The previous end date was 2026-12-11, so a short lapse may exist (`authorities.yml:848-851`, IAQ-0009). A longer gap ran from 2025-09-30 to 2025-11-12. Three other Atlas records still say the status is unconfirmed.

## 7. Delivery constraints

| Body | Staff, FY2025 actual | Other limits on record |
|---|---|---|
| DOE LPO (renamed Office of Energy Dominance Financing) | 243; FY2026 estimate 105; FY2027 140 | restructuring more than $83bn of a $104bn portfolio |
| DFC | 694; FY2026 estimate 538 | 15-day notice for some high-income countries |
| EXIM | 324; FY2026 estimate 390 | board quorum of 3, with three members listed in March 2026 |
| OSC, DPA office, Industrial Base Policy, DLA, DOE MESC | not recorded | OSC website limit of $150m per project; DPA needs 30-day notice and an Act of Congress above $50m per shortfall, unless waived in a national emergency or by the President |

- PAM's OSC-style loans range from $293m (natural graphite) to $1,890m (NMC cells). All are above the $150m website limit, which is administrative rather than statutory. The first OSC loan was in August 2025, and a $400m conditional commitment is also on record, so the limit is not absolute.
- PAM limits starts only for `DOE_LPO` and `DOD_IBF` (4 each). `DLA`, `DOD_DPA`, `DOS_DFC` and OSC have no limit.
- DLA cancelled its lithium carbonate tender (up to $300m) on 2026-08-03 with no award, and a cobalt tender in October 2025. No FY2026 materials plan was published.
- China 301 rates on record: EV cells 25% from 2024-09-27; other lithium-ion cells and natural graphite 25% from 2026-01-01.
- DoD buying rules create demand for non-Chinese cells: no money for six named Chinese makers from 2027-10-01, and 10 U.S.C. 4865 from 2028 to 2031.
- Committees are in `data/institutional_atlas/crosswalks/authority_committee.csv` for the 119th Congress only. The 120th starts 2027-01-03. FY2027 funding runs on a continuing resolution to 2027-03-19.

## 8. Stage mapping

The export gives `tech|stage`. PAM's stages separate only at node level, in `data/institutional_atlas/crosswalks/program_sector_node.csv`.

| PAM stage | Atlas cell | Atlas node | Relation |
|---|---|---|---|
| US_LI_CHEM | Batteries\|Refining | `lithium-chemicals` | broader in the export, exact at node |
| US_PCAM | Batteries\|Refining | `cathode-materials-and-precursors` | broader; shared with both cathode stages |
| US_CAM_NMC | Batteries\|Refining | same | broader; no chemistry split |
| US_CAM_LFP | Batteries\|Refining | same | broader; no chemistry split |
| US_GRAPHITE | Batteries\|Refining | `synthetic-graphite-anode-grade` | partial; natural graphite is under Extraction |
| US_CELLS_NMC | Batteries\|Assembly and Batteries\|Components | `li-ion-cells-and-packs` | broader; filed under two stages |
| US_CELLS_LFP | same | same | broader; filed under two stages |
| Mining (not modelled) | Batteries\|Extraction | `lithium-minerals`, `natural-graphite`, `cobalt-ores` | broader |
| Electrolyte, separators, foil (not modelled) | Batteries\|Components | `battery-materials-foil-electrolyte`, `accumulator-parts-and-separators` | partial |
| Packs (not modelled) | Batteries\|Assembly | `li-ion-cells-and-packs` | broader; not separated from cells |
| Recycling (not modelled) | Batteries\|Recovery | `battery-recycling-feed` | broader in the export, close at node |

Many program rows have no node, including OSC, the DOE grants (Refining and Components) and part of DPA, so a node-only join would drop them.

## 9. Faults that affect the integration

| # | Fault | Where | Effect |
|---|---|---|---|
| 1 | Blank-`tech` rows dropped | `ia_export.R:40` | Stockpile program has no cells; 1706 minerals eligibility lost |
| 2 | Authority is "yes" if any linked law is live | `ia_export.R:23-25` | "Yes" for 48C (exhausted), ATVM and past DOE loans (legacy), IRA DPA money (expired) |
| 3 | Limits, end dates and amounts not exported | `ia_export.R:33-49` | 10-year DPA limit, OSC 80% rule and balances never reach PAM |
| 4 | No Industrial Base Fund authority or program | `authorities.yml`, `programs.yml` | PAM's main materials institution has no Atlas backing; its $5bn sits on a magnets program |
| 5 | `DOD_IBF` and `DLA` not in the crosswalk | `institutions.yml` `external_ids` | A join on codes silently drops materials contracts and stockpiles |
| 6 | DPA program lists only grants | `US-DPA-T3-MATERIALS`, `programs.yml:5001` | Hides the offtake, price-floor and loan powers of its authority |
| 7 | Cells filed under two stages | node crosswalk | A one-stage join misses either 45X or the loan and tariff records |
| 8 | DPA extension described three ways | `authorities.yml:848-851`; account 097-0360 note; `dod_dpa_t3` limitations and IAQ-0027 | Different answers depending on the file read |
| 9 | Same authority listed twice on six battery programs, once as `establishes` and once as `amends` or `terminates` | `authorities[]` in the PAM export | Counting rows overstates the number of laws; use distinct ids |
| 10 | Section 1706 held twice | `epact05_t17_1706`, `energy_dominance_financing_obbba` | Possible double listing |
| 11 | EXIM Vault principal $18.2bn against $10bn approved | `program_fiscal_attribution.csv` | Overstates finance |
| 12 | PAM codes: cells to `DOE_LPO`, graphite loans to `DOD_IBF`, OSC never coded | `battery_chain.yml:206-210`; `scripts/61:246-247` | Start limits and institution totals attach to the wrong body |
| 13 | PAM authority has no dates at `eed175df` (uncommitted edits add `authority_ends`; see section 6) | `pm_scenario.R:95` | "Existing" options available in 2030-33 under laws that end earlier |

Known gaps in Atlas coverage: the 2026 forced-labour and excess-capacity 301 actions appear only in a note on the authority; the 45X foreign-content percentages are absent; the Sila OSC conditional loan ($1.4bn, August 2026, in PAM research) is absent. PAM research and the Atlas also disagree on DOE battery rounds: PAM says none are expected, the Atlas records one on 2026-08-20.

## 10. Do not consume without review

- `existing_statutory_authority` as a pass or fail test.
- `appropriation_status: recorded` as evidence of remaining money.
- `ai_extracted` records, especially the MP Materials price floor, the Serra Verde offtake, equity stakes and state incentives.
- Any row in section 5's "not available funding" list as a budget cap.
- Any row flagged `shared`, when summing across programs.
- Records with open priority-1 review items (IAQ-0005 to IAQ-0047). The queue holds 351 items.
- PAM's `EV-INST-*` evidence rows, which describe themselves as a provisional desk assessment not validated by legal experts.

## 11. Verified and inferred

**Checked directly in files:** program counts and statuses; export fields and rules; crosswalk contents; absence of a PAM reader; funding figures as recorded; PAM authority block, loan terms and start years; node coding.

**Inferred:** `dod_ibp` as the home of the Industrial Base Fund; the EXIM double booking; that the OSC 80% rule conflicts with a 70% loan share; that commercial cathode and cell offtake abroad needs new authority; the family verdicts in section 6.

**Not done:** no statute or budget source was opened, and no build or test was run.

## 12. Open questions

1. Did DPA authority lapse on 2026-12-11/12, and what is the public law number of the extension?
2. Will EXIM's charter be extended past 2026-12-31?
3. What is unobligated now in the Industrial Base Fund, the stockpile fund and DOE 40207?
4. Does the Industrial Base Fund allow 15-year price contracts, and does it cover battery cells? Who manages it?
5. How does the OSC 80% non-federal rule apply to a plant with 70% debt?
6. Did OSC use its subsidy in FY2026 as budgeted?
7. Do DPA domestic-source rules admit Korean, Japanese or Chilean suppliers?
8. Does the 2022 DPA determination reach LFP cathode?
9. Is anode-grade graphite a stockpile shortfall material?
10. Which authority was used for the MP Materials and Serra Verde contracts?
11. On what terms could DFC co-fund a plant in Korea, Japan or Canada?
