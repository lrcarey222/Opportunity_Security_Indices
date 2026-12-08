# Australian subsidy ledger: methodology (draft, 2026-11-29)

Puts Australian federal support for energy and critical-minerals industries on a common subsidy-value basis, by NIPO
technology x six-stage cell and instrument, so it can be compared with the US federal spending tracker
(`docs/federal-spending-tracker-methodology.md`), with other countries' ledgers, and with the Industrial Policy
Strength records (`data/reference/industrial_policy/aus/records.yml`, linked by `policy_id`).

## 1. Method: CEEPR RC-2026-10

The valuation follows Berit and Reese, "Apples-to-Apples: Comparing Government Subsidies for Clean Manufacturing
Reveals the Scale of China's Lead" (MIT CEEPR Research Commentary RC-2026-10, November 2026), which compares the
subsidy value of clean-manufacturing support in the US, Europe, Canada, Australia and China using the Clean Investment
Monitor:

- **Grants and tax benefits count at full value; loans, notes, guarantees and equity count only at their below-market
  part** (face value x a published or derived subsidy ratio). Equity bought at the market price counts at zero.
- **When support counts:** grants at the award decision, financing when it becomes binding; production- or
  revenue-contingent contracts at what had been paid (not the ceiling). Announcements, letters of support, conditional
  approvals and cancelled awards are not counted. The latest amendment governs the amount.
- **Federal support only** (CEEPR excludes state support for Australia).
- **2024 US dollars:** AUD converted at the annual average rate (FRED AEXUSAL; CEEPR uses IMF annual averages) and
  deflated with the BEA nonresidential fixed investment price deflator (FRED A008RD3Q086SBEA), averaged to years and
  rebased to 2024.

Two departures, both so the ledger serves our wider questions:
- **Scope.** CEEPR covers manufacturing for batteries, EVs, rare earths and magnets, and wind. The ledger covers all
  NIPO technologies and all six stages, including deployment, grid, hydrogen and fossil fuels. `cim_group` marks the
  records in CEEPR's scope (battery, ev, rare_earth, wind), so the comparison can always be rebuilt.
- **R&D** is kept, as `rd_grant_mission`, but never counted in CEEPR-scope totals.

## 2. Sources

| Source | What | How |
|---|---|---|
| GrantConnect (grants.gov.au), Grant Award List | All federal grant awards, current value after variations | `scripts/50`: one "Download Results" xlsx per category (Environment, Energy and Resources; Industry; Science and Technology; Transport and Infrastructure) and approval year 2018-2025: 34,743 awards |
| GrantConnect award pages | Programme, GO title, purpose, approval date | `scripts/50`: pages for awards matching `config/aus_subsidies/grant_detail_filter.csv` (energy and minerals keywords, at least AUD 100k: 98% of the matched value) plus the largest award of each grant opportunity (its title then labels the others) |
| ARENA project list (arena.gov.au WordPress API) | 834 projects with ARENA funding, programme, technology, lead organisation, start date | `scripts/50`; the year is the project start (ARENA publishes no approval date); duplicates dropped on title + amount; Hydrogen Headstart ceilings dropped (paid amounts are in `contract_payments.csv`); GrantConnect copies of ARENA awards dropped |
| Financing agencies | EFA, NAIF, NRFC and CEFC commitments 2018-2026 with status, face value, sources | `config/aus_subsidies/financing_commitments.csv` (curated from annual reports and agency releases, 2026-11-29) |
| Contingent contracts | Capacity Investment Scheme, Hydrogen Headstart, production tax incentives | `config/aus_subsidies/contract_payments.csv`: paid amounts (nil or unpublished through 2025) with ceilings for reference |
| FRED | AUD/USD and the deflator | `scripts/50` |

## 3. Subsidy ratios (`config/aus_subsidies/subsidy_ratios.csv`, record ratios in `financing_commitments.csv`)

| Agency and instrument | Ratio | Basis |
|---|---|---|
| Grants, paid production contracts, tax incentives | 100% | CEEPR |
| EFA National Interest Account loans (Critical Minerals Facility) | 1.1% | Initial valuation adjustment in EFA's accounts (AR 2022-23 Note 8: A$12.6m on A$1,147.2m), as CEEPR. Caveat: those loans were the Digicel Pacific loans; EFA's 2025-26 concession loan discount expense (A$11.1m) against Iluka's A$415.9m drawdown suggests about 2.7% for the critical-minerals loans (verify) |
| EFA Commercial Account loans and guarantees | 0% | Market terms |
| NAIF loans | 18% | Department of Infrastructure 2024-25 concessional loan discount expense A$88.9m / A$495m of NAIF loans closed that year, as CEEPR (verify column alignment) |
| NRFC Arafura convertible note | 13.4% | CEEPR's estimate (Deese, Khan and Reese method); not in NRFC accounts to FY2024-25. Counted in 2025 as CEEPR does, although documents were executed in May 2026 subject to final investment decision |
| NRFC other loans | 13.4% placeholder | No published valuation (verify) |
| Equity bought at the market price (NRFC, CEFC) | 0% | CEEPR rule; CEFC books no concessional charge on equity |
| CEFC Rewiring the Nation loans committed in FY2023-24 | 63% | CEFC concessional loan charge, Rewiring the Nation fund 444.2 / commitments 710 (A$m; AR 2023-24 Fig. 21) |
| CEFC Rewiring the Nation loans committed in FY2024-25 (HumeLink, Central-West Orana, VNI West) | 5% | Gross FY2024-25 charge 141.0 / Rewiring the Nation commitments about 2,825 (A$m; verify) |
| CEFC Marinus Link (financial close 26 Aug 2025) | 74% | CEFC expects about A$2.8bn of concessional charge on A$3.8bn (AR 2024-25 Note 1.5) |
| CEFC other loans | 0.6% | Concessional charge under 1% of commitments FY2019-FY2023 (0.24-0.96%; AR Note 2.1C) |

## 4. Classification (`scripts/utils/as_config/gen_rules.py` writes `program_rules.csv` and `tech_rules.csv`)

Two first-match rule tables (Perl, case-insensitive):
- **Programme rules** set the archetype and a default cells string, and can force the cells (community-infrastructure
  programmes whose solar panels are incidental stay out; hydrogen hubs are hydrogen deployment whatever the award text
  says). Matched on GO ID, programme, recipient, activity and agency. Research institutions and CRCs are R&D.
- **Technology rules** set the cells and the CEEPR group from the award text (activity, purpose, programme) and
  recipient. Order matters: exclusions (Battery Point, Magnetic Island, X-ray cathodes), exploration and sensing, rare
  earths, named non-battery minerals, EV charging and vehicles, solar recycling and manufacturing, battery active
  materials, cells and recycling, battery-mineral chemicals (general mineral processing, outside CEEPR's battery
  scope), then hydrogen, grid, industry, fossil fuels and ARENA's technology labels as fallbacks.

Cell conventions follow the US tracker and the policy records: rare-earth separation and metals are EV and wind
Refining, magnets EV and wind Components; lithium, nickel and cobalt chemicals and electrode active materials are
Batteries Refining, foils and separators Components, cells and packs Assembly; aluminium and alumina are Electric Grid
Refining (conductor metal). Vanadium electrolyte and flow batteries are reported as `battery_flow`, beside CEEPR's
battery group. Unmatched GrantConnect awards are out of scope (the pull covers whole categories);
`aus_grants_unmatched.csv` lists energy-keyword awards over AUD 100k that no rule matched, for review.

## 5. Results (2018-2025, 2024 USD)

See `data/processed/aus_subsidies/` (`aus_subsidy_cells.csv`, `aus_subsidy_cim.csv`, `aus_subsidy_policy.csv`).
All technologies and stages (in and adjacent scope), 2018-2025:

| Source | Face value | Subsidy value |
|---|---|---|
| GrantConnect grants | USD 2.99bn | USD 2.99bn |
| ARENA grants | USD 1.50bn | USD 1.50bn |
| Loans (EFA, NAIF, NRFC, CEFC) | USD 9.51bn | USD 2.39bn |
| Equity, notes, guarantees | USD 0.30bn | USD 0.02bn |
| Production and revenue contracts (paid) | 0 | 0 |
| **Total** | **USD 14.29bn** | **USD 6.90bn** |

- CEFC accounts for USD 2.15bn of the USD 2.39bn of loan subsidy, almost all of it Rewiring the Nation: Marinus Link
  alone is USD 1.79bn (74% of A$3.8bn, 2025). Without Marinus Link, 2025 would look like 2024 (about USD 0.7bn of
  grant and loan subsidy).
- R&D (CRCs, universities, CSIRO, ARENA research rounds) is USD 0.54bn of the grant total.
- By technology (subsidy value): Electric Grid USD 2.6bn, Batteries 0.9bn, Green Hydrogen 0.8bn, Industrial
  decarbonisation 0.7bn, Solar 0.5bn, Oil 0.5bn (refinery upgrades, the production payment and diesel storage).

**Against CEEPR (battery, EV and rare-earth manufacturing; R&D excluded):**

| | This ledger | CEEPR RC-2026-10 |
|---|---|---|
| Rare earths | USD 95m (grants 65, financing 31) | USD 91m (financing about USD 30m) |
| Batteries (lithium-ion materials, cells, recycling) | USD 68m (GrantConnect 41, ARENA 27) | not given separately |
| EVs | USD 4m | not given |
| Total | USD 167m, grants 82% | "about USD 0.1bn", grants 78% (with financing of about USD 30m this implies about USD 135m) |
| Vanadium flow batteries (reported beside) | USD 49m | probably excluded |

The financing and rare-earth figures reproduce CEEPR's. The battery gap is mostly ARENA demonstration plants (VSPC
cathode powder, AnteoTech silicon anodes, Li-S Energy cells), which CEEPR counts only when the plant is meant to make
commercial products.

## 6. Limitations

- GrantConnect values are current values; the approval year comes from award pages where fetched, else from the
  approval-year search. Small awards without a page are classified on activity and recipient only.
- ARENA counts at project start (no approval date) and at ARENA's committed funding, not payments.
- Ratios for CEFC Rewiring the Nation loans are fund-year averages, not loan-specific; Marinus Link's is CEFC's
  expectation, not yet a booked charge.
- State support (for example Queensland's battery and critical-minerals programmes, WA lithium support) is excluded,
  as in CEEPR; so are tariffs, the Safeguard Mechanism and other non-fiscal policy.
- Production tax incentives (critical minerals, hydrogen) start in 2027-28; Capacity Investment Scheme payments through
  2025 are not published and taken as nil.

## 7. Run

```
Rscript scripts/50_pull_aus_subsidies.R              # GrantConnect exports, award pages (about 2 h, resumable), ARENA, FRED
python -I scripts/utils/as_config/gen_rules.py config/aus_subsidies   # after editing the rules
Rscript scripts/51_build_aus_subsidies.R
```
Environment: `OPSI_AUS_RAW_DIR` (default `data/raw/aus_subsidies`), `OPSI_AUS_OUT_DIR` (default
`data/processed/aus_subsidies`). GrantConnect needs a browser-like user agent; FRED stalls R's default agent.
