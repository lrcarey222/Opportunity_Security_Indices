# Recommended corrections to the IPS Korea records and the Korea subsidy ledger (not applied)

Generated from `outputs/institutional_atlas/kor/tables/v02_ips_comparison.csv` and the research notes in
`data/institutional_atlas/kor/review_queue/batch_notes/`. The Industrial Policy Strength (IPS) scoring method,
`data/reference/industrial_policy/kor/records.yml` and the subsidy ledger are unchanged. These are leads for their
maintainers, found by AI agents and not verified by a researcher.

Verdicts: unsupported = no independent evidence found for the mapped cell; reclassified = supported on a different
basis or stage; too_broad = the mapping covers more than the evidence supports; outdated = true earlier but overtaken.

## Record-level points

- **KOR-DOMESTIC-PRODUCTION-TAX-CREDIT**: recorded as proposed and without electric vehicles. Act No. 22152 was
  promulgated on 22 December 2026 and applies to tax years from 1 January 2027. The decree with items and unit amounts
  was not found. The Act replaced articles 29 to 29-3 of the Restriction of Special Taxation Act.
- **KOR-RPS**: recorded as abolished from 1 January 2027. The amended Act (No. 21943) keeps the supply obligation article,
  and the ministry describes a phased end next to a new contract market.
- **KOR-POLICY-BANK-CABLES**: no official Korean source was found for the Korea Development Bank finance to Taihan Cable &
  Solution. The record rests on a commercial trade-policy database.
- **KOR-FUTURE-ENERGY-FUND**: recorded as December 2023 and USD 313.7 million. The official release gives an agreement on
  17 April 2024 and a KRW 9 trillion target by 2030, for renewable power plants only.
- **KOR-NUCLEAR-ECOSYSTEM**: recorded from August 2022 with USD 114.1 million of early orders. The loan scheme opened on
  29 January 2024. Neither the earlier date nor the early orders was found in an official source.
- **KOR-KNOC-UPSTREAM**: the April 2026 policy bank credit is recorded as upstream support. Official text describes crude oil
  supply, and the amount rests on press reports.
- **KOR-BATTERY-POLICY-FINANCE**: the January 2025 plan gives both KRW 5.9 trillion and KRW 6.0 trillion for 2024. The values
  are announced supply targets, not commitments or payments.
- **KOR-MINE-REHAB**: recorded plan years are 2021 to 2025; a press report gives 2022 to 2026. The plan was not found.
- **KOR-OIL-STOCKPILE**: about 207 days of cover is recorded; the ministry release says more than 210. Methods differ.
- **KOR-RE-CERTIFICATION**: the verification notice covers domestic and foreign manufacturers alike and has no rule
  limiting it to Korean modules or polysilicon.
- **KOR-H2-BIDDING-MARKET**: the 2025 clean hydrogen auction was cancelled on 17 October 2025.
- **KOR-KOGAS-LNG**: the equity shares abroad (Prelude, GLNG, Mozambique Area 4, LNG Canada) were not confirmed in an
  official source.

## Stage choices to settle

- Cathode materials: IPS has Components, the Atlas has Refining.
- Power cables: IPS has Assembly, the Atlas has Components.

## Cell-level verdicts needing review (40 of 97 mapped cells)

| IPS record | Tech | Stage | Verdict | Atlas basis | Review note |
|---|---|---|---|---|---|
| KOR-BASIC-PLAN-NUCLEAR | Nuclear | Assembly | unsupported |  | No separate evidence for the assembly stage in the published text. |
| KOR-BATTERY-POLICY-FINANCE | Electric Vehicles | Assembly | unsupported | explicit_targeting | The official plans set targets for batteries; the clean vehicle parts of the 2025 plan do not assign this finance to vehicle assembly. |
| KOR-BATTERY-POLICY-FINANCE | Electric Vehicles | Components | unsupported | explicit_targeting | The official plans set targets for batteries; the clean vehicle parts of the 2025 plan do not assign this finance to vehicle parts. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Batteries | Assembly | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Batteries | Components | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Solar | Assembly | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Solar | Components | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Wind | Assembly | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-DOMESTIC-PRODUCTION-TAX-CREDIT | Wind | Components | outdated | formal_eligibility | The record describes a proposal. The credit is now enacted; the Act names the field but leaves items, and so stages, to the decree. |
| KOR-EXPORT-FINANCE | Gas | Assembly | too_broad | formal_eligibility | The evidence read covers shipbuilders in general, not a named LNG carrier or floating LNG deal. |
| KOR-EXPORT-FINANCE | Nuclear | Assembly | too_broad | indirect_enabling | The Dukovany contract was signed in June 2025, but no KEXIM or K-SURE finance for it was found. |
| KOR-EXPORT-FINANCE | Nuclear | Components | reclassified | formal_eligibility | No official award record for this stage was found. |
| KOR-EXPORT-FINANCE | Wind | Components | reclassified | observed_use | A KEXIM loan to a cable maker for wind energy was found and is recorded at Electric Grid Components. The Taiwanese project finance was not checked. |
| KOR-FUTURE-ENERGY-FUND | Electric Grid | Deployment | unsupported |  | The official release describes renewable generation only; no grid investment found. |
| KOR-H2-BIDDING-MARKET | Coal | Deployment | outdated | observed_use | True for the 2024 round. Plants burning coal with clean hydrogen or ammonia may not take part in the 2026 clean auction. |
| KOR-K-ETS | Green Hydrogen | Deployment | unsupported | potential_applicability | The Act does not name hydrogen. The link is an economic effect of a carbon price, not a feature of the program. |
| KOR-KNOC-UPSTREAM | Gas | Extraction | unsupported | formal_eligibility | The official description of the 2026 credit concerns crude oil. No gas project was linked to it. The law allows support for overseas gas projects. |
| KOR-KNOC-UPSTREAM | Oil | Extraction | reclassified | explicit_targeting | The corporation has a statutory upstream mandate and a capital contribution for oil field development. The April 2026 credit named in the record was described as liquidity for crude purchases, recorded here at Refining. |
| KOR-MINERALS-SUPPLY | Wind | Refining | unsupported | explicit_targeting | The official releases discuss rare earths for magnets but do not name wind power as a target of the measures. |
| KOR-NATIONAL-GROWTH-FUND | Batteries | Components | reclassified | observed_use | The L&F Plus cathode loan is confirmed (KRW 220 billion in all; NEIS subsidy records put the fund share at 170 billion) and is recorded at Refining. |
| KOR-NATIONAL-GROWTH-FUND | Batteries | Extraction | too_broad | formal_eligibility | Critical-minerals suppliers are eligible, but no battery-mineral mining project was found and mineral projects were still under review. |
| KOR-NATIONAL-GROWTH-FUND | Electric Grid | Assembly | reclassified | observed_use | The LS Cable loan is recorded at Components (cable). A separate loan to a switchgear maker supports Assembly. |
| KOR-NATIONAL-GROWTH-FUND | Electric Vehicles | Extraction | too_broad | formal_eligibility | Magnet and copper projects are planned for 2027; none approved. |
| KOR-NATIONAL-GROWTH-FUND | Solar | Components | reclassified | observed_use | The solar case found is a power plant (Haenam), recorded at Deployment; no module or cell plant was found among approvals. |
| KOR-NUCLEAR-ECOSYSTEM | Nuclear | Assembly | unsupported |  | The scheme serves small and mid-sized suppliers; no separate evidence for assembly of reactors. |
| KOR-POLICY-BANK-CABLES | Electric Grid | Assembly | unsupported |  | No official source for the financing was found. The same plant is not repeated at the assembly stage. |
| KOR-POLICY-BANK-CABLES | Electric Grid | Components | unsupported |  | No official source for the financing was found. Cable is recorded at the components stage. |
| KOR-POLICY-BANK-CABLES | Wind | Components | reclassified | potential_applicability | Use of the cables in offshore wind is an inference. |
| KOR-POWER-GRID-SPECIAL-ACT | Electric Grid | Assembly | reclassified | indirect_enabling | The industry link found is the high-voltage direct current industry strategy, recorded at the components stage. |
| KOR-STRATEGIC-INDUSTRY-ACT | Electric Vehicles | Refining | unsupported | explicit_targeting | No vehicle-specific refining purpose was found; the complexes are designated for batteries. |
| KOR-STRATEGIC-TECH-TAX-CREDIT | Electric Vehicles | Assembly | too_broad | formal_eligibility | The annex names vehicle components and driving technology, not vehicle assembly. |
| KOR-STRATEGIC-TECH-TAX-CREDIT | Electric Vehicles | Refining | too_broad | formal_eligibility | No vehicle-specific refining item was found; mineral processing is listed under batteries. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Batteries | Components | too_broad | explicit_targeting | The win-win programme covers suppliers of battery makers without naming a stage. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Batteries | Extraction | too_broad | formal_eligibility | The Act allows overseas resource investment, but NEIS subsidy records show no completed overseas equity or overseas investment loan for critical minerals to October 2026. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Batteries | Recovery | unsupported |  | No official award record for this stage was found. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Electric Vehicles | Components | unsupported |  | No official award record for this stage was found. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Electric Vehicles | Extraction | unsupported |  | No official award record for this stage was found. |
| KOR-SUPPLY-CHAIN-STABILIZATION-FUND | Electric Vehicles | Refining | unsupported |  | No official award record for this stage was found. |
| KOR-TECH-PROTECTION-ACT | Batteries | Components | reclassified | explicit_targeting | The listed battery material technology is high-nickel cathode and precursor, recorded at Refining with direct reach. |
| KOR-WIND-SOLAR-AUCTIONS | Wind | Assembly | unsupported |  | The releases read name foundations, cables, installation and operation as domestic content and state that turbines are the exception in the selected projects. No separate evidence for turbine assembly. |
