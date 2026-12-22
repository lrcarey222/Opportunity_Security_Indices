# Batch r2_programs: notes (2026-12-20)

## What was written

- `programs.yml`: 9 new Atlas programs (program_origin atlas): AUS-MODERN-MANUFACTURING-INITIATIVE, AUS-ENTREPRENEURS-PROGRAMME,
  AUS-UNGI, AUS-CCUS-HUBS, AUS-CRITICAL-MINERALS-RD-HUB, AUS-INTL-PARTNERSHIPS-CRITICAL-MINERALS, AUS-ECONOMIC-ACCELERATOR,
  AUS-CRC, AUS-ACCU-SCHEME. Each has the three snapshots (2021-01-01, 2024-01-01, 2026-12-20).
- Crosswalk fragments (canonical headers): `program_authority.csv` (10), `program_instrument.csv` (15),
  `program_budget_account.csv` (6), `program_appropriations.csv` (6), `institution_program_role.csv` (37),
  `program_sector_node.csv` (58, of which 45 are ledger observed_use rows).
- `sources.csv`: 15 new sources. No new id equals an authority, program or institution id, and no new id reuses an existing
  URL. Existing ids reused: au_irda_mmi_2021, au_frl_ffsp_regs_f2026c01282, au_pbs_disr_2026_27, au_pbs_dcceew_2026_27,
  au_bp2_2019_20, au_bp2_2022_23_oct, au_bp2_2023_24, au_bp2_2026_27, au_frl_cca_act_2011, au_frl_titles_api,
  au_senate_allocation_47/48, neis_aus_subsidy_ledger.
- All files parse (`python -I`, yaml.safe_load / csv). A validation script checked every id against the canonical files and
  every enumerated value against `vocab.yml`. There were no errors.

## How sources were read

- Federal Register of Legislation: title metadata (making and registration dates, status history) came from the
  `api.prod.legislation.gov.au/v1/titles` API. Text came from the Word documents at `v1/documents/find(...)`, as-made or
  latest. Texts read: the MMI, CCUS Development, CCUS Hubs and Technologies, Carbon Capture Technologies, UNGI, UNGI Repeal,
  CRC and CRC Projects instruments, with the explanatory statements where cited; the Entrepreneurs' Programme Direction 2016 and
  the 2025 revocation; the UNGI disallowance gazette notice; the AEA Act 2023 and both AEA guideline amendments; the CFI Act
  (compilation 24); the Climate Change Authority Act (compilation 4); and the FF(SP) Regulations (compilation 280, keyword
  search of Schedules 1AA and 1AB).
- Budget Papers No. 2 (2019-20, October 2022-23, 2023-24, 2026-27) and the DISR and DCCEEW 2026-27 PBS were read from copies
  of the official files that other batches downloaded earlier in this session, in the session scratchpad. Records based on
  them are `source_checked`, and each limitation says where the text came from.
- industry.gov.au did not respond and research.csiro.au and the minister's site returned 403. The ANSTO Hub page was
  fetched. One WebSearch looked for the Hub and IPCM, and one looked for ANAO audits.

## Open questions

- **P1. Missing authority: Carbon Credits (Carbon Farming Initiative) Act 2011** (No. 101, 2011, assent 2011-09-15; ss 3-307
  commenced 2011-12-08; compilation 24, C2024C00490). This is the principal authority for AUS-ACCU-SCHEME. A proposed
  authority record is au_cfi_act_2011 (regulatory_authority / procurement_authority: ss 11, 20B-20G, 27, 106, 306). When
  it exists, add `AUS-ACCU-SCHEME,au_cfi_act_2011,establishes,au_frl_cfi_act_c2024c00490,...`. The critic also listed it.
- **P1. Missing authority: Higher Education Support Act 2003** (s 41-10 item 14; Division 42, inserted by No. 5, 2023). It is
  needed for AUS-ECONOMIC-ACCELERATOR's program_authority row. The amending Act has no legislation record. Proposed id:
  au-higher-education-support-amendment-australias-economic-accelerator-act-2023 (enacted, No. 5, 2023, Royal Assent
  2023-03-14).
- **P1. Missing institution: Department of Education.** It administers the AEA and also appears in the critic's list for the
  ARC portfolio. Without it, AUS-ECONOMIC-ACCELERATOR has only committee roles.
- **P1. Account AU-DISR-1.2 (Program 1.2 Investing in science and technology) is missing.** The CRC Program is a Program 1.2
  component ($206.309m 2025-26; $210.554m 2026-27; forward estimates to $229.425m in 2029-30). Those PBS amounts sit in the
  AUS-CRC `funding` block without an account_id. When the account exists, add program_budget_account and
  program_appropriations rows. The account is already referenced in canonical data for AUS-SUPPLY-CHAIN-RESILIENCE.
- **P1. Legal basis not identified** for AUS-CRITICAL-MINERALS-RD-HUB and AUS-INTL-PARTNERSHIPS-CRITICAL-MINERALS. No
  Register title names either program, and FF(SP) Schedule 1AB has no matching item by keyword. Both have no
  program_authority row. This needs a check of the grant opportunity guidelines and GrantConnect, or legal review.
- **P2. Role vocabulary has no research-delivery partner.** CSIRO, ANSTO and GA are recorded as `administrator` for the Hub
  (ai_extracted), the nearest fit. Decide whether to add a role or drop these rows. This is the only documented program
  role found for au_csiro and au_ansto.
- **P2. AUS-CCUS-HUBS spans three IR&D Act instruments:** the CCUS Development Program (May 2021), the Hubs and Technologies
  Program (Nov 2021) and Carbon Capture Technologies (DCCEEW, Nov 2023). The October 2022-23 Budget calls the 2023 program a
  realignment, which is why one record was chosen. The record may need splitting into a successor record, AUS-CARBON-CAPTURE-
  TECHNOLOGIES. Ledger cells not adopted: Santos Moomba CCS and Calix lime/cement, which the ledger tags Green Hydrogen |
  Deployment, and EDL landfill gas, which it tags Gas | Extraction. These look like misclassifications. Only Novalith (Batteries
  | Refining, CCT 2024) is recorded as observed use.
- **P2. Ledger policy_id overlap.** The ledger tags the Hub and IPCM rows, and 21 MMI rows, with IPS policy_id
  AUS-CRITICAL-MINERALS-GRANTS. The observed-use rows here use the ledger `program` field, so the same awards could appear
  under two Atlas programs if the engine also attributes by policy_id. No record_id cited here is cited by the canonical
  AUS-CRITICAL-MINERALS-GRANTS rows.
- **P2. Implementation statuses inferred from budget documents:** MMI active_legacy_only; Entrepreneurs' Programme
  closed_to_new_awards; Hub closed_to_new_awards. AEA is left `unknown` after the 2026-27 Budget returned uncommitted funding.
  The AEA saving ($800.1m over five years) is combined with other savings, so it is not recorded as an amount.
- **P2. Entrepreneurs' Programme legal basis and start date.** The program_authority row to au_ffsp_act_1997 (Sch 1AB Pt 4
  item 15, "Entrepreneurs' Infrastructure Programme") rests on a name match and is ai_extracted. valid_from 2016-12-01 is
  the date the Direction was made, not the program start.
- **P2. UNGI before December 2021.** Payments or arrangements for shortlisted projects before the 2021 instrument, and how
  those projects were supported after the 2022 repeal and disallowance, were not checked. The ES says the shortlisted projects
  were to move to the CEFC Grid Reliability Fund, and the bill for that fund is in legislation.yml
  (au-clean-energy-finance-corporation-amendment-grid-reliability-fund-bill-2020).
- **P2. IPCM** objective, start date, partner countries and total funding are unsourced. The record rests on the PBS
  component lines and the ledger only.
- **P3. MMI sector priorities.** The six National Manufacturing Priorities and the stream guidelines (business.gov.au) were
  not read, so MMI has no explicit_targeting rows. A ministerial release on an "examination of Modern Manufacturing
  Initiative grants" exists (search result, not read). It is not an ANAO audit and is not recorded.
- **P3. EP ledger coverage.** Business Management (4,392) and Innovation Connections (1,059) grants dominate the ledger.
  Only four records fall in technology cells.

## Gap-fill results for existing records

### program_authority for existing programs (no rows written)

- AUS-ASCA: the Defence payment basis (procurement or FF(SP) item) was not identified, and no Atlas authority fits.
- AUS-COPPER-SMELTER-SUPPORT: MYEFO describes the Commonwealth co-contribution as a payment to Queensland, which would rest
  on the Federal Financial Relations Act 2009. There is no authority record (au_ffr_act_2009 does not exist; the critic
  lists it as missing). Add the row once the authority exists.
- AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER: the office is recorded as non-statutory, and no instrument of appointment was
  found.
- AUS-QLD-MANUFACTURING, AUS-QLD-NORTH-WEST-ENERGY-FUND, AUS-WA-LITHIUM-SUPPORT: no state Act or Commonwealth co-funding
  basis was found in the sources. State authorities are not modelled.
- AUS-STATE-H2: the Hydrogen and Renewable Energy Act 2023 (SA) is the obvious governing law (source au_sa_hre_act_2023
  already exists), but it has no authority record. Proposed: au_sa_hre_act_2023_authority (regulatory_authority,
  geography 'Australia (state and territory)').

### institution_program_role gap fill

- au_csiro, au_ansto (also au_ga): administrator for AUS-CRITICAL-MINERALS-RD-HUB, ai_extracted (see P2 above).
- au_iisa: allocator for AUS-CRC (source_checked) and AUS-ENTREPRENEURS-PROGRAMME (source_checked); allocator for
  AUS-MODERN-MANUFACTURING-INITIATIVE (title only, ai_extracted).
- au_cca: evaluator for AUS-ACCU-SCHEME (CFI Act s 306, source_checked).
- No role written for the following. Missing evidence here is not evidence that no role exists.
  - au_disr_oscr: no DISR source on its program functions could be read.
  - au_nzea: its Act's operational part is the Energy Industry Jobs Plan, which is not an Atlas program.
  - au_ia: its evaluation functions attach to infrastructure proposals, and no Atlas program evaluation was found.
  - au_asa: no AUKUS program is in the Atlas.
  - au_arc: AEA is administered by Education, not the ARC.
  - au_pc: no evaluation of one of these programs was found.
  - au_anao: a search found only a draft-work-program mention of MMI awards and ERF contracting as potential topics, and
    no named completed audit.
  - au_national_cabinet and au_cabinet_*: no documented coordination of a specific program.

### program_authority for under-used authorities

- au_cca_act_2011 is linked to AUS-ACCU-SCHEME (s 11(a)(ii): reviews under CFI Act s 306).
- No row was written for au_nzea_act_2024, au_ia_act_2008, au_sira_1949, au_ansto_act_1987, au_annps_act_2024 or
  au_autonomous_sanctions_act_2011. None was found to govern an Atlas program:
  - CSIRO's and ANSTO's Acts are their organic mandates; funding them through the Hub does not make the Acts govern the Hub.
  - The Autonomous Sanctions Act is a separate regime from the defence export-control permit system (AUS-DEFENCE-EXPORT-
    CONTROLS).

## Corrections for existing records

| id | field | old | new | source |
|---|---|---|---|---|
| AUS-CRITICAL-MINERALS-GRANTS | funding (add row; set provenance.conflict to conflict_flagged) | only "up to $50m" (au_irda_cmdp_2022_es) | add `{fiscal_year: 2022-23 to 2024-25, fiscal_measure: score_estimate, amount_aud: 99800000, source_id: au_bp2_2022_23_oct, location: "Supporting Australia's Resources (p. 154), first dot point", note: "Strategic Critical Minerals Development Program, $99.8m over 3 years from 2022-23, offset by partially reversing the Critical Minerals Accelerator Initiative (savings $100.3m)"}` and keep the $50m row | au_bp2_2022_23_oct p. 154 |
| AUS-CRITICAL-MINERALS-GRANTS | status_note | "The Critical Minerals Accelerator Initiative (2021) was not located as a separate IR&D Act instrument; its legal basis is not recorded." | append: "The October 2022-23 Budget partially reversed the Critical Minerals Accelerator Initiative (March 2022-23 measure Critical Minerals Strategy - implementation) to fund the Strategic Critical Minerals Development Program." | au_bp2_2022_23_oct p. 154 |
| AU-DISR-1.1 (account) | note | lists the MMI as a component | also lists "Entrepreneurs' Programme" ($0.214m 2025-26 only) | au_pbs_disr_2026_27 Table 2.1.2 |

## Verification

Adversarial verifier, 2026-12-21 (as_of 2026-12-20).

**What was fetched again in this pass**
- Register API metadata and Word texts for every cited instrument, Act and gazette notice.
- Three Budget Papers No. 2 from budget.gov.au: October 2022-23, 2019-20 and 2023-24. The 2026-27 BP2 was also fetched.
- industry.gov.au did not respond again. The DISR PBS figures were checked against the session copy of the official docx (scratchpad ab/disr_pbs.txt). The DCCEEW PBS figure was checked against the session copy of the official PDF.

**Confirmed against the primary source**
- **Explanatory statement amounts.** MMI: $1.3bn over four years from 2020-21 to 2023-24. CCUS Hubs and Technologies: $250m, 2021-22 Budget. Carbon Capture Technologies: $65m over eight years, 2022-23 Budget. CRC: $731m over four years, 2018-19 Budget; the year span 2018-19 to 2021-22 is inferred from "four years". The UNGI ES says project funding would come from the Department's budget as needed, and that shortlisted projects would go to the Grid Reliability Fund.
- **October 2022-23 BP2.** p. 152: $303.7m over 3 years (MMI and MMF combined) and $197.7m over 4 years (Entrepreneurs' Program). p. 154: $99.8m Strategic CMDP over 3 years, offset by $100.3m of savings, and the $50.5m Hub over 4 years. p. 57: $141.1m over 10 years for Carbon Capture Technologies. p. 62: reduced allocated funding for CCUS deployments. p. 71: Powering the Regions Fund, $1.9bn from uncommitted ERF, CSF and Safeguard Crediting funding (combined).
- **Other Budget Papers.** BP2 2019-20: $3.5m for UNGI program design. BP2 2023-24, p. 72: $18.1m over two years for the ACCU review response. BP2 2026-27: $800.1m over five years from returning uncommitted AEA funding, combined with other savings.
- **2026-27 PBS figures.**
  - DISR: MMI $21.705m (2025-26) and $35.115m (2026-27), plus a -$15.690m movement of funds; EP $0.214m; Hub $8.216m; IPCM $15.0m and $10.0m; CRC $206.309m and $210.554m, with forward years to $229.425m. These sit under the Program 1.1, 1.2 and 1.3 headings as recorded.
  - DCCEEW: $5.5m for ACCU integrity.
- **UNGI history.** F2021L01708 was registered 2021-12-06 and repealed 2022-10-25. The repeal instrument F2022L01393 was registered 2022-10-24. Gazette C2022G01065 records the Senate disallowance resolution of 26 October 2022. s 5(2)(a)-(c) lists revenue-floor arrangements, grants and loans.
- **Register dates for the other instruments.** These match the API: MMI, CCUS Development, Hubs, CCT, CRC, CRC Projects, EP Direction, EP Committee revocation and both AEA guideline amendments.
- **CFI Act.** It is No. 101, 2011, assented 15 Sept 2011; ss 3-307 commenced 8 Dec 2011 and the ERF amendments 13 Dec 2014. s 306 requires the Climate Change Authority to review the Act.
- **Observed-use rows.** All 45 were matched to ledger record_ids with the same tech and stage (multi-row records included).

**Corrections made**
1. **programs.yml, Budget measure name.** The BP2 location "Industry, Science and Resources - reprioritisation" does not exist in the Budget Paper. It was replaced with the actual measure title, "Government Spending Audit - Industry and Science Portfolio - efficiencies (p. 152)", in 8 places (MMI and EP funding, history and snapshots).
2. **programs.yml, page reference.** "Powering the Regions Fund measure" now reads "(p. 71)" in 3 places.
3. **program_authority.csv, new row.** Added `AUS-ACCU-SCHEME, au_cfi_act_2011, establishes` (source_checked, CFI s 3 objects). The authority is created by r2_institutions_authorities, so merge that batch first. The au_cer_act_2011 row's limitation was updated to match.
4. **institution_program_role.csv, new row.** Added `au_education` as policymaker for AUS-ECONOMIC-ACCELERATOR (ai_extracted). The basis is the Register's administering department for the AEA Act and guidelines. au_education is created by r2_institutions_authorities.

**Left as recorded, with cautions**
- MMI 2026-12-20 snapshot. It records change `unchanged`, but the status moves from closed_to_new_awards (2024) to active_legacy_only. Both statuses are inferences. The reviewer may set one consistent status.
- AUS-ACCU-SCHEME $1.9bn `rescinded` row. This amount is the combined ERF, CSF and Safeguard Crediting reallocation; the note already says the ERF share is not stated. Do not sum it as ACCU funding.
- Hub valid_from 2022-10-25. This is the Budget date, not a program start; the limitations already say so.
- IPCM `active`. This rests on PBS budget lines only.
- Open P1 items, still open: AU-DISR-1.2 account; Hub and IPCM legal basis; HESA authority record.
