# Batch prog_minerals_industry: notes

As of 2026-12-20. Descriptive records only.

## What was done

- 14 program records in `programs.yml`:
  - IPS records: AUS-CRITICAL-MINERALS-PTI, -RESERVE, -FINANCE, -GRANTS, AUS-NRFC, AUS-ALUMINIUM-SUPPORT, AUS-COPPER-SMELTER-SUPPORT, AUS-WA-LITHIUM-SUPPORT, AUS-QLD-MANUFACTURING, AUS-QLD-NORTH-WEST-ENERGY-FUND.
  - Atlas-minted: AUS-RDTI, AUS-INDUSTRY-GROWTH-PROGRAM, AUS-SUPPLY-CHAIN-RESILIENCE, AUS-PRECOMPETITIVE-GEOSCIENCE.
- Each record has the three snapshots, funding rows, history, award_information and provenance.
- Crosswalk fragments:
  - program_instrument: 26 rows
  - program_authority: 15
  - institution_program_role: 53
  - program_sector_node: 56
  - program_budget_account: 6
  - program_appropriations: 7, Commonwealth only, using amount_aud
  - ips_mapping_review: 34
- The other crosswalks (institution_authority, authority_committee, committee_institution, legislation_committee, provision_authority, program_evidence, institution_evidence, arrangement_institution) are header-only. They are outside this batch's scope, or no evidence was found. The Evidence Base has no curated study on any of these programs; the only lead is discovery candidate Holt, Skali and Thomson (2021) on Australian R&D tax additionality, which was not extracted.
- Primary texts came from the Federal Register of Legislation API (`api.prod.legislation.gov.au/v1`). The Word documents were downloaded and read:
  - Act No. 9, 2025 (Division 419)
  - NRFC Act compilation No. 1
  - EFIC Amendment (Strategic Reserve) Act 2026
  - IR&D Act s 33 instruments and Explanatory Statements: CMDP 2022, Advancing R&D for Critical Minerals 2020, CMO Pilot 2023, IGP 2023, SCRI 2021, MMI 2021, EFTF 2020, RAP 2024, Portland 2021
  - NRFC Priority Areas Declaration 2026 and Investment Mandate 2026
  - Critical Minerals Regulations 2025
- Budget papers were read from the Word files on budget.gov.au:
  - BP2 2024-25, 2025-26 and 2026-27
  - MYEFO Appendix A for 2024-25, 2025-26 and 2026-27
- These pages were read through a summarising fetch, so exact wording was not captured:
  - EFA pages (Strategic Reserve, Critical Minerals, the 2021 and 2026 releases)
  - WA media statements
  - Queensland media statements
- Observed use: the NEIS ledger (`aus_subsidy_records.csv`). Its face_value_aud is split across cells by `share`; award totals here are summed per record_id.
- Source ids shared with staged batches: au_act_ptc_2025, au_act_nrfc_2023 (listed but not used: this batch read the compilation, au_nrfc_act_comp1), au_frl_titles_api, au_senate_allocation_47/48, au_sen_econ_ptc_2024_report, au_sen_econ_nrfc_2022_progress.

## Could not fetch

- These returned HTTP 403 or timed out: industry.gov.au, ato.gov.au, minister.industry.gov.au, nrf.gov.au, aph.gov.au. transparency.gov.au loads with JavaScript, so its annual reports could not be read.
- As a result, none of the following was checked:
  - CMPTI registration guidance or any registrations issued
  - The DISR Critical Minerals List and Strategic Reserve page
  - DISR's 2026-10 summary of support for critical-minerals projects
  - The NRFC investment list and amounts credited by s 52(2) determinations
  - NRFC and EFA annual reports
- Not fetched: ITAA 1997 Division 355 (RDTI), EFIC Act Part 5 as compiled, NAIF Act, PBO election costing for the Reserve, Queensland Treasury and QIC fund pages, Tax Expenditures and Insights Statement.

## Open questions for a human reviewer

1. **[P1] Strategic Reserve activity.** No critical-mineral SR arrangement was confirmed. Check whether any offtake or stockpile transaction exists: the IPS record cites a non-binding 500 t Arafura offtake in May 2026. Also check the s 30 Gazette notices. implementation_status is set to unknown until then.
2. **[P1] Industry Growth Program status.** MYEFO 2026-27 says it is "ceasing the Industry Growth program", and the committee appointment was revoked on 2026-10-28 (F2026N00832, title only). Confirm whether existing grants continue and whether the IR&D instrument F2023L01432 will be repealed. Status is set to closed_to_new_awards as an inference.
3. **[P1] Green Aluminium Production Credits vs Boyne.** The $2.0bn production credit (BP2 2025-26) has no legislation or instrument. The 2026-27 Budget gives Boyne up to $1bn from 2029-30. BP2 2026-27 also records an ISR savings measure of $1.9bn from 2030-31 to 2042-43 "by redirecting uncommitted grant funding". Establish whether these net against each other. The value of the Tomago package (IPS: $2.5bn, August 2026) was not found in MYEFO 2026-27.
4. **[P1] Size of the Critical Minerals Facility.** The facility was $2bn (2021), reportedly $4bn (October 2023, not checked) and is $5bn (MYEFO 2025-26). Confirm the 2023 measure. IPS gives $4bn.
5. **[P2] Legal basis of state co-contribution payments** (copper smelter, Boyne, Bell Bay). These are probably made under the Federal Financial Relations Act 2009 or national partnership arrangements, which are not in the master authority list. No program_authority row was written for copper or the non-Portland aluminium elements.
6. **[P2] Critical Minerals Accelerator Initiative (2021).** No IR&D Act instrument was found under that name. Find its legal basis (FF(SP) Regulations Schedule 1AB item?) and award list.
7. **[P2] AUS-QLD-MANUFACTURING.** The IPS headline "Net Zero Manufacturing Initiative (AUD 275m)" was not found. The QCMBTF was $100m at launch (2023), and a later Treasury page says $170m. The record stays ai_extracted with a conflict flag; check its status after the 2024 change of Queensland government.
8. **[P2] AUS-WA-LITHIUM-SUPPORT conflict.** IPS says AUD 140m with royalty relief. The WA statements give up to $150m and do not mention royalties. The record carries a conflict flag.
9. **[P2] NEIS ledger issues.** Rows tagged AUS-ALUMINIUM-SUPPORT include keyword false positives (aluminium goal posts, can decoration, a CRC). The ledger codes high purity alumina as 30 percent Batteries Components and 70 percent other critical minerals, and codes the Austvolt pCAM grant as Batteries Refining (Atlas uses Components). Only GA162601-V1 is used for aluminium.
10. **[P2] Account ids** AU-DISR-1.1, AU-DISR-1.2, AU-DISR-1.3, AU-DISR-3.1, AU-GA-1.1 and AU-SA-NRFC are taken from the PBS numbering of the year cited in each Explanatory Statement. DISR program numbering has changed across years, so the accounts batch needs to reconcile them. The AU-DISR-1.2 mapping for SCRI is an inference.
11. **[P3] Committee roles.** Estimates committee roles come from the staged parliament batch's allocation rows and were not re-fetched. The SCRI role uses the 47th-Parliament committee (46th-Parliament ids are not in the master list). Committees examining the Treasury and DCCEEW elements of the aluminium package are not mapped.
12. **[P3] Mineral-to-technology convention.** Copper and aluminium are mapped to Electric Grid Refining, rare earths to EV and Wind Refining, silicon to Solar Refining, and gallium to the semiconductors sector. These are Atlas conventions, not statements in the sources.
13. **[P3] RDTI.** Division 355, the start date (2011-07-01) and the IISA/ATO split come from knowledge (ai_extracted). The 2026-27 reforms from 2028-07-01 are proposed; their legislative status was not checked.

## Verification

Adversarial verifier pass, 2026-12-21. Primary texts were re-fetched independently: Federal Register of Legislation API metadata and Word text, budget.gov.au Word files, and WebFetch for EFA, Budget, WA, Queensland and PM pages.

### Confirmed against primary sources (about 32 claims)

**Acts**
- Act No. 9, 2025: assent 2025-02-14; Schedule 2 commences 2025-04-01 (s 2 item 5); ss 419-1, 419-5 (income years from 2027-07-01 to 2040-06-30), 419-10 (10%) and 419-50.
- Act No. 21, 2026: assent 2026-04-01; Schedule 1 commences 2026-04-02. Items 1, 8, 14, 18, 22, 26 and 34 match the record (strategic material definition, s 7(1)(dh), s 23BA, s 27(4C)-(4D), s 29(3A), s 30 Gazette, s 66AA).
- NRFC Act No. 12, 2023: assent 2023-04-11. Commencement 2023-09-18 (Proclamation F2023N00275). s 52(1)(a) credits $5bn; s 52(4) requires $10bn by determinations before 2029-07-02.

**Legislative instruments**
- NRFC Investment Mandate 2026 ss 17-20 and the Priority Areas Declaration 2026 s 6(5) and (8).
- CMPTI Regulations 2025 (HPA at least 99.99%, graphite, pCAM; made by the Governor-General).

**IR&D Act s 33 instruments and their Explanatory Statements**
- Making, registration and in-force dates from the Register.
- Portland: $19.2m a year, 2021-22 to 2024-25, Program 3.1, Business Grants Hub.
- SCRI: $107.2m, 2020-21 to 2023-24, 2020-21 Budget, Outcome 1 with no program number.
- CMDP: $50m, $1m-$30m grants, Program 1.3, AusIndustry, s 7 eligibility.
- IGP: $340m, $287m grants, Program 1.1.
- RAP: $566.1m, $111.8m a year to 2058-59, GA Program 1.1.
- EFTF: $124.5m.
- Advancing R&D for Critical Minerals: 2019-20 MYEFO; GA, CSIRO and ANSTO.

**Budget papers**
- BP2 2024-25: CMPTI $7.0bn; CMF $655.0m and NAIF $400.0m; GA $566.1m.
- MYEFO 2024-25: Iluka $475.0m; CMPTI administration $11.9m; R&DTI gambling and tobacco exclusion.
- BP2 2025-26: Green Aluminium Production Credits $2.0bn over 19 years, before 2036, 10 years per facility.
- MYEFO 2025-26:
  - Reserve $6.8m.
  - CMF increased from $4.0bn to $5.0bn.
  - Arafura package.
  - Alcoa-Sojitz equity.
  - Copper $300.0m + $1.3m, partly held in the Contingency Reserve.
  - IGP -$102.0m.
  - NRF Economic Resilience $1bn.
  - Net Zero Fund $5bn.
- BP2 2026-27:
  - $150.0m stockpiling, partly held in the Contingency Reserve.
  - Boyne $50.0m + $950.0m.
  - ISR savings of $266.2m plus $1.9bn from 2030-31 to 2042-43.
  - R&DTI reform elements from 2028-07-01; $910.0m in receipts and $1.6bn in payments.
- MYEFO 2026-27: Bell Bay $87.5m + $12.5m; Tomago $8.9m to set up the Snowy Hydro subsidiary; IGP ceased (-$89.1m, $69.0m a year).

**Web pages**
- Budget 2026-27 security page: $1bn drawn from the $5bn facility for Reserve transactions; $20.4m for operations; Queensland matches the Boyne funding.
- EFA Strategic Reserve page: $1.2bn headline; National Interest Account; antimony, gallium and rare earths; DISR is the first point of contact; no transaction named.
- EFA critical minerals page: the $5bn figure and the eligibility list.
- EFA release of 2021-09-28: $2bn; 10 years or until $2bn has been provided.
- WA statements: components $90m, $9.37m and $50m; the loan conditions; the $30m extension to 2027-12-31; no royalty relief mentioned.
- Queensland statements:
  - 103671: up to $600m in three payments of up to $200m; Heads of Agreement; no cost split given.
  - 98057: $100m, managed by QIC; grants referred to Treasury.
  - 105188: $200m, managed by QIC; the form of support is not stated.

### Corrections made

1. **AUS-CRITICAL-MINERALS-FINANCE.** The 2023 increase is now confirmed. Added a history entry for 2023-10-24 and a loan_authority row ($2bn expansion "to double the capacity") from the new source au_pm_release_2023_10_24. Updated status_note, the 2024 snapshot note and limitations, which earlier said "not checked". Open question 4 is resolved.
2. **AUS-CRITICAL-MINERALS-GRANTS.** Changed the Advancing R&D for Critical Minerals date from 2020-07-28 to 2020-07-27 (valid_from and history), the date the instrument was registered and came into force on the Register. The CMO Pilot history date is now 2023-12-05.
3. **AUS-INDUSTRY-GROWTH-PROGRAM.**
   - The revocation instrument F2026N00832 was made on 2026-10-28 and registered on 2026-11-16.
   - The Register shows the committee appointment (F2024N00376) and the IISA direction (F2024N00375) as repealed from 2026-11-16.
   - The program instrument F2023L01432 is still In Force. This partly answers open question 2.
4. **AUS-ALUMINIUM-SUPPORT.** Set conflict to conflict_flagged. The Portland ES caps payments at $76.8m (4 x $19.2m), but ledger grant GA162601-V1 is $84.48m; both values are kept. Added an au_dcceew administrator row (ai_extracted), because the ledger records the grant under DCCEEW.
5. **AUS-WA-LITHIUM-SUPPORT.** Removed the unsupported fiscal_year "2026-27 to 2027-28" from the $30m row; the statement gives no funding years.
6. **institution_program_role, Treasury row for the CMPTI.** The earlier wording said the Treasurer makes the regulations. It now says the Governor-General makes them, with the Treasurer as responsible Minister.
7. **program_sector_node, AUS-CRITICAL-MINERALS-FINANCE Batteries Extraction.** The limitation now states that FIN-011 to FIN-013 are EFA Commercial Account loans and FIN-033 is a NAIF loan, not CMF transactions.
8. **Limitations notes added:**
   - CMPTI: the amending Regulations show as Repealed, which is the normal automatic repeal of a spent amending instrument.
   - NRFC: no s 52(2) credit determination was found in a title search; the 2023 instruments are repealed.
   - RDTI: added Act No. 93, 2011 (assent 2011-09-08, from Register metadata). No 2026 R&D Act was found, which is consistent with the reforms being proposed.

### Deleted

Nothing was deleted; no invented record or row was found.

### Not changed, for review

- **[P2] Stage "All" in program_sector_node.** The RDTI row uses tech/stage "All". This follows the US crosswalk convention (30 US rows use it), but the brief says to leave stage blank when it is not stage-specific. The merge step should choose one convention.
- **[P2] AUS-ALUMINIUM-SUPPORT status.** implementation_status is active, but the Portland period has ended, the production credits are not legislated, and the Boyne, Bell Bay and Tomago elements are budget commitments partly held in the Contingency Reserve. Whether any payment is being made in 2026-27 was not checked, so "active" may overstate the position.
- **[P3] aus48_sen_fadt_leg** is used for EFA estimates but is not in the master list; it comes from the staged parliament batch.
- **[P3] The Strategic Reserve's status remains unknown** (open question 1 stands).
- **[P3] The copper cost split** (Commonwealth $300m implied against Queensland's share) is not stated in the Queensland statement.
