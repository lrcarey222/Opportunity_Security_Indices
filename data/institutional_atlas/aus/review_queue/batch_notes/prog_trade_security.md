# Staging batch prog_trade_security: notes

As of 2026-12-20. This batch covers programs for trade remedies, screening, export control, procurement, international finance and defence industry.

## What was written

- `programs.yml`: 15 programs.
  - IPS records: AUS-ADCVD-SILICON-METAL and AUS-ADCVD-CABLES.
  - Atlas-minted: AUS-FIRB-SCREENING, AUS-DEFENCE-EXPORT-CONTROLS, AUS-SOCI-REGIME, AUS-CPR-PROCUREMENT, AUS-AIP-PLANS, AUS-EFA-NATIONAL-INTEREST, AUS-AIFFP, AUS-SEA-IFF, AUS-NAIF-LOANS, AUS-DEFENCE-INDUSTRY-GRANTS, AUS-ASCA, AUS-TARIFF-CONCESSIONS and AUS-EMDG.
  - Each program has snapshots at 2021-01-01, 2024-01-01 and 2026-12-20.
- `appropriations_accounts.yml`: one account, AU-SPAPP-NAIF. This is the NAIF Act s 41 special appropriation of A$7 billion. It sits outside the master id list; see below.
- Crosswalks with rows:
  - program_instrument (29)
  - program_authority (33)
  - institution_program_role (49)
  - program_sector_node (29)
  - ips_mapping_review (3)
  - program_budget_account (1)
  - program_appropriations (1, using amount_aud)
- Header-only crosswalk fragments, because no evidence was found for them in this batch: program_evidence, institution_evidence, institution_authority, authority_committee, committee_institution, legislation_committee, provision_authority and arrangement_institution.
  - Evidence Base: no Australian studies on these programs.
  - Arrangements: none of the programs is a bilateral arrangement.
- `sources.csv`: 39 sources.

## How it was done

- **Statutes and instruments.** Full text was downloaded from legislation.gov.au (latest compilations, as-made text for the 2026 Acts). Act numbers and assent dates were checked through the FRL title API. Sections read:
  - Customs Act Part XVA and Part XVB, plus the endnotes
  - Customs Tariff Act s 8
  - FATA
  - SOCI Act
  - Defence Trade Controls Act (DTCA)
  - EFIC Act
  - NAIF Act and the NAIF Amendment Act 2026
  - EMDG Act
  - Australian Jobs Act and the AIP Rules 2026
  - CPR 17 November 2025
  - FF(SP) Regulations 1997, Schedule 1AB items 166, 336 and 373
- **Agency pages that worked with curl:**
  - exportfinance.gov.au: National Interest Account (NIA) statement, defence and infrastructure pages, and the 2024-25 and 2025-26 transaction register PDFs
  - foreigninvestment.gov.au (FIRB)
  - abf.gov.au (TCO)
  - pm.gov.au (SEAIFF release)
  - naif.gov.au
  - budget.gov.au: Budget Paper 2 for 2026-27. The 2024-25 and 2025-26 BP2 URLs returned only a 7 KB stub.
- **Not reachable (HTTP 403 or timeout, both curl and WebFetch):** industry.gov.au, including all Anti-Dumping Commission / ATRC notices and registers; defence.gov.au; asca.gov.au; dfat.gov.au; aiffp.gov.au; austrade.gov.au; finance.gov.au; firb.gov.au; buyaustralian.gov.au; ministerial sites. aph.gov.au was not tried.
- **Anti-dumping case facts, Advanced Strategic Capabilities Accelerator (ASCA) facts and some Southeast Asia Investment Financing Facility (SEAIFF) deal facts** come from web-search result summaries and secondary sources only. Those records are marked ai_extracted.

## Findings worth a reviewer's attention

- **Anti-Dumping Commission renamed.** Customs Amendment (Safeguard Inquiries) Act 2026 (No. 92, 2026; assent 2026-09-28; commenced 2026-09-29) renamed the Anti-Dumping Commission the **Australian Trade Remedies Commission** (Customs Act s 269SMB) and added Division 6B safeguard inquiries. The institution id au_adc is kept; the institutions batch should update the name.
- **EFIC Act Strategic Reserve amendments.** The EFIC Amendment (Strategic Reserve) Act 2026 (No. 21, 2026) added:
  - the strategic materials function, s 7(1)(dh)
  - SR arrangements, s 23BA, approvable under Part 5 (s 27(4D))
  - Commonwealth receipts handling, s 66AA

  This is relevant to AUS-CRITICAL-MINERALS-RESERVE and au_crit_min_reserve_authority (other batches).
- **Fuel and Fertiliser Security Facility.** Budget 2026-27 created this facility on the EFIC National Interest component: up to USD 5.0bn (about A$7.5bn) of loans, equity, guarantees, insurance and price support. The 2025-26 NIA register shows A$3,862.78m signed, mostly contracts for difference with fuel and fertiliser importers. There may be overlap with AUS-FUEL-SECURITY-FACILITY (IPS, other batch).
- **NAIF lending deadline.** The NAIF decision deadline was extended to 30 June 2036 by Act No. 60, 2026 (commenced 2026-07-01).

## Open questions for a human reviewer

Priority 1 is the most important.

1. **(P1) Anti-dumping case records not read.** Read the ATRC Dumping Commodity Register entries and notices for silicon metal and PVC flat electric cables; the site blocked automated access.
   - Silicon metal: confirm the 2025 continuation case number (651?), ADN 2025/024, and the expiry of 3 June 2030.
   - Cables: confirm ADN 2019/47 (14 May 2019), the China expiry of 14 May 2029 versus Guilin's 1 September 2027 (conflict flagged), whether countervailing measures are in force, the outcome of the 2014 investigation (ADN 2014/118), Report 684, continuation inquiry 718 and ADRP Review 160B.
2. **(P1) NIA attribution for 2025-26.** Attribute the 2025-26 NIA transactions to facilities: Critical Minerals Facility, Strategic Reserve, Fuel and Fertiliser Security Facility, SEAIFF or Future Made in Australia (FMA) powers. Per-customer amounts could not be read because the PDF table layout breaks in text conversion. The Arafura and gallium equity rows may belong to AUS-CRITICAL-MINERALS-FINANCE or AUS-CRITICAL-MINERALS-RESERVE.
3. **(P1) Missing authority id.** au_customs_act_pt_xva (Customs Act Part XVA, Tariff Concession Orders) is not in the master list. It is referenced in program_authority for AUS-TARIFF-CONCESSIONS.
4. **(P2) Committee ids.** These follow the slug pattern but are not confirmed as master ids: aus48_sen_econ_leg, aus48_sen_fadt_leg, aus48_sen_lc_leg and aus48_sen_fpa_leg. The portfolio allocation of NAIF (Industry or another portfolio) was not checked.
5. **(P2) Portfolio Budget Statements (PBS) program numbers.** None were identified for: EMDG (Austrade), AIFFP (DFAT), payments to EFIC for the NIA (DFAT), ATRC (DISR), FIRB (Treasury), the Defence industry grants and ASCA. program_budget_account has only the NAIF special appropriation.
6. **(P2) Defence industry grants.** Do the Defence Industry Development Grants guidelines rest on FF(SP) Regulations Schedule 1AB item 166 (Centre for Defence Industry Capability)? Record the program start date and administering division (Office of Defence Industry Support).
7. **(P2) AIFFP basics.** Establishment date, facility size (grants and loans) and cumulative commitments. The only AIFFP loan seen is the A$33.95m Solomon Islands submarine cable loan (2025-26).
8. **(P2) ASCA.** Verify the launch date, funding (A$3.4bn over a decade) and legal basis from an official source.
9. **(P2) Buy Australian Plan.** Trace the Plan and Future Made in Australia Office sources; CPR is recorded from the instrument only. Earlier CPR versions (2020-2024) were not read.
10. **(P3) FIRB.** Commencement date of the Foreign Investment Reform Act 2020 (1 January 2021 assumed but not read). Funding type and fee revenue. Content of Act No. 72, 2025 in FATA Compilation 35.
11. **(P3) TCO.** Concessional rate and Schedule 4 item number (Customs Tariff Act); tax-expenditure estimate.
12. **(P3) EMDG.** Commencement of the grant-agreement scheme (1 July 2021 assumed), grant tiers and annual appropriations.
13. **(P3) NAIF ledger rows.** Re-check against NAIF disclosures; the NAIF site gives A$37m for Hudson Creek/Batchelor, consistent with the ledger total of 25.9 + 7.4 + 3.7.

## IDs

- **Created outside the master list:** AU-SPAPP-NAIF (account).
- **Referenced but missing from the master list:**
  - au_customs_act_pt_xva
  - legislation id au-northern-australia-infrastructure-facility-act-2016 (in program_appropriations)
  - committee ids aus48_sen_fadt_leg, aus48_sen_lc_leg and aus48_sen_fpa_leg; aus48_sen_econ_leg is given as an example in the brief

## Verification

Adversarial verifier pass, 2026-12-20/21. The staging files were edited in place. No record or row was deleted, because no invented or unsupported record was found.

### Re-fetched and confirmed (primary sources)

- **FRL title API: Act numbers and assent dates.** 20 Acts confirmed:
  - Customs Act 1901: No. 6
  - Customs Amendment (Safeguard Inquiries) Act 2026: No. 92, 2026-09-28
  - FATA: No. 92, 1975-08-28
  - Foreign Investment Reform Act 2020: No. 114, 2020-12-10
  - DTCA: No. 153, 2012-11-13
  - DTC Amendment Act 2024: No. 21, 2024-04-08
  - SOCI: No. 29, 2018-04-11
  - Security Legislation Amendment (Critical Infrastructure) Act 2021: No. 124, 2021-12-02
  - Security Legislation Amendment (Critical Infrastructure Protection) Act 2022: No. 33, 2022-04-01
  - SOCI Enhanced Response and Prevention Act 2024: No. 100, 2024-11-29
  - Australian Jobs Act: No. 69, 2013-06-27
  - EFIC Act: No. 148, 1991-10-21
  - EFIC Strategic Reserve Act: No. 21, 2026-04-01
  - NAIF Act: No. 41, 2016-05-04
  - NAIF Amendment Act 2021: No. 41, 2021-05-27
  - NAIF Amendment Act 2023: No. 50, 2023-07-03
  - NAIF Amendment Act 2026: No. 60, 2026-06-30
  - EMDG Act: No. 57, 1997-04-30
  - EMDG Legislation Amendment Act 2020: No. 138, 2020-12-17
  - Customs Tariff (Anti-Dumping) Act 1975: No. 76, 1975-06-20
- **FRL versions: latest compilations.** FATA C35, SOCI C9, EFIC C26, NAIF C4, DTCA C9, EMDG C25, AJA C5 and FF(SP) Regulations C280 are the latest. CPR 2025, DSGL 2024, EMDG Rules 2021, AIP Rules 2026 and NAIF IM 2023 are in force. CPR 1 July 2024 is repealed.
- **Customs Act C195** (vol 3-5):
  - s 269SMB renames the Commission the Australian Trade Remedies Commission.
  - Act No. 92, 2026 Sch 1 commenced 2026-09-29.
  - s 269TM five-year expiry; s 269ZHG; Division 6B safeguard inquiries.
  - Part XVA: s 269C core criteria and s 269SJ (generic terms, not end use).
- **FATA C35, Endnote 3:**
  - The 2020 reform Act's main items commenced 2021-01-01.
  - Act No. 72, 2025 is the Treasury Laws Amendment (Strengthening Financial Systems and Other Measures) Act 2025; Sch 5 items 14-28 commenced 2025-12-05.
- **DTCA C9:** 2024 Act Schedules 1 and 2 commenced 2024-09-01; s 10A text confirmed.
- **SOCI C9, Endnote 3:** all commencement dates in the history confirmed (2018-07-11, 2021-12-03, 2022-04-02, 2024-12-20, 2025-04-04).
- **EFIC C26:**
  - ss 7(1)(da), (df), (dg) and (dh)
  - SR arrangement definition; s 27(4D); s 66AA
  - The s 3 definition of "strategic material" includes listed fuels and any good vulnerable to supply disruption.
- **NAIF C4:**
  - s 41: A$7 billion
  - s 8: 30 June 2036
  - responsible Ministers = Finance Minister and Minister for Northern Australia
  - Act No. 60, 2026 commenced 2026-07-01
- **FF(SP) Regulations C280:** Schedule 1AB item 336 (AIFFP) and item 166 (Centre for Defence Industry Capability) text confirmed.
- **AJA C5 and AIP Rules 2026:**
  - s 8(2): A$500 million threshold; s 68 functions.
  - Rules made by Tim Ayres, Minister for Industry and Innovation, on 2026-03-03; they repeal the 2014 Rule.
- **CPR 2025:** made under s 105B(1); thresholds A$125,000 / A$400,000 / A$7.5m; the A$1m (A$7.5m construction) economic-benefit rule; the Australian-business invitation rule.
- **EMDG C25 and the 2020 amending Act s 2:** Schedule 1 (main amendments) commenced **2021-06-17**, not 1 July 2021 as assumed; Schedule 2 commenced 2020-12-18. The record is corrected.
- **Budget Paper 2 2026-27 (12 May 2026):**
  - Fuel and Fertiliser Security Facility: up to USD 5.0bn (about A$7.5bn), EFIC National Interest component nfp (p. 65). This is an announced Budget measure.
  - Supporting Defence Industry and the Strategic Policy Sector: A$106.4m / A$59.1m / A$47.3m (p. 78).
  - New: Boosting Productivity - Accelerating Approvals, A$47.5m for the foreign investment framework (pp. 57-58). Added to AUS-FIRB-SCREENING history as an announced measure.
- **EFA transaction registers:**
  - 2024-25 NIA total A$635.00m (Iluka A$400m + A$75m; Solindo A$160m).
  - 2025-26 NIA total A$3,862.78m (15 transactions, 14 customers).
  - AIFFP: Solomon Islands Submarine Cable loan A$33.95m, up to 40 years, 1.0% fixed.
- **Agency and ministerial pages:**
  - PM release of 5 March 2024: SEAIFF A$2bn.
  - EFA Future Made in Australia (FMA) page: NIA facility list.
  - EFA defence page: US$3bn Defence Industry Growth Facility.
  - foreigninvestment.gov.au: FIRB is non-statutory, established 1976.
  - ABF TCO page: updated 30/03/2026.
- **NEIS ledger rows** FIN-021, 023, 029, 030, 033, 038 and 045 match the award_information and sector rows. Chichester is 2 x A$45m = A$90m; Hudson Creek is 25.9 + 7.4 + 3.7 = A$37m.

### Corrections made

1. **Committee id for Legal and Constitutional Affairs.** aus48_sen_lc_leg does not exist; the master id is **aus48_sen_lca_leg**. Corrected in 2 institution_program_role rows (SOCI, TCO).
2. **NAIF portfolio.** The FRL API lists the Department of Infrastructure, Transport, Regional Development, Communications, Sport and the Arts as administering the NAIF Act, so these changed:
   - The NAIF policymaker row moved from au_disr to **au_ditrdca** (now source_checked).
   - The NAIF Senate committee moved from aus48_sen_econ_leg to **aus48_sen_rrat_leg** in institution_program_role, the AU-SPAPP-NAIF account (senate_subcommittee_id) and program_appropriations.
   - AU-SPAPP-NAIF agency_code is set to the Infrastructure portfolio.
   - The au_finance responsible-Minister row is upgraded to source_checked.
3. **NAIF s 41 A$7bn.** fiscal_measure changed from `appropriated` to **`authorized`**, in programs.yml funding and in program_appropriations. This is a statutory ceiling of a special appropriation, consistent with the vocab and the other AU-SPAPP rows.
4. **EFA NIA 2025-26 register.** Per-customer amounts are now attributed in award_information and in the sector-node conditions. Freedom Fuels Australia (A$105.09m CfD) was missing from the researcher's customer list. The researcher's "15 customers" is corrected to 15 transactions / 14 customers.
5. **FIRB.**
   - Commencement of the 2020 reforms (2021-01-01) confirmed and added to history.
   - Act No. 72, 2025 identified.
   - The 2021 snapshot is now sourced to FATA Endnote 3.
6. **EMDG.** Commencement corrected to 2021-06-17 in the history, the snapshot note and the limitations.
7. **EFA NIA 2024 snapshot.** The note now flags that the 2022 start date of the Critical Minerals Facility is not in the cited EFA page.

### Left as is (could not refute or confirm)

- **Anti-dumping case facts** for AUS-ADCVD-SILICON-METAL and AUS-ADCVD-CABLES: industry.gov.au returned 403 to WebFetch too. These stay ai_extracted, and the cables record stays conflict_flagged. The P1 question remains.
- **AUS-ASCA:** no official source; stays ai_extracted.
- **AUS-DEFENCE-INDUSTRY-GRANTS:** the item 166 and BP2 text is confirmed, but the link to the current guidelines is not; stays ai_extracted.
- **Estimates-committee rows** for the other portfolios are consistent with the parliament batch's committee_institution allocations, but cite non-committee sources. They stay ai_extracted.
- **Unused sources:** au_efa_about and au_efa_infrastructure_page are not cited by any record or row. They were left for the merge step to drop.
- **Missing ids:** au_customs_act_pt_xva is still missing from the master authority list (P1 for the authorities batch). The principal NAIF Act has no legislation record: leg_major has only the 2021, 2023 and 2026 amendment Acts, so au-northern-australia-infrastructure-facility-act-2016 is still referenced but missing.

### Open questions: status after verification

- **P1 NIA attribution:** partly resolved. Amounts are known; which facility or legal basis each row falls under (FFSF vs SR arrangement vs Critical Minerals Facility) is still open.
- **P2 committee ids:** resolved, except that the Senate allocation resolution itself was not fetched.
- **P3 FIRB commencement:** resolved.
- **P3 EMDG commencement:** resolved.
