# Staging batch prog_energy_reg: notes

Batch scope: programs for electricity market rules, renewables obligations, the Safeguard Mechanism, approvals and the nuclear prohibition.
as_of 2026-12-20. A generator script built the files (it was in the agent scratchpad and is not part of the repo). All YAML and CSV files were checked: they parse, and the vocab, column count and source_id checks pass.

## Files

- `programs.yml`: 11 programs. AUS-CIS, AUS-RET, AUS-NEM-MARKET-RULES, AUS-DER-STANDARDS, AUS-STATE-ENERGY-AGREEMENTS, AUS-STATE-RENEWABLE-AUCTIONS, AUS-OFFSHORE-WIND-ACT, AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER, AUS-SAFEGUARD-MECHANISM and AUS-NUCLEAR-PROHIBITION are IPS records. AUS-EPBC-APPROVALS is Atlas-minted.
- `program_sector_node.csv` (50 rows), `program_instrument.csv` (17), `program_authority.csv` (20), `institution_program_role.csv` (46), `ips_mapping_review.csv` (23).
- `program_budget_account.csv`, `program_appropriations.csv` and `program_evidence.csv` contain headers only. No Portfolio Budget Statements program could be fetched (see below). The Evidence Base has no study on these programs. The only related item is geddes2018multiple-pc1, which names the RET as a complementary policy to the CEFC, and that is too thin to link.
- `sources.csv`: 30 sources.

## What was checked against primary text (fetched this session)

The Federal Register of Legislation works through `api.prod.legislation.gov.au/v1/titles` and `versions/find`. PDFs are at `https://www.legislation.gov.au/<id>/<start>/<retroStart>/text/original/pdf`, with `/pdf/1` and `/pdf/2` for compilations in several volumes. As-made texts are at `/<id>/asmade/<date>/text/original/pdf`. The texts read:

- the Electricity Infrastructure Legislation Amendment Act 2025 (No. 13, 2025): Climate Change Act Part 4A, which sets the CIS floor of 23 GW renewable plus 9 GW clean dispatchable capacity by end-2030 and requires both Houses to approve any variation of the program instrument
- the CIS Program Instrument F2023L01481 (compilation F2024C00682)
- the RE(E) Act (compilation 34) and the RE(E) Regulations (compilation 91)
- the Safeguard Mechanism (Crediting) Amendment Act 2023 and the Safeguard Rule (compilation 13)
- the OEI Act 2021 (compilation 4) and the 6 declared-area instruments
- the EPBC Act (compilation 70, volume 1)
- the Environment Protection Reform Act 2025, the NEPA Act 2025 and the two EPR commencement proclamations
- the ARPANS Act (compilation 15)

Also read:

- Budget Paper No. 3 2025-26, environment part: the CIS payment to NSW is shown as nfp for 2024-25 to 2028-29, and Marinus Link $27.5m.
- federalfinancialrelations.gov.au agreement pages: CIS NSW (with the redacted schedule PDF), Marinus/Tarraleah ($486.00m) and Vic REZ Stage 1 ($101.00m).
- Secondary sources: the DCCEEW Tender 7 release, through the Mirage News mirror, and the pv magazine article on Tender 9.

## What could not be fetched

These returned 403 or timed out to both curl and WebFetch: dcceew.gov.au (including the PBS PDF), asl.org.au, aemc.gov.au, aeic.gov.au, pbo.gov.au, finance.gov.au, legislation.nsw.gov.au and legislation.act.gov.au.

Records and rows that depend on them are marked `ai_extracted`:

- AUS-NEM-MARKET-RULES
- AUS-DER-STANDARDS (NER part)
- AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER
- AUS-STATE-RENEWABLE-AUCTIONS
- the CIS Tender 1-6 and 8 figures, which come only from the article URLs and titles in the ausub ledger config

## Conventions used (for review)

- **Snapshots.** `not_yet_in_force` is used as both status and change when the instrument did not yet exist on the snapshot date.
- **Hydrogen stage.** Hydrogen production under the Safeguard Rule (items 99-100) is mapped to Green Hydrogen / Refining. Nuclear installation types map to stages as follows: power plant = Deployment, enrichment = Refining, fuel fabrication = Components, reprocessing = Recovery.
- **Critical-mineral rows.** Safeguard rows for rare earths and copper use `sector_id critical_minerals` with a blank tech.
- **Instrument for prohibitions.** The nuclear prohibition uses instrument `permitting_reform`, because the list has no instrument for a prohibition. The IPS record uses `strategy_or_announcement`.
- **Committee ids.** These follow the parliament batch ids: aus47_sen_ec_leg, aus48_sen_ec_leg, aus48_sen_econ_leg (NOPSEMA) and aus47_hor_select_nuclear. Authorizer rows rest on the committee's subject-matter allocation, not a checked bill referral.
- **Cumulative CIS capacity.** No cumulative CIS GW figure is recorded. The legislated floor (32 GW) and the government-announced total (40 GW) are different measures, not a conflict.

## Open questions for a human reviewer

1. (P1) **CIS budget account and funding_type.** Fetch the DCCEEW 2025-26 or 2026-27 PBS and identify the outcome and program for CIS, the AEIC and the energy FFA schedules. Add `program_budget_account` rows, using AU-DCCEEW-<x.y> ids from the accounts batch, and the CER program for the RET and Safeguard administration. funding_type for CIS, AEIC and the state agreements is currently `unknown`.
2. (P1) **CIS tenders.** Confirm the tender list and outcomes for Tenders 1-9 (GW, GWh, project counts, dates) from the DCCEEW closed-tenders page or ASL. Also confirm the 40 GW split (reported as 26 GW generation and 14 GW dispatchable; not verified), the CISA revenue floor and ceiling terms, and the merit criteria. The IPS Wind/Solar Assembly mappings stay `not_reviewed` until the merit criteria are read.
3. (P1) **ASL name.** AusEnergy Services Limited (ASL) is the current name of AEMO Services Ltd. Confirm the rename and update the label for master id au_asl. Confirm whether ASL acts as the NSW Consumer Trustee.
4. (P2) **CIS state agreements.** Agreements with other states are reported in secondary sources as Renewable Energy Transformation Agreements, and only the NSW FFA schedule was found. Check for agreements with Victoria, South Australia, Western Australia, Tasmania and the ACT, and decide whether they belong under AUS-CIS or AUS-STATE-ENERGY-AGREEMENTS.
5. (P2) **IPS source agreements.** The 2020 Energy and Emissions Reduction Agreements (NSW, SA, Tas) that the IPS record cites were not found on the FFR site. Locate the text, for example on energy.gov.au.
6. (P2) **AEIC.** Find the legal basis (instrument of appointment or terms of reference) and the funding line. The record is built entirely from search summaries.
7. (P2) **NER rules.** Verify the names, numbers and commencement dates (2021-10-24 WDR, 2024-06-03 IRP, 2021-12-18 DER standards) of the AEMC rules.
8. (P2) **EPBC reform commencement.** Find out which Environment Protection Reform Act items have commenced, by checking the proclamation item lists and the December 2026 transitional rules F2026L01545. The NEPA has no master institution id (see ids_referenced_missing).
9. (P3) **Naval propulsion exception.** Identify which Act inserted EPBC s 140A(2) and ARPANS s 10(1A).
10. (P3) **State nuclear bans.** Check the current status of the bans in NSW, Victoria, Queensland and WA.
11. (P3) **Background-knowledge dates.** These dates come from background knowledge and were not read: Safeguard valid_from 2016-07-01, EPBC commencement 2000-07-16, water trigger 2013-06-22 and ARPANS 1999-02-05.
12. (P3) **Declared offshore areas.** The declared-area instruments do not name regions. Add the region names (Gippsland, Hunter, Southern Ocean, Illawarra, Bass Strait, Indian Ocean/Bunbury) from DCCEEW if they are wanted.

## ids referenced but not in the master list

- au_nepa (National Environmental Protection Agency, established 2026-07-01). Mentioned in text only.
- au_ffr_act_2009 (Federal Financial Relations Act 2009). Named in limitations only.
- au_epr_act_2025 (Environment Protection Reform Act 2025, as an authority). Its EPBC amendments are recorded against au_epbc_act_1999 instead.
- NOPTA / Offshore Infrastructure Registrar. Not recorded.
- State Acts: the NSW EII Act 2020, Vic Act 56/2017 and the ACT 2011 feed-in Act. Named in text only.

## Verification

Adversarial verification on 2026-12-21. Sources were re-fetched from the Federal Register of Legislation, through the titles and versions API and as-made or compiled PDFs. Also re-fetched: federalfinancialrelations.gov.au, Budget Paper No. 3 2025-26, the Mirage News mirror of the DCCEEW release, and pv magazine. aemc.gov.au still returns 403.

**Confirmed against primary text (about 30 claims):**

- **CIS legal basis.** Act No. 13, 2025 (assent 2025-02-20, commenced on assent): Climate Change Act ss 15B-15D, the 23 GW / 9 GW floor, s 15C(2) Climate Change Authority advice, and s 15D approval by both Houses. CIS Instrument F2023L01481: made 2023-11-07 under IRDA s 33, with s 5(1)-(4) and s 6 as recorded.
- **CIS NSW schedule.** 550 MW; 2023-10-06 to 2039-12-31; funding redacted; Additional Terms cl. 2-3 (battery or LGC-eligible projects; no fossil gas or demand response).
- **RE(E) Act.** No. 174, 2000, assent 2000-12-21. s 17 sources, the s 40 table, and the latest amendment by Act No. 123, 2024.
- **RE(E) Regulations.** reg 20ACA (5-100 kWh); reg 20AC inverter clause for AS/NZS 4777.2:2020.
- **Safeguard Act.** No. 14, 2023, assent 2023-04-11. s 3(2): 1,233 Mt, 100 Mt, zero after 2049. s 22XNA, and s 22XS(1C)-(1D).
- **Safeguard Rule.** Threshold 100,000; s 32 decline rate 0.049; Sch 1 item numbers; F2015L01637 and F2023L00528 dates.
- **OEI Act.** No. 120, 2021, assent 2021-12-02, commenced 2022-06-02. NOPSEMA is the Regulator. s 310. Six declaration dates and three surrender instruments.
- **EPR and NEPA Acts.** Nos 68 and 69, 2025, both assented 2025-12-01. Proclamations fixing 2026-02-20 and 2026-08-24.
- **EPBC Act.** s 140A(2) and s 33C appear in compilation 70.
- **FFR schedules.** Marinus/Tarraleah $486.00m (2022-04-03 to 2030-06-30). Vic REZ $101.00m (2025-08-01 to 2027-06-30, varied Oct 2026).
- **BP3.** Marinus $27.5m in 2024-25; CIS shown as nfp.
- **CIS Tenders 7 and 9.** Figures confirmed in the secondary sources.

**Corrected:**

1. **EPR Act commencement (material).** The batch said the reform was "commencing in tranches" at 2026-12-20, and that s 21 still referred to nuclear actions. Under EPR Act s 2(1) item 2, any Sch 1 Part 1-2 item not proclaimed within 12 months of assent commences the next day, which is 2026-12-01. There is no third proclamation on the Register. On the Register, compilation 70 ends on 2026-12-01, and the December Commencements Transitional Rules apply. So "nuclear action" became "radiological exposure action" on 2026-12-01. Updated: the AUS-EPBC-APPROVALS status_note, objective, history, snapshot, provenance and effective_date; the AUS-NUCLEAR-PROHIBITION eligibility; and the EPBC uranium sector row.
2. **s 33C commencement.** Item 85 commenced 2026-08-24 under Proclamation No. 2, not 2026-02-20. The program_authority row was corrected and upgraded to source_checked.
3. **Water trigger.** s 24D covered only coal seam gas from 2013-06-22. It was extended to all unconventional gas development from 2023-12-15 by the Nature Repair (Consequential Amendments) Act 2023 (No. 122, 2023, Sch 2). The Gas sector row and the 2024 snapshot were corrected, and a new source au_nrca_act_2023 was added.
4. **Naval nuclear propulsion exceptions (resolves open question 9).** They were inserted by the Defence Legislation Amendment (Naval Nuclear Propulsion) Act 2023 (No. 48, 2023, assent 2023-07-03, commenced 2023-07-04), as shown in the EPBC and ARPANS endnotes. New source au_dlanp_act_2023. The nuclear-prohibition snapshots changed:
   - 2024-01-01: `unchanged` to `restricted` (the exception narrows the prohibition).
   - 2026-12-20: `unchanged` to `expanded` (s 33C, and s 177AE(4), which bars s 140A actions from bioregional plan priority actions).
5. **Background dates now confirmed from endnotes (resolves most of open question 11).** EPBC commencement 2000-07-16, ARPANS 1999-02-05, water trigger 2013-06-22, Safeguard Rule 2016-07-01. The ARPANS program_authority row was upgraded to source_checked.
6. **Safeguard sector rows.** valid_from was set to 2016-07-01 for all rows; it was 2023-07-01 on the critical-mineral and hydrogen rows. The limitations now record when each production variable was added:
   - silicon, copper and nickel: F2020L01275
   - lithium hydroxide: F2023L01364
   - lithium ore and hydrogen: F2024L00478
   - rare earths: F2024L01063

   Sch 1 "item 2" was wrong (item 2 is Structure); the run-of-mine coal citation is item 17. The decline-rate schedule was transcribed: 0.049 to FY 2029-30, then 0.03285.
7. **RET.** The 2021 snapshot said "33,000 GWh from 2020-21 onward". The table is by calendar year: 33,850 for 2020, then 33,000 for each year 2021-2030. The commencement dates of the amending regulations were added: 2025-06-28 and 2026-10-01.
8. **BP3 page references.** Table 2.9.1 is on pp. 84-85, the CIS note on pp. 87-88 and the Marinus note on p. 94. These were cited as p. 86, pp. 86-87 and p. 88.
9. **Marinus/Tarraleah funding.** fiscal_year changed from 2022-23 to 2021-22 as the start of the schedule term, because the schedule starts 2022-04-03. A note was added that the page gives no annual split.
10. **Safeguard and the CER Act (Sch 3).** The verifier read Sch 3. It amends only definitions, so the row's limitation now says it does not evidence the governance relation. The row stays ai_extracted.

**Nothing deleted.** No invented records were found. The ids, enums and sources check passes, and the YAML and CSVs parse.

**Remaining concerns for the reviewer:**

- (P1) The NEM rules, DER standards (NER part), AEIC and state auction records remain ai_extracted, because AEMC, AEIC and DCCEEW pages are still 403.
- (P1) The CIS Tender 1-6 and 8 figures still come from unfetched titles.
- (P2) The 2026-12-01 default commencement is a legal inference from s 2 plus the Register metadata. Confirm it once EPBC compilation 71 is registered.
- (P3) The `restricted` and `expanded` snapshot codes for the nuclear prohibition are analyst judgements about the direction of scope.
