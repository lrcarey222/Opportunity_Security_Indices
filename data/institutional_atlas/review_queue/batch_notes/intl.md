# Staging notes: intl batch (international arrangements), 2026-12-13

Files: `international_arrangements.yml` (44 records), `arrangement_institution.csv` (63 rows), `sources.csv` (27 sources).
Verification: 17 records source_checked, 27 ai_extracted. Crosswalk rows: 16 source_checked, 47 ai_extracted.

## Research limits in this session
- The shared WebSearch budget was used up before this batch started, so no searches were run. Only known URLs were fetched.
- state.gov and commerce.gov returned HTTP 403, so FORGE, the Feb 2026 Critical Minerals Ministerial, Pax Silica, the Quad Oct 2026 release and IPEF status could not be checked.
- Records marked ai_extracted rest on `data/reference/partnership_evidence/*` (assessed 2026-11-06 to 11-17). Some of those rows cite secondary sources.

## Schema and vocabulary questions
1. **`status` has no vocabulary.** Values used here are `in_force`, `signed` (a non-binding instrument that is operative on signature), `operating`, `announced`, `under_negotiation`, `dormant` and `unknown`. Proposal: add `arrangement_statuses` to vocab.yml.
2. **Extra fields.** Each record also carries `description`, `status_note`, `as_of` and, on one record, `history`. These are not in DATA_DICTIONARY 2.7. Proposal: add them, or the merge should drop them.
3. **`bilateral_mechanism_id` is filled from two files.** Ids such as CCRM-, QUAD-, CSOL-, CBAT-M1/M4/M7 come from `plurilateral_mechanisms.csv`, not `bilateral_mechanisms.csv`. The field may need renaming to `partnership_mechanism_id`.
4. **Partners outside ISO3.** `partners` uses ISO3 codes plus `EUU` for the EU. Where the list is open-ended, free text is also used ("other MSP members", "IEA members").
5. **Three records have no US institution, or no crosswalk row.** The Malaysia MOU (CCRM-M6) and Thailand MOU (CCRM-M7) name no implementing US agency, so they have no crosswalk rows. CCRM-M6 and CCRM-M7 were signed by the President, and there is no EOP/White House institution id to link them to.
6. **`role` values.** The crosswalk uses lead, participant and financier. `counterpart_liaison` was not used.
7. **IPEF has no reuse id.** IA-IPEF-SUPPLY-CHAIN was minted because no mechanism row exists for it.

## Proposed new ids
- Arrangements: `IA-IPEF-SUPPLY-CHAIN`, `IA-SEMI-EXPORT-CONTROLS-NLD-JPN`, `IA-PAX-SILICA`. The last one shares `bilateral_mechanism_id` USIN-M7, which covers India's accession only.
- Authorities: none in the master list for the KORUS implementation act (P.L. 112-41) or the USMCA Implementation Act (P.L. 116-113). `authority_ids` is left empty on USKR-M1 and USCA-M1. Suggested ids: `korus_ia_2011`, `usmca_ia_2020`.
- Authorities: candidates for a `trade_act_1974_122` (balance-of-payments surcharge) id and an `atomic_energy_act_123` id, if nuclear cooperation agreements are added.

## Status changes found since 2025 (descriptive)
- **US-Japan CMA (2023).** Its 30D function lapsed when P.L. 119-21 ended 30D for vehicles acquired after 30 Sep 2025. No termination of the agreement was found.
- **IEEPA-based country deals (Japan, Korea, EU, Indonesia).** These were implemented through IEEPA and Section 232. EO 14345 for Japan was checked. Repository notes say the Feb 2026 Supreme Court ruling removed the IEEPA basis and that rates moved to Section 122 and then Section 301. That change is not re-checked here.
- **Section 232 used as a negotiating channel.** Proclamation 11001 (Jan 2026) directs Commerce and USTR to negotiate on processed critical minerals. That led to the Japan action plan (Mar 2026), the EU action plan (Apr 2026) and the ATCM talks. Proclamation 11052 (polysilicon, from 4 Dec 2026) sets partner caps and a route to equivalence arrangements.
- **New 2025-2026 bilateral critical-minerals frameworks.** Japan, Australia, Malaysia and Thailand (Oct 2025) were checked. The Feb 2026 batch of 11 frameworks is unverified.
- **MSP to FORGE (Feb 2026).** Reported, not verified. The EU-US TTC has had no meeting since Apr 2024.
- **New plurilateral excess-capacity statement (Oct 2026).** Signed by 15 economies.

## Open questions for reviewers
- **[legal]** Is the US-Japan CMA formally still in force, and does it have any function after 30D? Does the Ukraine fund agreement count as a treaty or an executive agreement under US practice?
- **[legal]** USKR-M2: the fact sheet (13 Nov 2025) says the strategic-investment MOU "is expected to be signed", but the repository records it as in force. Signing date needed. The record is flagged `conflict_flagged`.
- **[subject]** Confirm FORGE (name, date, membership, US lead bureau) and Pax Silica (launch date, text, signatories) from State Department sources.
- **[subject]** IPEF Supply Chain Agreement: is the US still participating in 2025-2026, and are the Council and the Crisis Response Network active?
- **[subject]** EXIM charter expiry (31 Dec 2026) and any extension in the FY2027 NDAA. This affects the EXIM rows (QUAD-M3, CBAT-M4, CCRM-M2, USAU-M2).
- **[subject]** Which US agency leads the US side of the Japan and Korea strategic investment MOUs? Commerce and the US Investment Accelerator are recorded, from repository notes.
- **[subject]** USAU-M2: confirm the EXIM, DoD (Department of War) and OSC delivery roles against US sources.

## Coverage gaps (not recorded)
- **Standards cooperation.** No NIST bilateral standards arrangements were found or recorded. NIST appears only via the TTC.
- **Investment screening.** No standalone CFIUS cooperation arrangements are recorded (for example, Treasury's outreach to partner screening regimes). Investment-screening commitments are recorded inside the EU, India, Japan, Malaysia, Thailand and Quad texts.
- **Export controls.** Beyond the unpublished US-NLD-JPN understanding, no export-control arrangements are recorded (Wassenaar, bilateral BIS MOUs).
- **Other omitted arrangements.** Civil nuclear 123 agreements and the Korea nuclear framework (USKR-M4/M8), US-India nuclear and energy-security tracks, other EXIM/DFC MOUs (KEXIM, EDC, NEXI bilateral), the US-UK Economic Prosperity Deal and other 2025-2026 reciprocal-trade frameworks were not recorded. The EU-level duplicates (USDE-M1..M5) were folded into the USEU rows.

## Verification

Fact-check pass, 2026-12-13. WebSearch was unavailable because the shared budget was used up. Only known official URLs, govinfo, the Federal Register API and the Supreme Court site were fetched. state.gov, commerce.gov, congress.gov and the USTR IPEF page returned HTTP 403.

**Structural checks**
- The YAML parses (44 records).
- The CSV headers match DATA_DICTIONARY 1.2 and 3.
- Every international_function, verification_status, conflict value, role, legal_form and arrangement_type is in the vocabulary.
- Every us_institution_id, authority_id, sector and crosswalk institution_id is in ids.yml or sectors.csv.
- Every source_id resolves.
- Open issue: on 10 records, `us_institution_ids` lists more agencies than the crosswalk has rows for: USKR-M2, USAU-M3, USIN-M3, USEU-M2, USCA-M3, CCRM-M9, CBAT-M1, JPKR-M6, IA-IPEF-SUPPLY-CHAIN and IA-SEMI-EXPORT-CONTROLS-NLD-JPN. No rows were added, because this pass may not add records.

**Claims checked**

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | CCRM-M8: US-Ukraine fund signed 30 Apr 2025, with DFC and Treasury roles | Confirmed | Treasury press release sb0126 |
| 2 | CCRM-M8: legal_form `treaty` | Corrected to `executive_agreement`. It was not sent to the US Senate; Ukraine ratified it as a treaty (both noted). The US$75m seed capital is unverified | Treasury release; US practice |
| 3 | IA-IPEF-SUPPLY-CHAIN: signed 14 Nov 2023, in force 24 Feb 2024, the three bodies, Commerce/ITA as US representative | Confirmed; record raised to source_checked. The 2025-26 status is still unknown | FR 2024-12240 (89 FR 47537) |
| 4 | IA-PAX-SILICA: exists, with the State Department involved | Confirmed. Launch date, signatories and India's accession date are unverifiable | EO 14413, Sec. 9(c) |
| 5 | USKR-M1: KORUS signed 30 Jun 2007; implementing act P.L. 112-41 | Confirmed (act approved 21 Oct 2011); raised to source_checked | P.L. 112-41, sec. 101 |
| 6 | USCA-M1: USMCA signed 30 Nov 2018; P.L. 116-113 | Confirmed. The Protocol of Amendment (10 Dec 2019) was added. The 2026 joint-review outcome is unverifiable | P.L. 116-113, secs. 3(9), 611 |
| 7 | IEEPA basis struck down in Feb 2026 (USJ-TRADE, USKR-M3, USEU-M1, CBAT-M7) | Confirmed: Learning Resources v. Trump, 20 Feb 2026 | Supreme Court slip-opinion list |
| 8 | Section 122 replacement | Confirmed: Proclamation 11012 (20 Feb 2026), 10% for 150 days. The 12.5% Section 301 rate is unverifiable | FR text of 91 FR 9339 |
| 9 | CSOL-M2: Proclamation 11052 signed 6 Aug 2026; 15% all-in caps (JPN, KOR, TWN, CHE, LIE, EU) and 10% for the UK from 4 Dec 2026; MIP equivalence routed through the Senior Counselor | Confirmed. The CBP crosswalk row was raised to source_checked (clause 2(a)). Mexico and Canada are Trade Agreement Partners for drawback only (noted) | FR 2026-16400 |
| 10 | CCRM-M3: Proclamation 11001 (14 Jan 2026), joint Commerce-USTR negotiation, price floors, 180 days | Confirmed | FR 2026-01045 |
| 11 | USAU-M7: 14 signatories and the US, 7 Oct 2026, no sectors named | Confirmed | USTR release (re-fetched) |
| 12 | EXIM charter ends 31 Dec 2026 (CBAT-M4, QUAD-M3) | Confirmed under P.L. 116-94 (CRS, May 2026). A 9 Dec 2026 HFSC minority release reports a five-year reauthorization in the FY2027 NDAA agreement, not yet enacted. Both recorded; status open | P.L. 116-94; HFSC release |
| 13 | USJ-DFCJBIC: DFC reauthorized by P.L. 119-60 | Confirmed: Title LXXXVII, DFC Modernization and Reauthorization Act of 2025 | P.L. 119-60 |
| 14 | CCRM-M1: MSP relaunched as FORGE on 4 Feb 2026 | Unverifiable: state.gov returned 403 and there are no FR hits for FORGE | none |
| 15 | CBAT-M4: Feb 2026 batch of 11 frameworks; US$14.8bn in EXIM letters of interest | Unverifiable. "Project Vault loan" was corrected to "Project Vault reserve" to match the repository row | none |
| 16 | CCRM-M9: US-DRC Strategic Partnership Agreement, Dec 2025 | Unverifiable (no FR hits) | none |
| 17 | USKR-M2: signing of the strategic-investment MOU | Unverifiable; the conflict flag is kept | none |

**Sources added to sources.csv:**
- New this pass: agency_treasury_ukraine_fund_2025, fr_2024_12240_ita_ipef, eo_14413, pl_112_41, pl_116_113.
- Copied from other batches: scotus_24_1287, procl_11012, pl_116_94, hfsc_dem_exim_ndaa27_release, pl_119_60.
