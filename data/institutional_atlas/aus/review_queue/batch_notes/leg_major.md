# Batch leg_major: notes (2026-12-20)

## What was done

- Listed Commonwealth Acts with the Federal Register of Legislation (FRL) titles API (`api.prod.legislation.gov.au/v1/titles`). For each Act
  this gave the register id, Act number, assent date, in-force status and originating ParlInfo bill id (`originatingBillUri`). The
  `versions` endpoint gave the compilation history of the CEFC, ARENA, OEI and NGER Acts.
- Downloaded and read the as-made text of 27 Acts from legislation.gov.au (the epub `document_1.html` behind each `/asmade/text` page).
  From this text the batch recorded the assent line, the s 2 commencement table (column 3 dates and Proclamation ids), the Minister's
  second reading speech dates printed at the end of each Act, and the cited sections.
- Wrote `legislation.yml` with 28 legislation records (27 enacted, 1 lapsed bill) and 72 provisions. 71 provisions are `source_checked`;
  the lapsed Grid Reliability Fund bill is `ai_extracted`.
- Wrote `provision_authority.csv` with 74 rows. Every authority id is a master id.
- Wrote `legislation_committee.csv` with 25 rows, all `ai_extracted`. aph.gov.au returned HTTP 403, so the dates come from web-search
  result snippets of the Senate committee pages.
- Wrote `sources.csv` with 36 sources.
- Parliament number is inferred from the House second reading speech date: 46 = before 2022-04-11, 47 = 2022-07-26 to 2025-03-28,
  48 = from 2025-07-22.
- Appropriation provisions record this Act's amount only, from the Schedule 1 and 2 portfolio summaries and outcome tables ($'000
  converted to AUD, plain figures = the Act's year). They use `fiscal_measure: appropriated`. No sums were made across Acts or years.

## Findings worth noting (descriptive)

- The PTC Act's actual title is **Future Made in Australia (Production Tax Credits and Other Measures) Act 2025** (No. 9, 2025). The IPS
  records for AUS-HYDROGEN-PTI and AUS-CRITICAL-MINERALS-PTI cite it as "(Production Tax Credits) Act 2025".
- The hydrogen offset (Sch 1) commenced 2026-01-01, tied to the GO Act starting on 2025-11-03. The critical minerals offset (Sch 2)
  commenced 2025-04-01. Both apply only to income years from 1 July 2027.
- CEFC: no Act titled "Clean Energy Finance Corporation Amendment" was made in 2021-2026. The $11.5 billion credit to the CEFC Special
  Account came through Schedule 8 of the **Treasury Laws Amendment (2022 Measures No. 4) Act 2023** (commenced 2023-06-24). That Act does
  not name Rewiring the Nation.
- ARENA: no ARENA-specific amendment Act was found. ARENA was amended by the FMIA Omnibus Act (Sch 2, including a new s 64 table of yearly
  maximum payments to 2038-39) and by the Climate Change (Consequential Amendments) Act 2022. No ARENA amendment *bill* that lapsed in
  2021-2026 was identified, but ParlInfo could not be searched.
- The **Electricity Infrastructure Legislation Amendment Act 2025** (No. 13, 2025) inserts Climate Change Act Part 4A. It makes the
  Commonwealth deliver CIS arrangements of at least 23 GW renewable and 9 GW clean dispatchable capacity by end-2030, and requires both
  Houses to approve any variation of the CIS IR&D Act s 33 instrument. This is relevant to `au_cis_authority`: the CIS rests on an IR&D
  Act s 33(1) instrument and is now conditioned by this Act.
- The Offshore Infrastructure Regulator is NOPSEMA acting in that capacity (OEI Act s 175).
- The Appropriation Act (No. 1) 2025-2026 followed the Supply Acts (No. 1) and (No. 2) 2025-2026 (No. 19 and No. 20, 2025, assent
  2025-03-27). Its amounts are therefore not full-year figures.
- The Appropriation Act (No. 1) 2026-2027 lists the Australian Energy Regulator and a National Environmental Protection Agency as separate
  CCEEW Portfolio entities.

## Not fetched / limits

- aph.gov.au and parlinfo.aph.gov.au returned HTTP 403 to WebFetch. Two follow-ups were then blocked by the session's permission
  classifier: a curl retry of aph.gov.au, and a WebFetch of an APO mirror of the committee report. Neither was pursued further.
  As a result, bill homepages, Bills Digests, explanatory memoranda, introduction dates, Senate amendments and committee pages were not
  read.
- Appropriation Acts (No. 3)/(No. 4) and the Supply Acts were not read.
- Not recorded: the contents of OEI Legislation Amendment Act 2022 items, Safeguard Act Sch 1 Part 2A items, NVES consequential items, and
  the GO Rules and Regulations (F2025L01281, F2025L01267, F2026L01217).

## Open questions for a human reviewer

1. **(P1)** Confirm the committee referrals and report dates in `legislation_committee.csv` against aph.gov.au. All rows are snippet-based.
   - FMIA and Omnibus: Economics Legislation, referred 2024-07-04.
   - PTC: Economics Legislation, referred 2024-11-28, report January 2025.
   - GO bills: Environment and Communications Legislation, report October 2024; referral date not seen; which of the three bills were
     covered is unconfirmed.
   - NRFC: Economics Legislation, referred 2022-12-01; final report date not seen.
   - Safeguard: Environment and Communications Legislation, 2022-12-01 to 2023-03-06.
   - Climate Change bills: Environment and Communications Legislation, 2022-07-28 to 2022-08-31.
   - NZEA: Finance and Public Administration Legislation, 2024-03-27 to 2024-05-13.
2. **(P1)** No committee activity was found for the NVES bills (2024), the Electric Car Discount bill (2022), the OEI bills (2021), TLA
   2022 Measures No. 4 or the EILA 2025 bill. Check whether they were referred. Missing evidence is not absence of a referral.
3. **(P1)** Confirm the committee ids minted here per the convention: `aus47_sen_ec_leg` (Senate Environment and Communications
   Legislation) and `aus47_sen_fpa_leg` (Senate Finance and Public Administration Legislation). They are not in the master list. Align
   them with the committees batch.
4. **(P2)** Grid Reliability Fund Bill 2020 (r6581): confirm "Not Proceeding", the lapse date (assumed dissolution 2022-04-11) and the $1
   billion figure. Also confirm no ARENA amendment bill lapsed in 2021-2026.
5. **(P2)** Is the $11.5 billion CEFC credit (TLA 2022 Measures No. 4, Sch 8) the legislative vehicle for Rewiring the Nation? Budget
   papers or the EM are needed. The Act is silent.
6. **(P2)** NVES administering department: the provisions tag `au_ditrdca` because the Act says only "the Department". Confirm against
   the Administrative Arrangements Order.
7. **(P2)** Tagging choices to review:
   - EILA 2025 CIS provision: tagged solar, wind and batteries (the Act names no technology).
   - GO Part 4: tagged solar and wind only.
   - ECD FBT exemption: uses the IPS `investment_tax_credit` instrument id, but the measure is a tax exemption.
8. **(P3)** IPS title mismatch for the PTC Act (see above). Consider correcting `source_ids` in `data/reference/industrial_policy/aus/records.yml`.
9. **(P3)** The Net Zero Economy Authority (Transitional Provisions) Act received assent (2024-09-05) before the principal Act
   (2024-09-17). The FRL data is as recorded; no action needed unless the FRL is wrong.
10. **(P3)** Other 2025-2026 Acts were seen in passing but are outside this batch:
    - Domestic Gas Reservation Act 2026 and companions
    - Export Finance and Insurance Corporation Amendment (Strategic Reserve) Act 2026
    - Appropriation (Fuel Security Response) Acts (No. 1) and (No. 2) 2025-2026

    Check that the gas, critical minerals reserve and fuel security batches pick them up.

## Verification

Adversarial verifier pass, 2026-12-20.

### What was re-checked against primary sources

- **All 27 enacted Acts.** Re-fetched the Federal Register of Legislation titles API record for each. Title, Act number, Royal Assent date and originating ParlInfo bill id match the batch for every Act, and all are `InForce` on the FRL.
- **Commencement tables.** Re-read the as-made text on legislation.gov.au for 22 Acts. Commencement was confirmed for:
  - FMIA, Omnibus, PTC, NRFC, NZEA, NZEA (TP), Climate Change (Consequential), Safeguard, NVES, ECD, OEI 2021, TLA 2022 M4, EILA 2025, GO consequential, and the six Appropriation Acts.
  - The four commencement Proclamations, each read: F2024N01129 fixes NZEA at 2024-12-11; F2023N00275 fixes NRFC at 2023-09-18; F2025N00832 fixes GO at 2025-11-03; F2023N00250 fixes Safeguard Sch 4 Pt 2 at 2023-09-04.
- **Material amounts and thresholds**, all confirmed in the Act text:
  - ARENA s 64 yearly maxima table (2025-26 to 2036-37).
  - CEFC s 46(1)(ea) $11.5 billion (TLA 2022 M4 Sch 8).
  - NRFC s 52: $5 billion on commencement plus $10 billion by determinations before 2 July 2029.
  - Hydrogen offset of $2/kg for income years from 1 July 2027 ending before 1 July 2040.
  - Critical minerals offset of 10% of expenditure, with a 10-year registration window from 1 July 2027 to 30 June 2040.
  - Safeguard 1,233 Mt budget.
  - IR&D Act s 33(2) coal/gas carve-out (Safeguard Sch 1 item 66G).
  - FMIA s 10A coal/oil/gas exclusion and the s 8 note listing consultable entities.
  - EILA Sch 2 (Climate Change Act ss 15B-15D: 23 GW + 9 GW by end-2030; both Houses must approve variation of the CIS s 33(1) instrument).
  - OEI s 175 (Regulator = NOPSEMA).
- **Appropriation lines.** Every one of the 30 lines was found verbatim in the as-made Schedules. The ARENA, CEFC, NRFC, NZEA, AER and DCCEEW Outcome 1 rows were read in context. The amounts are this Act's plain figures, not the italic prior-year figures.
- **Vocabulary and ids.**
  - Every enumerated value (`legislative_status`, `bill_type`, `category`, `effect`, `financial_forms`, `fiscal_measure`, sectors, instruments, techs) is in the vocab or config lists.
  - Every `institutions_affected` and `authority_id` is a master id.
  - Every `source_id` used has a sources.csv row, and no source is unused.

### Corrections made

1. **Appropriation Acts (No. 1) and (No. 2) 2025-2026 provisions:** `effective_date` changed from 2025-10-30 to **2025-10-29**. Both Acts commence on the day of Royal Assent (s 2 table, column 3: 29 October 2025). The change covers 10 provisions plus their provenance, and 5 provision_authority rows.
2. **OEI Act 2021 `:ch5` provision:** the section reference is corrected. The Regulator's functions and powers are in Chapter 5 Part 2 Division 2 (ss 175-184), not "Chapter 4 Part 2". The old value is noted in limitations.
3. **NZEA (Transitional Provisions) Act `:sch1`:** `effect` changed from `amends` to `conditions` in legislation.yml and provision_authority.csv. The Act contains only application, saving and transitional provisions and rules, and does not amend the NZEA Act.
4. **GO consequential Act, RET row:** a limitation was added. Sch 1 Part 4 commences on the first 1 January on or after GO commencement (2026-01-01 by computation), while Part 5 commenced 2025-11-03.
5. **legislation_committee.csv activity values:**
   - Normalised to the US crosswalk strings: `referred to` (9 rows) and `reported by` (11 rows). The original wording is kept in limitations.
   - The 5 progress-report and extension rows keep their free-text activity, because no US value fits. A reviewer should choose a value.

### Not changed and still open

- **legislation_committee (25 rows) stays `ai_extracted`.** aph.gov.au still returns HTTP 403 to WebFetch (retested: FPA NZEA inquiry page). No committee referral or report date could be confirmed. P1 stands.
- **Committee id alignment.** `aus47_sen_ec_leg` and `aus47_sen_fpa_leg` do exist in the parliament batch's committees.yml, so P1 question 3 is resolved: they are referenced ids, not missing ones.
- **Grid Reliability Fund Bill 2020 (r6581)** stays `ai_extracted`, with `lapsed` status and the reported $1 billion. Bills are not on the FRL and ParlInfo is unreachable. P2.
- **Parliament number for the 2025-26 Appropriation Acts.** 48 is consistent with the second reading speeches (House 2025-07-30, Senate 2025-10-27). Whether the earlier March 2025 Appropriation Bills lapsed at dissolution was not checked. P3.
- **Tagging inferences** are left as researcher choices and flagged. P2.
  - EILA Sch 2 tagged solar/wind/batteries: the Act says only "renewable generation" and "clean dispatchable" capacity.
  - ECD tagged with `investment_tax_credit`: this mirrors the IPS archetype, and no FBT-exemption instrument id exists.
- **No invented records were found.** Nothing was deleted.
