# Batch r2_parl46: Parliament gaps (46th Parliament committees, JSCTIG, bill referrals, estimates and authority rows)

New records only. Canonical files were not edited. `date_accessed` is 2026-12-20 throughout, as the brief set it. The work ran on 2026-12-21 after a session pause, including the FRL API re-queries and the Treasury PDF read.

## What was written

| File | Rows | Content |
|---|---|---|
| committees.yml | 9 | 46th Parliament (2019-07-02 to 2022-04-11): Senate Economics, Environment and Communications, FADT, FPA, RRAT and Legal and Constitutional Affairs legislation committees (`aus46_sen_{econ,ec,fadt,fpa,rrat,lca}_leg`), and the PJCIS (`aus46_jnt_pjcis`). Joint Standing Committee on Trade and Investment Growth for the 47th and 48th Parliaments (`aus47_jnt_jsctig`, `aus48_jnt_jsctig`). |
| legislation_committee.csv | 22 | Committee activity for 13 bills in congress 46 or 47 (listed below). |
| committee_institution.csv | 4 | estimates_allocation: `au_snowy` to FPA (47 and 48); `au_adrp` to Economics (47 and 48). |
| authority_committee.csv | 14 | `au_cis_authority` (Economics and E&C, 47 and 48); `au_adgsm` (LCA and SDL, 47 and 48); `au_customs_act_pt_xva` (LCA, 47 and 48); `au_nel` (E&C, 47 and 48); `au_crit_min_reserve_authority` (FADT 48); `au_dgr_act_2026` (Economics 48). |
| sources.csv | 20 | New source ids. None equals an authority, program or institution id. None reuses an existing id. |

All records are `ai_extracted` except one. The exception is the FIRPANS and FATA Fees 2020 "reported by" rows: I fetched and read the Treasury government response (May 2024). It names the Senate Committee on Economics report on both bills [Provisions]. aph.gov.au returned 403 throughout, including on WebFetch. Committee pages, Selection of Bills reports and Bills Digests were seen only as web-search summaries, and they are recorded as leads.

### Bills with new legislation_committee rows
- **46th Parliament:**
  - CEFC Amendment (Grid Reliability Fund) Bill 2020 (E&C; referred 2020-09-03; report November 2020)
  - FIRPANS 2020 and FATA Fees Imposition Amendment 2020 (Economics; reporting date 2020-11-26; report November 2020)
  - OEI 2021 and OEI (Regulatory Levies) 2021 (E&C; referred 2021-09-02; reported 2021-10-14)
  - SLACI 2020 (PJCIS advisory report September 2021; date conflict)
  - SLACIP 2022 (PJCIS; referred 2022-02-10; reported 2022-03-25)
- **47th Parliament:**
  - TLA (Electric Car Discount) 2022 (Economics; report September 2022)
  - OEI Legislation Amendment 2022 (E&C; referred 2022-10-27; tabled 2022-11-17)
  - NAIF (Miscellaneous Measures) 2023 (RRAT; referred 2023-03-30; report date not seen)
  - NVES 2024 and NVES (Consequential Amendments) 2024 (Selection of Bills Report No. 5 of 2024, 2024-05-16: committee unable to agree)
  - SOCI (Enhanced Response and Prevention) 2024 (PJCIS; referred 2024-10-09 or 10; reported 2024-11-18)

### Conflicts kept (both values in limitations)
- **SLACI 2020 PJCIS report date:** 2021-09-24 or 2021-09-29 (secondary sources). activity_date is left blank.
- **SOCI ERP 2024 referral:** 2024-10-09 (the Minister's letter, per the committee report) or 2024-10-10 (Bills Digest No. 28, 2024-25).
- **SOCI ERP 2024 reporting date:** the committee page requested 2024-11-18. Senator Ciccone's statement says 19 November was requested and is itself dated 2024-11-18.

## Not written, and why (missing evidence is not absence)

- **No legislation_committee rows** were written for these bills with congress 46 or 47. No referral was found, or none was searched within the WebSearch budget:
  - Appropriation Acts (No. 1) and (No. 2) 2024-25
  - Electricity Infrastructure Legislation Amendment Act 2025
  - EPBC Amendment (Reconsiderations) Act 2025
  - FATA Fees Imposition Amendment Acts 2022 and 2024
  - Fuel Security Act 2021 and Fuel Security (Consequential and Transitional Provisions) Act 2021
  - IR&D Amendment (IISA) Act 2021
  - NAIF Amendment (Extension and Other Measures) Act 2021
  - OEI (Consequential Amendments) Act 2021
  - TLA 2022 Measures No. 3 and No. 4
  - TLA (A Tax Plan for the COVID-19 Economic Recovery) Act 2020
  - TLA (Foreign Investment) Act 2024
- **Fuel Security Bill 2021.** It was introduced 2021-06-16 and passed both Houses 2021-06-22 (web-search summary). Two searches found no Senate committee referral. The requested institution_program_role row (authorizer, committee actor) for AUS-REFINERY-PRODUCTION-PAYMENT is therefore **not written**: no examining 46th-Parliament committee was sourced.
- **NAIF 2021.** A theyvoteforyou.org.au division titled "Reference to Committee" on 2021-05-13 was seen as a search title only (the fetch returned 403). Whether a referral motion was moved or agreed is unknown.
- **estimates_allocation rows for au_aemo, au_aemc, au_asl and au_ecmc.** None was written. None of these is a Commonwealth entity:
  - AEMO and ASL are companies owned by their members.
  - The AEMC was established under South Australian law.
  - The ECMC is a ministerial council.
  - Senate estimates allocations cover Commonwealth departments and agencies. No source was found showing any of these bodies is allocated to, or appears at, a Senate committee. A row would invent a relationship.
- **au_nepa and au_nopsema.** These were not created by another batch: there are no round-2 staging folders, and they are not in the canonical institutions.yml. No rows were written.
- **JSCTIG committee_institution rows.** None was written. The resolution of appointment was not read, so the portfolios or entities it names are unknown.

## Open questions

- **[P1]** Fetch the aph.gov.au bill homepages from an unblocked network, for example r6716/r6717, r6670, s1289, r6610, r7306, r7323, r6906, r6946, r7142 and r6897. Check the "Committee" sections of those homepages. Confirm or extend the rows above, especially:
  - the Fuel Security Bill 2021, which decides the AUS-REFINERY-PRODUCTION-PAYMENT authorizer row
  - the NAIF 2021 bill
- **[P1]** Read the 46th-Parliament Senate allocation resolution (Journals of the Senate, July 2019 and later changes). Add `formal_jurisdiction` portfolios and `committee_institution` rows for the 46th committees. The 2021-01-01 program snapshot falls in this Parliament.
- **[P2]** SLACI 2020 PJCIS report: settle 2021-09-24 or 2021-09-29 from the PJCIS report page, and add the referral date. Note the report also covered the statutory review of the SOCI Act 2018.
- **[P2]** SOCI ERP 2024: settle the referral date, 2024-10-09 or 2024-10-10.
- **[P2]** CIS authority: the FRL API lists DISR as administering the CIS instrument, but DCCEEW delivers and funds the program. Both the Economics and E&C rows are kept. Decide whether one should be dropped or relabelled.
- **[P2]** Snowy Hydro: confirm the Finance portfolio placement in the PBS. Check whether Snowy Hydro appears at E&C estimates.
- **[P2]** JSCTIG: read both resolutions of appointment (47th: House 2022-07-26, Senate 2022-07-27; 48th: House 2025-07-23, Senate 2025-07-24). Confirm the 47th-Parliament inquiries: "approach to negotiating trade and investment agreements", the "GreenEnergySuperpower" slug, and the FTA-utilisation inquiry.
- **[P3]** Committee names for the 46th Parliament are assumed to be the same as in the 47th. Verify them against the 46th-Parliament Standing Orders.
- **[P3]** NVES bills: check whether the Senate referred the bills after Selection of Bills Report No. 5 of 2024, or passed them the same day (2024-05-16).
- **[P3]** NAIF 2023 and TLA (Electric Car Discount) 2022: add the report tabling dates.

## Corrections for existing records

- **id** `au-export-finance-and-insurance-corporation-amendment-equity-investments-and-other-measures-act-2021` (legislation_committee row, committee `aus46_sen_fadt_leg`)
  - **field:** none
  - **old / new:** no change to values. The committee id this row references now exists in this batch's committees.yml, which resolves the critic's dangling-id item.
  - **source:** this batch
- **id** `au_dgr_act_2026` (authorities.yml)
  - **field:** `enacting_law.legislation_id`
  - **old:** `au-domestic-gas-reservation-act-2026`
  - **new:** no change proposed. Flag only: that legislation_id is not in the canonical legislation.yml. Either add the record (48th Parliament, No. 119, 2026; FRL C2026A00119, administering department DISR per the FRL API, re-queried 2026-12-21) or drop the key.
  - **source:** au_frl_api_admin_depts

## Verification

Adversarial verifier, 2026-12-21.

- **Parsing and references.** All files parse (python -I). Every legislation_id, committee_id, institution_id, authority_id and source_id resolves against the canonical files or this batch. No source URL clashes and no source id equals an entity id. Geography is valid on every row. The vocab values (jurisdiction_basis, relationship, committee_kind) are valid.
- **Re-fetched.**
  - Treasury government response PDF (au_tsy_gr_firpans_2020_report). It names the "Senate Committee on Economics" and the [Provisions] report on both 2020 bills, dated May 2024. It does not say whether the reporting committee was the Legislation or the References committee.
  - JSCTIG activity in the 47th Parliament is confirmed by a search lead: inquiries on trade negotiations (adopted 2023-08-09) and on FTA utilisation (final report 2024-12-05).
  - aph.gov.au is still blocked: a bill homepage returned 403 and the GridReliability inquiry URL returned 404 after a redirect.
- **Corrections.** The two FIRPANS / FATA Fees "reported by" rows were downgraded from source_checked to ai_extracted, with a limitation recorded. Attributing them to aus46_sen_econ_leg rather than the References committee is inferred from the [Provisions] referral form. The batch now has no source_checked rows.
- **Not changed, still open.**
  - The 46th-Parliament committee dates (2019-07-02 to 2022-04-11) follow the canonical 47th-Parliament convention.
  - The SLACI 2020 report date and the SOCI 2024 referral date conflicts stay as recorded.
  - The CIS dual allocation (Economics and Environment and Communications) stays as two inferred rows.
  - The au_adgsm rows go to Legal and Constitutional Affairs because the Customs (Prohibited Exports) Regulations are administered by Home Affairs. ADGSM decisions are taken by the Resources Minister, so a reader should not take the LCA row to mean subject-matter jurisdiction.
- **Verdict:** pass with corrections.
