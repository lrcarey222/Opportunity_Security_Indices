# Batch auth_finance_tax: authorities for finance, tax, grants and procurement

As of 2026-12-20. Descriptive records only.

## What was done

- Wrote `authorities.yml` with 21 records: the 20 master authority ids assigned to this batch, plus `au_irda_1986` (also a master id), which `au_cis_authority` and the RDTI rely on. No new authority ids were minted.
- Wrote `institution_authority.csv` with 51 rows: decision makers, administering departments as listed on the Federal Register, and implementers.
- Wrote `sources.csv` with 31 rows. Five of them (`au_act_fmia_2024`, `au_act_ptc_2025`, `au_act_ecd_2022`, `au_frl_api_admin_depts`, `au_frl_titles_api`) are copied unchanged from `data/institutional_atlas/aus/sources/sources.csv`.
- Primary sources came from legislation.gov.au: compiled Act text from the epub document behind `/<id>/latest/text`, endnotes for legislation and amendment history, and the Register API (`api.prod.legislation.gov.au/v1/titles`) for title ids, administering departments and instrument names. Records are `source_checked` where the fetched text states the field values. Each record's `limitations` lists what was not read. Rows that depend on inference are `ai_extracted`.
- Ran checks: every enumerated value is in `aus/vocab.yml` or `instruments.csv`, every institution id is a master id, and every source id used has a row in `sources.csv`. The YAML and CSV files parse.

## Key findings (for other batches)

- **Critical Minerals Strategic Reserve has been legislated.** The Export Finance and Insurance Corporation Amendment (Strategic Reserve) Act 2026 (No. 21, 2026; assent 2026-04-01; commenced 2026-04-02) added an EFIC Strategic Reserve function (s 7(1)(dh)) and s 23BA (SR arrangements to buy, sell, transport or store strategic materials). Every Strategic Reserve transaction must be referred to the Minister and go through Part 5 national-interest approval or direction. Under s 66AA the Commonwealth bears the liabilities and receives the receipts. The Commonwealth Procurement Rules do not apply to this function. The Act sets no funding amount.
- **Capacity Investment Scheme legal basis.** The scheme rests on the Industry Research and Development (Capacity Investment Scheme Program) Instrument 2023 (F2023L01481), made under IR&D Act s 33 and amended by F2024L00396. Arrangements are made under IR&D Act s 34. It does not rest on an FF(SP) item or a dedicated Act.
- **Production tax incentives.** Both are in the ITAA 1997, inserted by No. 9, 2025.
  - Hydrogen (Div 421): commenced 2026-01-01; $2/kg for income years from 1 July 2027 to 30 June 2040.
  - Critical minerals (Div 419): commenced 2025-04-01; 10% of processing expenditure over the same period.
  - Neither Division has been amended since enactment (ITAA compilation C2026C00558).
- **NAIF time limit.** The decision deadline was extended from 30 June 2026 to 30 June 2036 by No. 60, 2026, which commenced 2026-07-01.
- **NRFC credits.** $5bn was credited on commencement. A further $10bn must be credited before 2 July 2029. The Priority Areas Declaration 2026 and the Investment Mandate Direction 2026 (both 2026-04-03) replaced the 2023 instruments.
- **ARENA funding.** The special appropriation now runs to 2038-39 under the s 64 table. Amounts set by regulation are capped at $3.98bn in total.
- **FBT EV exemption.** Plug-in hybrids were removed for benefits provided from 1 April 2025, with a transitional rule for commitments made before that date.

## Could not fetch / not done

- aph.gov.au and ParlInfo were not attempted. No explanatory memoranda or Bills Digests were read, so links between statutory amounts and named programs (such as Rewiring the Nation and the CEFC s 46(1)(ea) credit of $11.5bn) are flagged rather than asserted.
- Not read, identified by title only: the Investment Mandate directions for CEFC, NRFC and NAIF; the Commonwealth Grants Rules and Principles 2024; EMDG Rules 2021; the body of the AIP Rules 2026; and all IR&D s 33 instruments except the CIS instrument.
- The Green Aluminium Production Credit has no authority record. A Register title search for "Green Aluminium" and "Production Credit" returned nothing. Its legal basis is unknown; it may be proposed or administrative only.
- Budget papers and annual reports were not used, so no outlays, commitments or NIA allocations are recorded.

## Open questions for a human reviewer

1. **(P1)** Critical Minerals Strategic Reserve: what funding has been appropriated or allocated? Have any s 29 class directions, s 27 approvals or s 23BA(3) determinations been made, and which Minister acts? Para (c) of the strategic material definition needs a full read.
2. **(P1)** Capacity Investment Scheme: who made the s 33 instrument (delegated Minister under s 33(6)?), which entity enters CIS underwriting agreements, and what are the roles of AEMO Services Ltd and the Commonwealth-State CIS agreements? These rows are `ai_extracted`.
3. **(P1)** National Interest Account: confirm the Ministerial directions and approvals behind the Critical Minerals Facility and other NIA programs. The Act sets no Part 5 exposure cap.
4. **(P2)** Green Aluminium Production Credit: what is its legal basis and status (legislated, or Budget measure only)?
5. **(P2)** CEFC: has further money been appropriated to the Special Account under s 46(2)? Is s 46(1)(ea) the Rewiring the Nation money (check the explanatory memorandum for No. 29, 2023)?
6. **(P2)** FF(SP) Regulations: the brief refers to "Regulations 2018", but the Register title is the Financial Framework (Supplementary Powers) Regulations 1997 (F1997B02816). Item numbers (167, 453, 607, 627-629, 640, 705, 716, 721) were read from a flattened table and should be checked against the compilation PDF. The keyword search may have missed relevant items.
7. **(P2)** RDTI: what is the effect of No. 58, 2026 on ss 355-25 and 355-30, and did the RDTI first review happen?
8. **(P2)** Have the s 91 NRFC review (due 31 Dec 2026) and the s 106A EMDG review (due by 2026-06-17) been completed?
9. **(P3)** Snowy Hydro: who are the shareholder Ministers, and under what appropriation were Snowy 2.0 equity injections and the 2018 share acquisition made? The vocabulary has no shareholder relation, so no institution row was recorded for au_snowy.
10. **(P3)** FMIA Act: have any rules (s 15), Future Made in Australia plan rules, or HPTO/CMPTI community benefit rules been made? Name searches found none, which is not evidence that none exist.
11. **(P3)** The Australian Industry Participation Authority has no master institution id. It is listed under ids_referenced_missing.

## Verification

Adversarial verifier pass, 2026-12-21. All re-fetches came from the Federal Register of Legislation API (`api.prod.legislation.gov.au/v1`): titles, versions/find, and documents (epub of the latest compilation or as-made text). aph.gov.au was not used.

**Verdict: the batch holds up.** No invented records or rows were found and nothing was deleted. Each legal-status, Act-number, assent-date, compilation-id and section claim that was re-checked matched the primary source. One material omission was corrected (CMPTI regulations), and several flags were resolved or tightened.

### Re-checked against primary sources (all confirmed unless noted)

1. **Act numbers and assent dates.** Checked for all 45 enacting and amending Acts cited, through Register title metadata (year, number, makingDate, status InForce). This includes No. 21, 2026 (assent 2026-04-01), No. 60, 2026 (2026-06-30), No. 58, 2026 (2026-06-30), No. 9, 2025, No. 119/120, 2024, No. 104, 2012, No. 151, 2011, No. 12, 2023, No. 148, 1991, No. 41, 2016 and No. 154, 1997.
2. **Register ids and status of 27 instruments.** These include F2023L01023, F2025L00320, F2026L01233, F2026L00416/7, F2025L01577, F2023L01671, F2026L01000, F2023L01481, F2024L00396 (an amending instrument, now spent), the eleven IR&D s 33 instruments, F1997B02816, F2025L01263, F2024L00854, F2026L00222 and F2021L00509.
3. **Latest compilation ids for 18 Acts or instruments.** Every compilation id in sources.csv is the current latest version, including C2026C00166 (EFIC), C2026C00281 (NAIF), C2026C00558 (ITAA 1997), C2026C00499 (PGPA), C2026C00332 (FBTAA) and F2026C01282 (FF(SP) Regs).
4. **Administering departments for 18 Acts.** Checked through the Register expand. All match, and FFSP Act and Snowy Act have none.
5. **EFIC Act.**
   - Confirmed: s 3(1) strategic material (paras (a)-(c)), Resources Minister, responsible Ministers; s 7(1)(da)-(dh), 7(4), 8(7); s 9(2), (5)-(6); s 23BA(1)-(4); s 27(4C)-(4D); s 29(3A); s 66AA(1)-(7); s 90A(3) first review before 31 Dec 2029.
   - Confirmed: EFIC Regulations 2025 limits of $5bn, $2bn and $6bn.
   - Confirmed: Strategic Reserve Act commencement (Sch 1 on 2026-04-02) and second reading dates.
6. **NRFC Act.** Confirmed: s 52(1)(a) $5bn on commencement; s 52(4) $10bn credited under s 52(2) before 2 July 2029; s 91(5) first review by 31 Dec 2026; Ministers = the Minister administering the Act and the Finance Minister; ss 69-70.
7. **NAIF Act.** Confirmed: s 8 time limit of 30 June 2036; s 41 $7bn standing appropriation; responsible Ministers = Finance Minister and Minister for Northern Australia; s 43 reviews (2029, 2034). The No. 60, 2026 commencement is 2026-07-01.
8. **ARENA Act.** Confirmed: the s 64 table (every year amount 2025-26 to 2036-37); s 64(3) $3.98bn cap; ss 12 and 25 ($50m and $15m). Confirmed: ARENA Regulations 2025 s 7 amounts.
9. **CEFC Act.** Confirmed: s 46(1)(a)-(ea) ($2bn x5 and $11.5bn); s 46 amended by No. 29, 2023; s 58(3) half in renewables; s 62 prohibited technologies.
10. **ITAA 1997 Div 421.**
    - Confirmed: s 421-5 (income years from 1 July 2027 to before 1 July 2040; 0.6 kg CO2/kg; eligibility in (2)); s 421-10 ($2 per whole kg); s 421-30(2)(c).
    - s 421-55: the Clean Energy Regulator certifies; 10 MW and excluded pathways in (3); FID before 1 July 2030 in (4)-(5). The section number is now recorded.
    - The endnote confirms Sch 1 items 1-4 commenced 1 Jan 2026 and Div 421 has had no amendment since.
11. **ITAA 1997 Div 419.**
    - Confirmed: s 419-5(1)(b) (from 1 July 2027 to 30 June 2040); s 419-10 (10%); s 419-15 list incl. uranium exclusion; s 419-35 Industry Secretary; s 419-40 notice to the Commissioner.
    - The s 995-1 definitions confirm the Industry Department is the department of the Minister administering the IR&D Act (DISR). The au_disr row limitation was updated.
    - The endnotes show no amendments since No. 9, 2025.
12. **RDTI.** Confirmed: s 355-100 ($20,000 to $150m; 18.5 percentage points; 8.5% and 16.5% premium tiers; $150m cap). ss 355-25 and 355-30 were amended by No. 58, 2026, Sch 1 and 4 commencing 1 July 2026; the content of those amendments is still not read.
13. **FBT s 8A and No. 86, 2022.**
    - Confirmed: s 8A(1) text. Sch 1 commenced 1 Jan 2023 and applies to benefits from 1 July 2022 (item 7). Sch 2 commenced 1 April 2025, with the item 5 transitional rule.
    - Item 8 review: 3 years from commencement, then report within 18 months.
14. **IR&D Act.** Confirmed: s 33(2)(b) coal or natural gas bar; s 33(6) delegation; the endnotes show s 33 was repealed by No 15, 2004, re-added by No 63, 2016 and amended by No 14, 2023.
15. **CIS instrument.**
    - Confirmed: compiled ss 5-6. As made, it was made 2023-11-07 by Chris Bowen (Minister for Climate Change and Energy) as delegate of the Minister for Industry and Science, registered 2023-11-08 and commenced the next day.
    - The explanatory statement (as at November 2023) says delivery is by DCCEEW with AEMO engaged for tender delivery, the Minister or a DCCEEW SES delegate decides, and funding comes from DCCEEW PBS 2023-24 Outcome 1 (program 2023-24 to 2045-46).
16. **FF(SP) Regulations Sch 1AB.** All ten item numbers (167, 453, 607, 627-629, 640, 705, 716, 721) were confirmed in Part 4 of compilation F2026C01282.
17. **CPRs 17 Nov 2025.** Confirmed: para 5.4 text ($10,000 to below threshold, standing offers excluded); thresholds of $125,000, $400,000 and $7.5m; the Australian business definition. A New Zealand business is included for para 5.4 only, which has been added to the record.
18. **Other Acts.**
    - Australian Jobs Act: s 8 $500m and s 10(8) $1m confirmed. The AIP Rules 2026 explanatory statement is issued by the Minister for Industry and Innovation.
    - EMDG Act: s 105 (5% from 2022-23) and s 106A confirmed. The first review date is set by the Minister, no later than 2026-06-17; this wording was corrected.
    - FMIA Act (as made): s 5 Innovation Fund definition, s 10(2), s 10A, s 15(2)(d) confirmed.
    - Snowy Act: s 7(3) and s 9 confirmed.
19. **Enumerations and references.** Every enumerated value is in `aus/vocab.yml` or `instruments.csv`. Every institution id is in the master list. Every source_id resolves to sources.csv. YAML parses and the CSVs are rectangular.

### Corrections made

- **au_itaa97_critmin_pti.** `implementing_regulations` was `[]`. The Income Tax Assessment (1997 Act) Amendment (Critical Minerals) Regulations 2025 (F2025L01509; made 2025-12-04; commenced 2025-12-06) inserted regs 419-20.01 to 419-20.03 into F2021L00206. These prescribe high purity alumina, graphite and precursor cathode active material processing activities. Added with new source `au_frl_cmpti_regs_2025`, and the flag was narrowed.
- **au_cis_authority.**
  - enacting_law.date changed from 2023-11-08 (registration) to 2023-11-07 (made).
  - Maker, decision maker, funding source and delivery arrangements added from the as-made instrument and explanatory statement (new source `au_frl_cis_instrument_asmade_2023`).
  - The status_note and flag now say the explanatory statement names AEMO, not AEMO Services Ltd.
- **institution_authority.csv.**
  - au_dcceew / au_cis_authority upgraded from ai_extracted to source_checked (explanatory statement).
  - Limitations updated for au_asl / au_cis_authority (still ai_extracted), au_disr / au_itaa97_critmin_pti (inference removed; definition chain confirmed) and au_efa / au_naif_act_2016 (role comes from the EFIC Act, not the NAIF Act).
- **au_crit_min_reserve_authority.** Para (c) of the strategic material definition is now recorded in full, and the "not read" flag was replaced.
- **au_nrfc_act_2023.** Eligibility now lists all eight priority areas in the 2026 Declaration, including enabling capabilities and industrial manufacturing and critical supply chains.
- **au_itaa97_hydrogen_pti.** Certification conditions added (s 421-55(3)-(5)), and the unconfirmed-numbering limitation removed.
- **au_efic_act_1991.** The appropriation flag was refined: the only CRF appropriation in the Act is s 54(10) (callable capital).
- **au_naif_act_2016.** The Investment Mandate Direction 2023 is still in force, and no later NAIF direction was found by title search.
- **au_ffsp_act_1997.** The item-number caveat was replaced with a confirmation.
- **au_pgpa_act_2013.** The New Zealand business inclusion was added, and the para 5.4 caveat resolved.
- **au_emdg_act_1997.** The s 106A first-review wording was corrected.
- **sources.csv.** Two rows added (33 total).

### Status of the researcher's open questions after verification

- **Q2 (CIS): partly answered.** Instrument maker, DCCEEW delivery and AEMO tender support are now known as at 2023. Still open: the AEMO Services Ltd role, later tenders and the State CIS agreements. Remains P1.
- **Q6 (FF(SP) item numbers): resolved.** The "Regulations 2018" naming point stands: the in-force title is the 1997 Regulations.
- **Q10 (rules): partly answered.** No FMIA s 15 rules, HPTO or CMPTI community benefit rules, or Green Aluminium titles were found by Register title search on 2026-12-21. This is not evidence of absence. CMPTI regulations under s 419-20 do exist (see above).
- **Q1, Q3, Q4, Q5, Q7, Q8, Q9, Q11: unchanged.**

### Residual concerns (for a human reviewer)

- **P2.** Rows that map a Minister to a department remain interpretive: au_finance as decision_maker for the NRFC, NAIF and EFIC Acts, and au_dfat for EFIC Part 5.
- **P2.** au_naif_act_2016 has `reauthorization_required: true` because of the 2036 decision deadline. That is a reading of s 8, not a statutory reauthorisation clause.
- **P3.** Provenance `date_accessed` stays 2026-12-20 on records. Verifier re-fetches were on 2026-12-21 and are noted in limitations, and the two new sources carry 2026-12-21.
