# inst_b staging notes (economic_national_security + trade), 2026-12-13

Files: `institutions.yml` (17 records), `institution_authority.csv` (38 rows), `sources.csv` (55 sources).
Generator kept outside the repo (scratchpad `instb/build.py`).
`committee_institution.csv` and `institution_program_role.csv` were not written. The cmte_house and cmte_senate batches already cover these institutions, and the prog_* batches cover their program roles (for example 232, 301 and AD/CVD rows for doc_bis, cbp, ustr, usitc and doc_ita).

## Status changes found (since 2025)
- **DPA sunset.** P.L. 119-103 sec. 2004 (2026-09-02) moved the 50 U.S.C. 4564(a) termination date to **2026-12-11**. The termination covers Title I (except sec. 104), Title III and Title VII (except 707, 708 and 721). A House CR passed on 2026-12-09 would extend the DPA to 2027-09-30. The Senate CR text reportedly omitted the extension. **No enacted extension located as of 2026-12-13.** As a result, dod_dpa_t3 is recorded as `unknown`, and BIS's DPAS allocation order (black mass, tungsten scrap) and Title I priorities may have lapsed. 4564(c) preserves pre-termination contracts. CFIUS (sec. 721) is not affected.
- **DoD name.** EO 14347 (2025-09-05) allows "Department of War" and "Secretary of War" only as secondary titles in non-statutory contexts. 10 U.S.C. 111 is unchanged. The ids and statutory names are kept.
- **OSC.** P.L. 119-21 provides USD 1.0bn (sec. 20005(b)) and USD 0.5bn for critical minerals (sec. 20004(d)) in credit subsidy, each with a USD 100bn principal ceiling. It also provides USD 25m for the Global Technology Scout and USD 20m for the workforce. FY2026 (P.L. 119-75, per CRS): USD 97.8m supporting up to USD 4.4bn. P.L. 119-60 amended 10 U.S.C. 149. New lending authority expires 2028-10-01. OSC's website places it under OUSW(R&E).
- **P.L. 119-21 DoD industrial base funding:** USD 2bn for the NDS Transaction Fund (20004(a)(40)), USD 3.3bn for the Industrial Base Fund (20004(b)), USD 5bn for critical minerals via the IBF (20004(c)) and USD 1bn "to carry out the DPA" (sec. 30004; no agency named; available to 2027-09-30).
- **State ENR.** The critical minerals team moved into the Bureau of Economic, Energy, and Business Affairs in the 2025 reorganisation (2025-07-30 SFRC testimony). dos_enr is recorded as `terminated` (ai_extracted). H.R. 7037 (Bureau of Energy Security and Diplomacy) was reportedly House-passed in June 2026; not enacted as far as found.
- **IEEPA tariffs.** Learning Resources v. Trump (No. 24-1287, 2026-02-20) held that IEEPA does not authorise tariffs. Refunds and liquidation are handled through the CIT and CBP. Status not verified (opinion not read; search budget exhausted).
- **BIS affiliates rule.** Issued 2025-09-29, suspended from 2025-11-10, suspension extended through 2027-01-10.
- **Critical minerals list.** The final 2025 list has 60 minerals (90 FR 50494, 2025-11-07), adding copper, silver, metallurgical coal and uranium. The Interior Secretary chairs the NEDC (EO 14213).
- **USITC.** Secondary sources say five commissioners were confirmed in July 2026 (a full bench) and a new Chair was designated on 2026-07-20. Not verified; usitc.gov refused access.

## Open questions for reviewers
1. (legal) Was the DPA extended after 2026-12-11? If not, what is the status of DPAS orders and of Title III agreements in progress?
2. (legal) Are the two P.L. 119-21 USD 100bn OSC ceilings (20004(d), 20005(b)) cumulative or overlapping?
3. (legal) DoD Title III delegation: EO 13603 vs EO 14241 sec. 3. EO 14241 also delegates DPA 301-303 to the DFC CEO. Should the dfc batch record dpa_title_iii?
4. (subject) What is the current OASD(IBP) structure: the MCEIP directorate, the DPA Title III office and the reported "Office of Industrial Base Growth"? businessdefense.gov failed TLS verification and the bypass was not used.
5. (subject) Which unit administers outbound investment within Treasury OIA? Check the P.L. 119-60 outbound title (COINS Act) text, section numbers and the 450-day rulemaking deadline.
6. (legal) What is the delegation instrument from the Secretary of Commerce to ITA Enforcement and Compliance (DOO) and to BIS (ECRA, 232)?
7. (subject) DLA reports about USD 2bn in NDS commitments in FY2026 (press). Is this verified against DLA or the budget? dla.mil refused automated access.
8. (data) CBP's parent (DHS) is not in the master id list, so parent_id is null. Treasury tax owner strings are listed on `treasury`; they could move to treasury_irs.

## Proposed new ids (not used in crosswalks)
- institutions: `dhs` (CBP parent), `dla` (DLA parent of dla_sm), `dos_eeb` (Bureau of Economic, Energy, and Business Affairs), `doc_ita_ec` (ITA Enforcement and Compliance), `treasury_ois` (Office of Investment Security).
- authorities: `dod_organic_10usc111`, `treasury_organic_31usc301`, `ustr_organic_19usc2171`, `usitc_organic_19usc1330`, `cbp_organic_6usc211`, `usgs_organic_43usc31`, `ta1974_122` (balance-of-payments surcharge used after the IEEPA ruling), `dod_industrial_base_fund_10usc4817`, `eo_12626_stockpile_manager`.
- source type: the vocabulary has no `court_decision`. scotus_24_1287 is temporarily typed `agency_document`.

## Coverage gaps and method notes
- U.S. Code text was read through the Cornell LII mirror because uscode.house.gov returned 404 to automated requests. `source_checked` therefore rests on LII copies, which show amendments through P.L. 119-103.
- The web search budget ran out mid-batch. No further status checks were possible on the CR outcome, the ITA and USITC pages, or State's org chart.
- Staffing counts, total budgets and USAspending ids are not recorded for any institution.
- House Rule X and Senate Rule XXV clauses (Armed Services "strategic and critical materials"; Financial Services/Banking "defense production" and "export controls"; Foreign Affairs "export controls"; Natural Resources "Geological Survey"; Ways and Means/Finance "customs, reciprocal trade agreements, tariffs") were checked against the copies in the shared scratchpad. They match the committee batches.

## Verification

Fact-check pass on 2026-12-13. Primary sources were fetched directly. The web-search budget was already used up, so URLs had to be known in advance. Each item below gives the claim, the verdict and the source.

**Structural checks.**
- `institutions.yml` parses with 17 records. The CSV headers match the data dictionary (sections 1.2, 3 and 4).
- Every enumerated value is in `vocab.yml`. Every institution, parent and authority id is in `ids.yml`. Every source_id resolves in `sources.csv`.
- One fix: `fedspend_toptier: 097` was unquoted, which risks a numeric or octal parse in other YAML readers. It is now quoted as `'097'`.

**Claims checked.**
1. **DPA termination date.** 50 U.S.C. 4564(a) gives 2026-12-11, set by P.L. 119-103 div. B sec. 2004 (2026-09-02). The previous date, 2026-09-30, came from P.L. 119-60 sec. 8101. Exceptions are 4514, 4557, 4558 and 4565, so CFIUS is unaffected. 4564(c) savings: **confirmed** (LII 50 U.S.C. 4564 and its amendment notes).
2. **Whether the DPA was extended after 2026-12-11: unverifiable.** CRFB Appropriations Watch (update of 2026-12-11) shows the House passed the CR on 2026-12-09 and the Senate had not acted. It says nothing about the DPA. `unknown` stays on dod_dpa_t3.
3. **OSC terms under 10 U.S.C. 149.** Director appointed by the Secretary (b). At least 80 percent non-Federal capital (d). Maturity of 50 years or less, a Treasury-rate floor the Secretary can waive, the annual report by the first Monday in February, and 30-day notice (e). New loans, guarantees and technical assistance expire 2028-10-01 (e)(9). Added by P.L. 118-31 sec. 903 (2023-12-22), amended by P.L. 118-159 sec. 905 (2024-12-23) and P.L. 119-60 secs. 905-906 (2025-12-18): **confirmed** (LII).
4. **P.L. 119-21 OSC amounts.** Sec. 20005(b) gives USD 1bn and 20004(d) gives USD 500m, each to the DoD Credit Program Account and each with a USD 100bn loan-principal cap. 20005(a)(1) gives USD 25m (Global Technology Scout) and (a)(33) gives USD 20m (workforce). All are available to 2029-09-30: **confirmed** (congress.gov PLAW-119publ21). Whether the two caps are cumulative is still an open question.
5. **P.L. 119-21 DoD industrial base amounts.** 20004(a)(40) gives USD 2bn (NDS Transaction Fund). 20004(b) gives USD 3.3bn and (c) gives USD 5bn, both through the IBF under 10 U.S.C. 4817. 20004(a)(37) gives USD 25m: **confirmed** (same source).
6. **P.L. 119-21 sec. 30004.** USD 1bn "to carry out the Defense Production Act", with no agency named, available to 2027-09-30: **confirmed** (same source).
7. **CFIUS membership and chair.** 4565(k)(2) membership (D) Defense, (E) State, Labor and DNI non-voting. Treasury chairs under (k)(3). The OIA Assistant Secretary positions are in (k)(4)(A)(ii): **confirmed** (LII 50 U.S.C. 4565). USTR and OSTP membership rests on cfius.gov and was not re-fetched.
8. **Critical minerals list.** "Final 2025 List of Critical Minerals", 90 FR 50494, 2025-11-07, 60 minerals, Interior and USGS, updated at least biannually: **confirmed** (FR API, doc 2025-19813).
9. **BIS affiliates rule suspension.** Extended through 2027-01-10 (91 FR 70789, published and effective 2026-11-09). The earlier suspension was due to end 2026-11-09: **confirmed** (FR API, doc 2026-22793).
10. **DPAS allocation order.** 91 FR 50701, published 2026-08-06, effective 2026-08-27. It rests on DPA sec. 101 and the Presidential Determination of 2026-07-30: **confirmed**. **Corrected (added detail):** the order also requires an export licence and a 100 percent monthly allocation (FR API, doc 2026-16078).
11. **EO 14347.** Signed 2025-09-05 (90 FR 43893). It allows "Department of War" and "Secretary of War" as secondary titles in non-statutory contexts (sec. 2(a)-(c)), and statutory references remain in force (sec. 2(e)): **confirmed** (govinfo FR 2025-17508).
12. **EO 14241 DPA 303 delegation to the Secretary of Defense: corrected.** The delegation is in **sec. 6(b)**, not sec. 3. The DFC CEO delegation of 301-303 is in sec. 6(d). Fixed in the dod and dod_dpa_t3 records and in the dod/dpa_title_iii crosswalk row. Open question 3 above should read sec. 6(b)/6(d) (govinfo FR 2025-05212).
13. **EO 14213.** Interior chairs the Council (sec. 3(a)). State is 3(b)(i), Treasury (ii) and USTR (x): **confirmed** (govinfo FR 2025-02928).
14. **IEEPA ruling: corrected (detail).** On 2026-02-20 the Court vacated No. 24-1287 (Learning Resources) and remanded it for lack of jurisdiction, and affirmed the consolidated No. 25-250 (V.O.S. Selections). Judgment issued 2026-03-24. The cbp text, the crosswalk row and the scotus_24_1287 source row were updated (supremecourt.gov docket 24-1287). The opinion text was not read.
15. **State ENR to EEB.** Woodard testimony of 2025-07-30: the critical minerals team was "previously within the Bureau of Energy Resources, and now as part of the Bureau of Economic, Energy, and Business Affairs": **confirmed**. The testimony does not establish that ENR was abolished, so `terminated` stays ai_extracted.
16. **Treasury outbound program: corrected and upgraded.** 31 CFR 850 took effect 2025-01-02. Subtitle C of the COINS Act in the FY2026 NDAA (2025-12-18) codified the program "at Title VIII of the Defense Production Act". The NPRM was issued 2026-10-22, with comments due 2026-12-07. The page names no administering office. The treasury record is raised to source_checked; treasury_oia stays ai_extracted. The 450-day deadline and the OIA placement are unverified. A new source row `agency_treasury_outbound_program` was added (Treasury program page).
17. **OSC FY2026 funding.** USD 97.8m under P.L. 119-75, which CRS says can "subsidize up to $4.4 billion". Established 2022-12-01. Conditional commitments of USD 820m (PDW, 2026-07-31) and USD 400m (Sunrise, 2026-08-07). S. 4784 would add equity authority: **confirmed against CRS IF13215** (EveryCRSReport mirror). **Corrected:** the note no longer calls USD 4.4bn a statutory ceiling. The act text was not read.
18. **USITC under 19 U.S.C. 1330.** Six commissioners, no more than three from one party, nine-year terms, chair designated by the President. Under 2232, the budget goes into the President's Budget without revision: **confirmed** (LII). Whether the 2026 bench is full is unverifiable (usitc.gov not fetched).

**Not checked.** ITA Enforcement and Compliance delegation, the CBP UFLPA role, DLA-SM organisation (CRS 2023) and the 50 U.S.C. 98 cites. These remain ai_extracted or as recorded.
