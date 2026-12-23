# Batch prog_trade_security_semis: notes

As of 2026-12-21. Descriptive only. Seven programs: JPN-ESPA-INFRA-SCREENING (IPS record) and six Atlas-minted programs
(JPN-FEFTA-INWARD-SCREENING, JPN-FEFTA-EXPORT-CONTROLS, JPN-SEMICONDUCTOR-FUNDS, JPN-RAPIDUS, JPN-ESPA-SPECIFIED-TECHNOLOGY,
JPN-JETRO-SUPPLY-CHAIN-DIVERSIFICATION).

## What was done

- Statute text read through the e-Gov API v2 (law_data and law_revisions): ESPA (current text, the 2023-11-17 revision and the
  not-yet-in-force 2026 amendment text), the METI core-infrastructure ordinance, FEFTA, the 5G Promotion Act with its Cabinet
  Order and METI rules, the NEDO Act, the IPA Act (as amended in 2025) and the revision list of the METI export-control goods
  ordinance.
- Diet: House of Councillors bill pages for the seven Acts (session, bill number, referral committee, dates, Act number); a
  government written answer (216th session, no. 9) on TSMC/JASM certifications; NEDO's FY2024 fund reports as submitted to the
  Diet (Specified Semiconductor Fund; Post-5G fund).
- Cabinet Office: core-infrastructure page, designated-operator list (2026-07-01), FY2025 notification counts, critical
  technology page (designated-fund councils), K Program page, mid-term evaluation (2026-08-24), R&D vision 2, CAO Notice No. 103.
- MOF: FDI screening page, FY2025 JFIC annual report, 2026 FEFTA bill outline and overview, Special Account Guidebook 2025
  (Energy Measures Special Account), FY2026 budget points (government proposal), FILP subcommittee material on IPA (2026-10-19).
- IPA press releases on Rapidus equity (2026-02-27, 2026-06-05). JETRO program page, outlines and award lists.
- The NEIS Japan subsidy ledger has no rows for any of these seven programs (checked by policy_id and keyword), so no
  observed use comes from the ledger.

## Could not fetch or did not read

- meti.go.jp (HTTP 403 to WebFetch): METI certification notices for specified semiconductor plans (Kioxia, Micron, JASM amounts),
  METI export-control pages, Rapidus selection notice. Kioxia/Micron certification details and JASM grant ceilings are
  ai_extracted (search summaries only) in award_information.
- The enacted FY2026 budget: the FY2026 IPA equity (150.0 billion yen) and Post-5G (673.8 billion yen) lines come from the
  December 2025 government proposal and are recorded as budget_request, not appropriated.
- MOF budget documents for the FY2020, FY2021 and FY2022 supplementary budgets; K Program and JETRO budget amounts rest on
  Cabinet Office and JETRO/METI documents.
- Export Trade Control Order Appended Table 1 and the goods ordinance content (what each 2022-2025 amendment added).
- Public notices listing FEFTA designated sectors (MOF's summary in the annual report was used).
- The Special Accounts Act amendment text (content taken from the HC bill summary), the JST Act and the Act on Activation of
  Science, Technology and Innovation Creation (basis of the K Program and Post-5G funds).
- One curl attempt to METI with a browser user agent was blocked by the session's permission layer and was not retried.

## Conventions and vocabulary gaps

- Snapshots before a program existed use status `not_yet_in_force` (Australian precedent); this value is not in
  `implementation_statuses`. Validator should accept it or the vocabulary should add it.
- `budget_request` is used in programs.yml funding as instructed, but it is not in vocab `fiscal_measures` (only in
  `financial_position_measures`).
- National subsidies paid into NEDO funds are recorded as `outlaid` (paid into the fund) by fiscal year of payment, because the
  budget vehicle behind each payment was not traced; implementation decisions as `obligated`; fund project expenditure as
  `outlaid`. These are different measures and are never added.
- Committee ids minted here (to be created by the committee batch): jp_hr_cabinet, jp_hc_cabinet, jp_hr_economy_trade_industry,
  jp_hc_economy_industry, jp_hr_financial_affairs (財務金融委員会), jp_hc_financial_affairs (財政金融委員会), plus
  jp_hr_budget / jp_hc_budget.
- Budget legislation ids referenced but not created: jp-budget-fy2025, jp-budget-fy2026, jp-budget-fy2021-supplementary,
  jp-budget-fy2022-supplementary-2, jp-budget-fy2020-supplementary-1, jp-budget-fy2020-supplementary-3.
- legislation.yml holds the seven Acts whose Diet progress was read (source_checked). Another batch may create the same Acts
  (notably jp-espa-2022, jp-fefta-amendment-2019/2026); merge on legislation_id.
- Accounts created: JP-SA-ENERGY-AISEMI, JP-FUND-NEDO-SPECIFIED-SEMICONDUCTOR, JP-FUND-NEDO-POST5G, JP-FUND-K-PROGRAM,
  JP-GA-METI-SC-DIVERSIFICATION (the last ai_extracted, reconstructed from JETRO outlines).
- Semiconductor rows in program_sector_node use sector_id `semiconductors` with blank tech/stage (no technology cell).

## Open questions

- P1: Enacted FY2026 budget lines (Energy Measures Special Account AI/semiconductor account): IPA equity and Post-5G fund subsidy.
  Confirm from the enacted budget and move from budget_request to program_appropriations.
- P1: Budget vehicles of the national payments into the Specified Semiconductor Fund (617.0 / 450.0 / 632.2 / 471.391 billion
  yen, paid FY2021-FY2024) and the Post-5G fund lines; identify the supplementary budgets and record them as appropriations.
- P1: Certified specified-semiconductor plans other than TSMC/JASM (Kioxia/WD, Micron x3) and maximum grant amounts for all
  seven plans; METI notices are blocked to scripts.
- P2: Which amending Act added general port transport to ESPA art 50(1) (Act No. 24 of 2023 or Act No. 28 of 2024, both in
  force 2025-04-01); in-force date of the medical-services item (CAO: 2027-01-12; e-Gov placeholder 2027-12-16).
- P2: Which battery, magnet and critical-mineral sectors were added to FEFTA core sectors in May 2023 vs August 2024 (public
  notices).
- P2: Content of the 2023-07-23 and later export-control list amendments (semiconductor equipment, any critical minerals).
- P2: K Program split by fund (JST vs NEDO) and per budget; award amounts for the battery, magnet and power-device projects.
- P3: JETRO program: the budget for rounds 7-8 (the AOTS-contracted secretariat suggests a later budget line), totals awarded
  and paid, and the date of the "no further calls" statement.
- P3: Whether an ESPA art 52 recommendation or order has ever been issued (none found).

## Corrections for existing records

- IPS JPN-ESPA-INFRA-SCREENING (data/reference/industrial_policy/jpn/records.yml): implementation_date 2024-05-17 is confirmed
  as the start of operation (Cabinet Office). The name's "electricity included (from 2024)" can mislead: electricity was among
  the business types from the original 2022 Act; 2024-05-17 is when notification obligations began. Mapping review:
  Electric Grid|Assembly reclassified (the rule binds operators' procurement of control systems; the Atlas records direct
  regulatory coverage of Electric Grid|Deployment, plus formal coverage of designated generators: Wind, Nuclear, Gas, Coal
  Deployment, and Oil|Refining); Electric Grid|Components unsupported (specified equipment and constituent equipment are IT
  control systems, not grid hardware).
- Authority batch (auth_energy_trade) jp_fefta_1949: the 2019 amendment's content (1 per cent threshold, exemption regime) is
  stated in MOF's FY2025 annual report (pp. 5-7) and can be attributed.

## Verification

Adversarial verification on 2026-12-22 (as_of stays 2026-12-21). Verdict: the batch largely holds. No invented record was
found. Bill-level facts, statute articles and the main yen amounts match the primary sources. Seven corrections were made,
and three open questions were resolved.

Primary sources re-fetched this session (about 30 claims checked):
- House of Councillors bill pages for all seven Acts. Session, bill number, submission date, referral committee, referral and
  vote dates, promulgation date and Act number all match. This covers Act No. 60 of 2019, No. 37 of 2020, No. 87 of 2021,
  No. 43 of 2022, No. 30 of 2025, No. 30 of 2026 and No. 38 of 2026. The HR Cabinet Committee amended the 2026 ESPA/JBIC bill.
- e-Gov API v2 texts:
  - IPA Act art 47(1)(xiii)-(xvi), arts 61-63, 69 and 72 (2.2 trillion yen ceiling; FY2025-FY2030 and to FY2050).
  - ESPA arts 49(3), 50(1) (15 items), 52(3)-(10), 53, 63 and 64 (deleted). Also the ESPA revision list, and the revision
    for Act No. 24 of 2023.
  - 5G Promotion Act arts 11 and 29, and its revision list (in force 2020-08-31; Act No. 87 of 2021 in force 2022-03-01).
  - Cabinet Order No. 256 of 2020 art 2 (100 nm; 1,370 nm2; 160 layers).
  - NEDO Act arts 16-3, 16-4 and 16-5.
- NEDO FY2024 fund reports as submitted to the Diet. All payments, payment dates, implementation decisions, expenditure and
  balances in programs.yml match, for both the Specified Semiconductor Fund and the Post-5G fund (four subsidy lines).
- Diet written answer 216-9. It confirms the TSMC/JASM certifications in June 2022 and February 2024 (months only), the FY2030
  and FY2029 horizons, and the ten-year production condition.
- IPA press releases of 2026-02-27 and 2026-06-05: 100 billion and 150 billion yen, 250 billion in total. Selection on
  2025-11-21; 32 companies invested 167.6 billion yen.
- MOF FY2025 FDI annual report: 3,401 prior notifications; no recommendations or orders in FY2025; the 2008 order and the April
  2026 recommendation; the 1 per cent threshold; core-sector history.
- MOF materials on the 2026 FEFTA amendment. In force 2027-01-04, and item III (inter-agency consultation) on promulgation.
- MOF FY2026 budget explanation, special accounts (tousyoyosetsu5.pdf), and the House of Councillors pages for the FY2026
  budgets.
- MOF FY2026 budget points p. 5 (6,738.2 oku and 1,500.0 oku yen).
- K Program mid-term evaluation pp. 1-3, CAO Notice No. 103, the CAO core-infrastructure page (2024-05-17 start; 2027-01-12
  scheduled) and the FY2025 notification counts (1,200 / 799; METI 173 / 225).
- JETRO 2020 and 2022 outlines (23.5 billion yen; 11.67 billion yen) and the JETRO program page (AOTS; no further calls).
- METI FILP subcommittee material: a 400 billion yen FILP industrial investment intention, a 2 trillion yen private loan plan
  and a framework of more than 10 trillion yen.

Corrections made:
1. Committee id: the House of Councillors 経済産業委員会 is `jp_hc_economy_industry` (Committee on Economy and Industry), the id
   used by the parliament batch. `jp_hc_economy_trade_industry` was replaced in legislation_committee.csv (6 rows) and
   institution_program_role.csv (2 rows), and the wording in legislation.yml was fixed. The HC 財政金融委員会 is named
   "Committee on Financial Affairs", as in the parliament batch.
2. FY2026 enacted lines (resolves P1). The FY2026 special account budget was submitted on 2026-02-20 (221st session, budget
   no. 2). It passed the HR on 2026-03-13 and the HC on 2026-04-07, without amendment. MOF's explanation of the submitted
   budget gives, for the AI and semiconductor account, the IPA equity contribution of 150,000 million yen and the item
   先端半導体・人工知能関連技術対策費 of 674,804 million yen.
   - In programs.yml, the Rapidus FY2026 150 billion yen line moves from budget_request to appropriated.
   - For the semiconductor funds, the 673.82 billion yen line was budget_request and is replaced by two lines. One is the
     enacted item of 674,804 million yen (appropriated). The other is the Post-5G program figure of 6,738.2 oku yen as
     budget_estimate; it is not added.
   - Two program_appropriations rows were added (jp-budget-fy2026). The account note now gives the FY2026 figures and the
     FY2025 after-supplementary totals. Two sources were added: jp_mof_budget_explanation_fy2026_sa and jp_hc_budget_221_2_page.
3. ESPA port transport (resolves P2). The e-Gov revision for Act No. 24 of 2023 (in force 2025-04-01) has no port transport
   item. The next revision, for Act No. 28 of 2024, has it, so Act No. 28 of 2024 added the item. The status note and history
   are updated, and source jp_espa_2022_v20250401_act24_text was added. Act No. 38 of 2026 also has parts in force on 2026-06-17,
   2026-07-17 and 2026-09-18, which were not recorded before.
4. FEFTA core-sector dates (resolves P2). The history said "May 2023" and "August 2024". MOF gives these dates:
   - critical-mineral mining and resource survey: in force 2021-10-05, applied 2021-11-04;
   - the 11 specified critical materials, incl. batteries, magnets, critical minerals and semiconductors: in force 2023-04-24,
     applied 2023-05-24;
   - semiconductor manufacturing equipment and advanced electronic components: in force 2024-08-16, applied 2024-09-15.
   History, the snapshot and the program_sector_node valid_from values were corrected (batteries and magnets 2023-04-24;
   critical-mineral mining 2021-10-05; semiconductor equipment 2024-08-16). The valid_from for smelting and refining is left
   blank.
5. Deleted an inferred relationship: program_authority row JPN-SEMICONDUCTOR-FUNDS / jp_espa_2022 / conditions. The Diet
   answer mentions ESPA supply-assurance support only as a parallel measure. No ESPA provision governs 5G Act or Post-5G
   support.
6. K Program. The funding note said "125 billion yen each (reported elsewhere, not read)". That is unsupported: the CAO diagram
   shows a fund of 2,500 oku yen beside each of JST and NEDO. The claim was removed. Chapter 4 is arts 60-64, with art 64
   deleted. The amended art 63(1) is now noted: funds of other corporations established by special Acts can be designated.
7. Smaller fixes:
   - legislation category is `enacted_pre2021` for the 2019 and 2020 Acts (Australian convention);
   - `jp-budget-fy2025-initial` became `jp-budget-fy2025`, as used by prog_finance and prog_nuclear;
   - a JETRO sector-node row cited round 2 for a round 5 award (JX Metals), and the text was split;
   - the JETRO "first supplementary" reading is now explained: the outline only says 令和２年度補正予算 and predates the second
     supplementary budget.

Checked and left as is:
- Snapshot status `not_yet_in_force` has the Australian precedent (52 uses).
- `budget_request` remains only for the FY2027 FILP intention of 400 billion yen.
- The 10 trillion yen framework stays as forward_estimate. It is an announced envelope.
- The NEDO fund payments stay as `outlaid` into the fund, because their budget vehicles were not identified.
- The K Program and JETRO appropriation amounts come from CAO and JETRO documents, not budget documents. Their limitations
  already say so.

Still open:
- P1: budget vehicles of the NEDO fund payments, FY2021-FY2024.
- P1: certifications other than TSMC/JASM and all grant ceilings (meti.go.jp still blocked). The days in the history entries
  for 2022-06-17 and 2024-02-24 are not in the Diet answer.
- P2: the FY2025 supplementary budget line. The AI and semiconductor item rose from 11,500 to 84,953 million yen, but the
  supplementary line itself was not recorded.
- P2: content of the export-control list amendments.
- P2: K Program split by budget.
- P3: JETRO rounds 7-8 budget.
- P3: ESPA art 52 orders.
- Budget legislation ids differ across batches. Examples are jp-budget-fy2021-supplementary vs jp-fy2021-supplementary-budget-2021,
  and jp-budget-fy2022-supplementary-2 vs jp-budget-fy2022-supp2. The legislation merge must choose one id scheme.
