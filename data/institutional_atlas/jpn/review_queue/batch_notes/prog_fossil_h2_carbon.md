# Batch prog_fossil_h2_carbon: notes

As of 2026-12-21. This batch covers ten programs: JPN-JOGMEC-UPSTREAM, JPN-STRATEGIC-BUFFER-LNG, JPN-OIL-STOCKPILE,
JPN-COAL-EFFICIENCY-STANDARD, JPN-GX-ETS, JPN-JOGMEC-GEOTHERMAL, JPN-H2-CFD, JPN-H2-HUB-INFRA, JPN-GI-HYDROGEN and
JPN-CCS-BUSINESS-ACT (Atlas-minted).

## What was done

- Read the current statutory text of every enabling Act and the key Cabinet Orders and ordinances through the e-Gov API v2,
  including revision lists and one version that is not yet in force:
  - JOGMEC Act, Act No. 94 of 2002 (in force 2026-12-16; pending version from Act No. 94 of 2026)
  - Oil Stockpiling Act
  - Special Accounts Act, arts. 50 and 85
  - ESPA and its Cabinet Order No. 394 of 2022
  - NEDO Act
  - GX Promotion Act and its Cabinet Order No. 379 of 2023
  - Hydrogen Society Promotion Act and its METI Ordinance No. 69 of 2024
  - CCS Business Act
  - Energy Conservation Act, arts. 5, 7 and 17
- Read the House of Representatives bill-progress pages (議案審議経過) for these bills: 154-100 (JOGMEC Act 2002),
  208-37 (ESPA), 208-43 (Energy Conservation Act amendment 2022), 211-12 (GX Promotion Act), 213-16 (Hydrogen Act),
  213-17 (CCS Act), 217-28 (GX Act amendment 2025) and 222-13 (JOGMEC Act amendment 2026). They give the committee in each
  House, the dates and the Act numbers.
- Diet session baseline: the session list on shugiin.go.jp shows the 222nd (extraordinary) session, convened 2026-10-05.
  It passed Act No. 92 of 2026 (designated waterways for crude oil transport) and Act No. 94 of 2026 (JOGMEC Act).
- Read these JOGMEC pages: the price-gap support page, the hub support page, release 01213 (2024-10-23), release 01289
  (2026-02-16, JERA grant decision), release 01181 (advanced CCS, 2024) and the English release 00446 (ship CCS clusters,
  2026).
- Also read: the NEDO Green Innovation (GI) Fund overview, the hydrogen supply-chain project summary and the 2021-08-26
  press release; the METI GI Fund basic policy (PDF text extracted); the Mitsui & Co. hub release (2026-03-27); the Chiba
  prefecture CCS page; and one trade-press article on the 2026 oil releases.
- Took observed use from the NEIS Japan ledger (data/processed/jpn_subsidies/jpn_subsidy_records.csv), cited by row
  record_id. These rows are ai_extracted.

## What could not be fetched

- meti.go.jp and enecho.meti.go.jp returned HTTP 403. The following therefore come only from web-search summaries and are
  ai_extracted:
  - the SBL certification documents
  - the METI list of certified hydrogen plans
  - the METI 2026 oil-release press releases
  - the CCS council material (Tomakomai designation in February 2025; Ministry of the Environment consent)
  - the benchmark notice for the coal efficiency standard
  - GX-ETS price notices
- No browser-UA workaround was used.
- The MOF fiscal council PDF (2021-04-30) downloaded but its text could not be extracted. That the 2 trillion yen GI Fund
  came from the FY2020 third supplementary budget therefore rests on a search summary.
- The Aichi prefecture and Kawasaki city releases returned 404.
- No MOF budget line (予算書) was read for any program. program_appropriations holds only three GI Fund rows, all at fund
  level.

## Scope decisions

- **JPN-JOGMEC-UPSTREAM is scoped to JOGMEC risk money.** The IPS title also names JBIC/NEXI upstream finance, but that
  finance is in JPN-JBIC-NEXI-ENERGY-EXPORTS, so the two programs are not mapped twice.
- **Fuel ammonia is kept in JPN-GI-HYDROGEN.** The GI fuel ammonia supply chain project is included because the ledger
  attributes it there (see P2).
- **CCS appears at sector level only.** It is not one of the 11 technologies, so it is recorded with sector ids (fossil,
  advanced_manufacturing) as indirect_enabling. The JOGMEC Advanced CCS studies are described as related, not as part of
  the CCS Act program.
- **Low-carbon hydrogen under the Hydrogen Act is mapped to the Green Hydrogen cell.** It is defined by a 3.4 kg-CO2/kg
  threshold and includes imported ammonia made from fossil gas with CCS. The limitations column says so.

## Open questions

- P1: Budget lines are missing. The Atlas needs the MOF budget items for:
  - the H2 price-gap and hub support (GX part of the Energy Measures Special Account; any 国庫債務負担行為)
  - SBL (which fund and which body pays the 26.6 billion yen maximum grant: JOGMEC under ESPA art. 42, or another body)
  - JOGMEC risk money (FILP industrial investment and special account contributions)
  - geothermal survey grants
  - oil stockpiling
- P1: Commencement of Act No. 94 of 2026 (JOGMEC Act amendment). The main provisions start on a date set by Cabinet
  Order within three months of 2026-12-16; e-Gov shows 2027-03-15 as a placeholder. The Cabinet Order is not yet
  identified.
- P1: Coal efficiency benchmark. The METI public notice (判断基準) was not read. Still to confirm: the 43% FY2030 value,
  the co-firing treatment, fleet averaging, the start date and whether gas-fired units are covered.
- P2: Oil stockholding obligation. Was the 2026 reduction (reported as 70 to 55 days) still in effect on 2026-12-21?
  The IPS stock-day figures (202 days in August 2026) are unverified.
- P2: H2 price-gap support. Still to confirm from METI's list: the full set of certified plans and their dates, the
  15-year about 3 trillion yen envelope, and the standard and reference price formula.
- P2: GI Fund. Is the fund statutorily the NEDO specified public-offering R&D fund (NEDO Act art. 16-3)? Should fuel
  ammonia be a separate program? Ceilings for the water electrolysis (107.05 billion yen) and fuel ammonia
  (69.8 billion yen) projects are from the ledger only.
- P2: GX-ETS. Still to read: the reference upper price for FY2026 (IPS says 4,300 yen/t), the implementation guideline
  (CCS and removals treatment) and the Cabinet Order list of specified operators.
- P3: The 2021 Natural Parks guidance and the geothermal capacity targets in the IPS record are unverified.
- P3: The Oil Stockpiling Act was enacted in 1975, so the committee that examined it is not recorded and there is no
  authorizer row for JPN-OIL-STOCKPILE.

## Corrections for existing records

- **NEIS ledger (jpn_subsidy_records.csv): JBIC rows under the wrong policy id.**
  - 18 JBIC loan rows carry policy_id JPN-JOGMEC-UPSTREAM: JPN-262, 264, 266, 267, 269, 270, 271, 272, 276, 278, 279,
    285, 290, 291, 294, 296, 302 and 306.
  - 3 JBIC rows carry JPN-JOGMEC-GEOTHERMAL: JPN-255, 293 and 300.
  - These are JBIC instruments, so JPN-JBIC-NEXI-ENERGY-EXPORTS looks the better attribution.
  - Rows JPN-278, 279, 285 and 291 (LNG import financing for domestic utilities) are Gas|Deployment, not upstream.
- **IPS JPN-JOGMEC-UPSTREAM.**
  - The Coal|Extraction reach is "indirect, coal equity mostly by trading houses without JOGMEC support". The ledger
    shows a JOGMEC guarantee for the Longview metallurgical coal mine (2022), and the statute covers overseas coal
    exploration equity and coal mining guarantees.
  - The title includes JBIC/NEXI finance, which overlaps JPN-JBIC-NEXI-ENERGY-EXPORTS.
- **IPS JPN-GX-ETS.** The mappings (Green Hydrogen|Deployment, Gas|Recovery) are not supported by the Act text read.
  The levy applies to extraction and import of oil, gas and coal from FY2028, and power generators face the burden charge
  from FY2033. IPS records these only as spillovers.
- **IPS JPN-H2-CFD.**
  - Green Hydrogen|Assembly is unsupported: the grant pays a price gap on supply.
  - Coal|Deployment is better than "indirect, low confidence": JERA's grant supports ammonia co-firing at Hekinan.
- **IPS JPN-GI-HYDROGEN.** Green Hydrogen|Assembly (direct) is unsupported by the sources read.
- **IPS JPN-STRATEGIC-BUFFER-LNG.** Gas|Refining is unsupported.
- **Japanese titles of the master authority ids.**
  - jp_hydrogen_society_act_2024: 脱炭素成長型経済構造への円滑な移行のための低炭素水素等の供給及び利用の促進に関する法律 (Act No. 37 of 2024).
  - jp_ccs_business_act_2024: 二酸化炭素の貯留事業に関する法律 (Act No. 38 of 2024).
  - The Energy Conservation Act was renamed by Act No. 46 of 2022: エネルギーの使用の合理化及び非化石エネルギーへの転換等に関する法律.

## Ids referenced but not created here

- Committees:
  - jp_hr_economy_industry / jp_hc_economy_industry (Committee on Economy, Trade and Industry, 経済産業委員会)
  - jp_hr_cabinet / jp_hc_cabinet (Cabinet Committee, 内閣委員会)
  - jp_hr_budget / jp_hc_budget
- Accounts: JP-SA-ENERGY-SUPPLY-DEMAND, JP-FILP-INDUSTRIAL-INVESTMENT, JP-FUND-NEDO-GI.
- Legislation: jp-budget-fy2020-supp3, jp-budget-fy2022-supp2, jp-budget-fy2023.
- Institutions (master list): jp_jogmec, jp_meti, jp_meti_anre, jp_mlit, jp_moe, jp_nedo, jp_gx_org, jp_dbj, jp_cao_econsec.
- Authorities (master list): jp_jogmec_act_2002, jp_special_accounts_act, jp_espa_2022, jp_oil_stockpiling_act,
  jp_energy_conservation_act, jp_gx_promotion_act_2023, jp_hydrogen_society_act_2024, jp_nedo_act_2002,
  jp_ccs_business_act_2024.

## Verification

Adversarial verifier pass, 2026-12-22.

**Primary sources fetched again in this pass:**
- e-Gov API v2: current text of the JOGMEC Act, the pending version from Act No. 94 of 2026, the Oil Stockpiling Act, the Special Accounts Act, ESPA and Cabinet Order No. 394 of 2022, the GX Promotion Act and Cabinet Order No. 379 of 2023, the Hydrogen Act and METI Ordinance No. 69 of 2024, the CCS Business Act, the Energy Conservation Act and the NEDO Act.
- e-Gov revision lists for the JOGMEC Act, GX Act, Hydrogen Act, CCS Act, Oil Stockpiling Act and Cabinet Order No. 394.
- shugiin.go.jp bill-progress pages for bills 154-100, 208-37, 208-43, 211-12, 213-16, 213-17, 217-28 and 222-13.
- NEDO pages: GI Fund about page, hydrogen supply chain project summary, and the 2021-08-26 release.
- The METI GI basic policy PDF.
- JOGMEC pages: releases 01289, 01213, 01181 and English 00446; the price-gap and hub support pages.
- The Mitsui & Co. release of 2026-03-27, the Chiba prefecture page and LOGISTICS TODAY 939625.

**Confirmed against those sources (about 35 claims):**
- Every Act number and promulgation date.
- Diet session, bill number and committee referral for every bill (Committee on Economy, Trade and Industry in both Houses; the Cabinet Committee for ESPA).
- Act No. 94 of 2026: passed the House of Councillors 2026-12-09, promulgated 2026-12-16, and comes into force on a date set by Cabinet Order within three months. e-Gov's 2027-03-15 is a placeholder.
- The JOGMEC Act art. 11 items cited, including (i), (iii)-(viii), (x)-(xii), (xxiv), (xxv), (xxvii) and (xxviii), and art. 11(2) and 11(4).
- GX Act:
  - arts. 2, 7, 11, 27-29, 33, 35, 39, 41, 111 and 117;
  - the 100,000 t threshold (Cabinet Order art. 2);
  - Act No. 52 of 2025 in force 2026-04-01.
- Hydrogen Act arts. 2, 7 and 10; ordinance art. 3 (3.4 kg) and art. 4 (10 years).
- CCS Act arts. 1, 3, 4, 10, 45, 54 and 107; staged commencement dates 2024-08-05, 2024-11-18 and 2026-05-22, matching supplementary provisions art. 1.
- ESPA arts. 7-9 and 42; Cabinet Order art. 1 item 9 (combustible natural gas).
- Oil Stockpiling Act arts. 1, 4-7, 11, 29, 31, 34 and 42.
- Energy Conservation Act arts. 5, 7 and 17.
- NEDO Act art. 16-3.
- GI Fund:
  - 2 trillion yen fund created March 2021;
  - plus 300 billion yen (FY2022 second supplementary budget) and 456.4 billion yen (FY2023 initial budget), total 2.7564 trillion yen as of May 2026;
  - the 321.12 billion yen supply chain project ceiling, and its plan revision on 2025-10-01.
- JERA: certified 2025-12-19; JOGMEC grant decision 2026-02-16; standard and reference price wording; 15 years; fixed amount (定額).
- Hub support: subsidy rate one half.
- Tomakomai hub plan certified 2026-03-27 by the METI and MLIT ministers.
- Oil stocks: 55-day private obligation continued to 2026-05-15, and a second release of 20 days of stocks.

**Corrections made:**
1. JOGMEC Act art. 11(5) is an endeavour duty (努めるものとする), not a mandatory rule. Fixed in the eligibility and financial_exposure text for JPN-JOGMEC-UPSTREAM. Art. 12(1)(ii) is an accounting-segregation clause; that is now said.
2. JPN-STRATEGIC-BUFFER-LNG funding line: fiscal_measure changed from obligated to authorized. The 26.6 billion yen is a plan-level maximum grant, shown in the summary of the plan as change-certified on 2024-11-28. It is not an executed grant agreement. The note now gives the certification number.
3. JPN-GX-ETS: the METI minister collects the fossil fuel levy (art. 11). The GX Promotion Organization carries out the collection work (art. 111(1)(i)). The text no longer says the Organization collects the levy.
4. CCS Act art. 3(3) itself requires the Minister of the Environment to be consulted and to consent before a sea-area specified area is designated. This had been attributed to a search summary.
   - Programs text, provenance limitations and the jp_moe role row have been re-sourced; the role row is now source_checked.
   - Environment Minister consent to storage permits is not stated in the articles read, and that claim was removed.
5. JPN-H2-CFD history:
   - The 2025-12-19 row cited the JOGMEC release for a Mitsui certification that release does not mention. The Mitsui certification now rests on the Mitsui release.
   - The 2026-03-27 row cited the Mitsui release for "further plans incl. Yamanashi". That release covers only the Tomakomai hub plan, so the Yamanashi item is now labelled search-summary only.
6. JPN-H2-HUB-INFRA eligibility: ordinance art. 4(2) sets the minimum continuation period of supply under the plan (10 years from acquisition). It does not set a facility-use rule; the text is corrected. The disposal restriction comes from the JOGMEC page.
7. Special Accounts Act arts. 85(3)(i)(e) and 88(1)(ii)(h) state that subsidies for JOGMEC hydrogen grants (Hydrogen Act art. 10(1)) and geothermal survey grants (JOGMEC Act art. 11(1)(vii)) are paid from the Energy Supply and Demand Account (エネルギー需給勘定, art. 87). Changes made:
   - JPN-H2-CFD account row: re-sourced from a search summary to the Act; now source_checked.
   - Two account rows added: JPN-H2-HUB-INFRA and JPN-JOGMEC-GEOTHERMAL.
   - The JOGMEC-UPSTREAM and OIL-STOCKPILE special-account rows are now source_checked, because the sub-account name is no longer assumed (art. 87).
   - JPN-JOGMEC-GEOTHERMAL funding_type changed from unknown to mixed (statutory channels; budget lines still not read).
8. ips_mapping_review: removed an unsupported "Tomato-Atsuma" co-firing claim from a source_checked row. The JERA release names only Hekinan.
9. program_sector_node: the GX-ETS economy-wide horizontal row now uses tech/stage All/All (brief convention).
10. sources.csv notes updated for jp_special_accounts_act_text, jp_meti_sbl_jera_plan_text and jp_mitsui_release_2026_03_27_page.

**Not refuted, but still unverified (left as ai_extracted or flagged):**
- That the 2 trillion yen GI Fund came from the FY2020 third supplementary budget. A web-search summary of the METI GI Fund page agrees, but meti.go.jp returned 403.
- The GI Fund's legal basis as NEDO Act art. 16-3. This is consistent with the basic policy's footnote, which cites the STI Activation Act art. 27-3 fund reporting duty, but it is not stated outright.
- All SBL facts, the coal benchmark values, the GX-ETS FY2026 price figures, the price-gap envelope and the Hydrogen Act plan list.
- The 2026 oil-stock obligation status after 2026-05-15. LOGISTICS TODAY headlines show the 55-day level continued and a third release was not made (2026-05-15). Status at 2026-12-21 is unknown.

**Additional observations:**
- Act No. 92 of 2026 (designated waterways, promulgated 2026-12-09) also amends the JOGMEC Act, with commencement dates of 2027-06-08 and 2028-04-01. The program records do not cover it.
- The hub grant's METI guideline is titled 脱炭素成長型経済構造移行推進対策費補助金, the GX transition promotion measures subsidy. This suggests a GX budget item, but no budget line was read.
- program_appropriations: the three GI Fund rows are enacted appropriations into a multi-year fund, so they are kept. They are fund-level, not the hydrogen share. If other GI programs (JPN-GI-AUTO, JPN-GI-PEROVSKITE, JPN-GI-OFFSHORE-WIND) later carry the same rows, the totals will be double-counted. The merge step should attach these rows to the fund once.
- No row in program_appropriations is a budget request or envelope. The about 3 trillion yen H2 envelope is correctly held in programs.yml funding as forward_estimate.

**Checks run:** every file parses (python -X utf8 -I); every enumerated value is in jpn/vocab.yml and instruments.csv; every source_id has a sources.csv row and no source id equals an entity id; every geography label is one of the three allowed; every program has snapshots at the three dates.
