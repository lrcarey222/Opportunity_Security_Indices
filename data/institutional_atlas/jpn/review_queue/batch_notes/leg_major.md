# Batch leg_major: notes (2026-12-21)

## What was done
- `legislation.yml` holds 16 `legislation` records and 57 `provisions`. Fields follow the Australian legislation.yml, plus `title_ja` and `heading_ja` (unused). Amounts are in `amount_jpy`.
- `provision_authority.csv` has 70 rows and `legislation_committee.csv` has 63 rows. Both use the Australian headers.
- `sources.csv` has 62 rows. Every row was fetched in this session.
- The 16 legislation records:
  - Enacted Acts:
    - GX Promotion Act 2023: Act No. 32 of 2023, bill 211-12.
    - Its 2025 amendment, which also amended the Resource Effective Use Act: Act No. 52 of 2025, bill 217-28.
    - GX Decarbonisation Power Supply Act: Act No. 44 of 2023, bill 211-26.
    - Economic Security Promotion Act: Act No. 43 of 2022, bill 208-37.
    - ESPA amendments: Act No. 28 of 2024 (bill 213-25) and Act No. 38 of 2026 (bill 221-30, which also amended the JBIC Act).
    - Hydrogen Society Promotion Act: Act No. 37 of 2024, bill 213-16.
    - CCS Business Act: Act No. 38 of 2024, bill 213-17.
    - Act No. 49 of 2020 (bill 201-26): electricity supply resilience and FIP. Recorded as `enacted_pre2021` because FIP took effect on 2022-04-01.
    - Act No. 46 of 2022 (bill 208-43): stable energy supply and demand structure, covering JOGMEC, the Electricity Business Act, the Energy Conservation Act and the Sophisticated Methods Act.
    - Offshore wind EEZ amendment: Act No. 59 of 2025, bill 217-46. It was enacted and has been in force since 2026-04-01.
    - IPA Act and Special Accounts Act amendment for advanced semiconductors and AI (the Rapidus Act): Act No. 30 of 2025, bill 217-11.
    - FY2021 tax reform: Act No. 11 of 2021, bill 204-7. It created the carbon neutrality investment tax, STMA arts 10-5-6 and 42-12-7.
    - FY2024 tax reform: Act No. 8 of 2024, bill 213-1. It created the strategic sectors production credit.
    - JOGMEC Act amendment: Act No. 94 of 2026, bill 222-13. It passed in the baseline 222nd session and is not yet in force.
  - Not enacted: the lapsed 2024 offshore wind bill (213-53), recorded as `legislative_status: lapsed`, `category: proposal`.
- Primary sources:
  - Shugiin bill progress pages (議案審議経過情報) gave the session, bill number, committee referrals, committee results, plenary dates, promulgation date and Act number.
  - The text of each bill as submitted (提出時法律案) gave the statement of reasons (理由), the article headings and the supplementary provisions.
  - The adopted HR amendments (修正案, 可決) were read for 211-12, 211-26 and 221-30.
  - e-Gov Laws API gave the current texts, historical revisions and revision lists used to date commencement.
  - All texts were read in Japanese. English titles are working translations; japaneselawtranslation.go.jp was not used.
- Committee ids follow the `parliament` batch: jp_hr_economy_trade_industry, jp_hc_economy_industry, jp_hr_cabinet, jp_hc_cabinet, jp_hr_financial_affairs and jp_hc_financial_affairs. Committee rows record `referred to` and `reported by` for each House. The committee result (可決 or 修正) is in `limitations`.
- `congress` is the Diet session in which the bill passed: 201, 204, 208, 211, 213, 217, 221 or 222. Bill 217-46 was submitted to the House of Councillors first, and the House of Councillors passed it before the House of Representatives.

## Findings worth flagging
- **Strategic sectors production credit.** Act No. 8 of 2024 added the credit as new paragraphs of STMA art 42-12-7, in the same article as the carbon neutrality (CN) investment tax. In the current STMA text (revision of 2026-12-01) both sit in art 42-12-6: semiconductors in para 3 and other products in para 6.
  - Rates in the bill and the current text agree:
    - Vehicles: 200,000 yen per vehicle, or 400,000 yen without an internal combustion engine (kei cars excluded).
    - Steel: 20,000 yen per tonne.
    - Basic chemicals: 50,000 yen per tonne.
    - Fuel: 30 yen per litre.
    - Logic semiconductors at 130 nm or finer: 16,000 yen per 200 mm wafer equivalent. Other semiconductors: 4,000 yen.
  - Batteries are not a listed product.
  - (Verifier 2026-12-22: the per-unit rates were removed from `amount_jpy`; they stay in the provision summaries only. The only `amount_jpy` left in this batch is the 2.2 trillion yen statutory transfer ceiling in IPA Act art 72, recorded as `authorized`.)
- **GX bonds and the production credit.** Act No. 52 of 2025 amended GX Promotion Act art 7, from 2026-04-01, so that GX bond proceeds may also compensate the revenue lost under STMA art 42-12-6(6) and (7). Supplementary provisions art 12 requires a review of this for FY2033 onward.
- **No 20 trillion yen figure in the GX Promotion Act.** Art 7 allows issuance only within amounts the Diet approves in each year's budget, FY2023-FY2032, with redemption by FY2050. The envelope belongs in programs.yml `funding`, not in provisions.
- **Rapidus Act (Act No. 30 of 2025).**
  - The Act does not name Rapidus. It provides for designation of semiconductors, a public offering and selection by the METI Minister (IPA Act arts 61-68), and IPA equity, subordinated loans and guarantees (art 47(1)(xiii)-(xv)).
  - It also provides AI and semiconductor bonds for FY2025-FY2030 in a new Energy Measures Special Account sub-account (arts 69-71).
  - It sets a statutory ceiling of 2.2 trillion yen on transfers from the FILP Special Account investment account (art 72). This is recorded as `authorized`; it is not an appropriation.
- **GX Promotion Act passage.** The bill was amended in both Houses. The HC amendment was returned to the HR, which consented on 2023-05-12. Only the HR amendment text was read; it changed supplementary provisions art 11(2). The HC amendment text was not read.
- **The "2022 energy supply resilience" Act in the brief.** Act No. 46 of 2022 is titled "stable energy supply and demand structure" and did not amend the Renewable Energy Act. The resilience Act that introduced FIP is Act No. 49 of 2020. Both are recorded.
- **ESPA staged commencement.** This was inferred from which articles appear in each e-Gov revision text:
  - The critical materials and critical technology chapters were in force on 2022-08-01.
  - Art 49 was in force from 2023-04-01, arts 50-51 from 2023-11-01 and art 52 by 2023-11-17.
  - Patent non-disclosure began on 2024-05-01.
- **Not yet in force.**
  - Act No. 94 of 2026 (JOGMEC): e-Gov schedules the main revision for 2027-03-15.
  - Part of Act No. 38 of 2026: one revision is scheduled for 2027-12-16.
  - Their provisions carry those scheduled dates as `effective_date`.

## Could not fetch / not read
- METI and ANRE pages were not attempted (known 403). Cabinet Orders were not read: critical materials designations, the GX-ETS emissions threshold, the H2 Act competent ministers (art 42) and the IPA art 68 agency.
- The House of Councillors pages were not read, because the HC committee data come from the Shugiin bill progress page. NDL minutes were not read.
- e-Gov does not serve the text of amending Acts (404). The amending provisions were read in the bill as submitted on shugiin.go.jp. Where the Diet amended a bill, the adopted HR amendment was read, but the enacted text was not compared line by line.
- These provisions are `ai_extracted` because they rest only on the statement of reasons, captions or partial text:
  - Act No. 49 of 2020 JOGMEC emergency fuel procurement.
  - Act No. 46 of 2022 Mining Act amendment, whose content is unknown.
  - Act No. 44 of 2023 Reactor Regulation Act and Atomic Energy Basic Act amendments.
  - The ESPA critical infrastructure chapter. Its list of covered businesses is from general knowledge.
  - Act No. 11 of 2021 and the FY2024 amendments to the CN investment tax.
  - Act No. 38 of 2026: the medical field, councils and research items.

## ids_referenced_missing
- Atomic Energy Basic Act (原子力基本法): amended by art 5 of Act No. 44 of 2023. It has no master authority id, so no provision_authority row was written. The auth_energy_trade batch flagged the same gap.
- NuRO (使用済燃料再処理・廃炉推進機構): affected by art 3 of Act No. 44 of 2023. No master institution id; the auth batch suggested `jp_nuro`.
- An id for Act No. 45 of 2024 (the ICE Act amendment). The strategic sectors credit depends on certifications under that Act; it is linked only through `jp_ice_act`.

## Open questions
- **P1: Committee id clash.** The prog_fossil_h2_carbon batch uses `jp_hr_economy_industry`, but the parliament batch defines `jp_hr_economy_trade_industry`. This batch follows the parliament batch. One of them needs to be renamed at merge.
- **P1: Committee records by session.** Committees are recorded once, under the 222nd Diet, and bill referrals from the 201st to 221st sessions are linked to those ids. The parliament batch flagged the same question. Confirm this is acceptable, or decide whether session-specific committee records are needed.
- **P2: Later tax reform Acts not recorded.** The CN investment tax window now runs to 2028-03-31 (current STMA art 42-12-6(1)), and the CN and strategic credits moved from art 42-12-7 to art 42-12-6. Neither change was traced to its amending Act. The FY2025 (Act No. 13 of 2025, bill 217-1, amended in the HR) and FY2026 (Act No. 12 of 2026, bill 221-3) tax reform Acts were identified but not read.
- **P2: Effective dates are e-Gov revision dates.** For the ICE-linked tax credits (2021-08-02 and 2024-09-02) and the ESPA 2026 overseas chapter (2026-09-18), the dates are e-Gov revision dates, not dates read in Cabinet Orders.
- **P3: Two minor bills not recorded.** Act No. 57 of 2026 (bill 221-53, IPA and digital administration) and the 2026 Electricity Business Act amendment (Act No. 68 of 2026, bill 221-36) are not recorded here. The latter was covered by auth_energy_trade.
- **P3: Ambiguous titles.** Act No. 49 of 2020 is described as renaming the renewable energy Act, and Act No. 46 of 2022 as renaming the Sophisticated Methods Act. Only the before and after titles were seen; the renaming clause itself was not read.

## Corrections for existing records
- auth_energy_trade cites Act No. 52 of 2025 only as a Resource Effective Use Act amendment. It is the same Act as the 2025 GX Promotion Act amendment (GX-ETS), and is recorded once here as `jp-gx-promotion-amendment-act-2025`.
- prog_fossil_h2_carbon `institution_program_role.csv` uses `jp_hr_economy_industry`. Use the parliament batch id `jp_hr_economy_trade_industry` instead.

## Verification
Adversarial verifier, 2026-12-22. Primary sources were fetched again this session. No METI pages were used.

**Diet records.** All 17 Shugiin bill-progress pages were re-fetched and parsed by script. For all 16 records, the following match the pages:
- session and bill number;
- House of Representatives receipt date;
- committee of referral, referral date, report date and result in each House;
- plenary dates;
- promulgation date and Act number.

All 63 `legislation_committee` rows match the pages exactly: committee, activity and date. Committee names map to the parliament batch ids: 経済産業 to jp_hr_economy_trade_industry and jp_hc_economy_industry; 内閣 to jp_hr_cabinet and jp_hc_cabinet; 財務金融 (HR) to jp_hr_financial_affairs and 財政金融 (HC) to jp_hc_financial_affairs.

Other Diet facts confirmed:
- The 2024 offshore wind bill (213-53): HC committee 内閣, 閉会中審査, then shown as 未了 in the 214th-session list (kaiji214). The 214th session was dissolved on 2024-10-09.
- Session types, from the Shugiin session list (kaiki.htm): 221st special session (特別会, 2026-02-18 to 2026-07-25); 222nd extraordinary session (臨時会, opened 2026-10-05, 80 days). The baseline of 222 is correct.

**Statute text (e-Gov API v2).** Re-read and confirmed:
- **STMA art 42-12-6**, current revision of 2026-12-01 (Act No. 12 of 2026):
  - CN investment window to 2028-03-31; Act No. 70 of 2021 is the start reference.
  - Semiconductors: 16,000 and 4,000 yen per 200 mm wafer, with the 130 nm threshold, the 7/8/9-year step-down and a 20 per cent cap.
  - Other products: vehicles 200,000 and 400,000 yen (kei cars excluded); steel 20,000 yen per tonne; basic chemicals 50,000 yen per tonne; fuel 30 yen per litre; 40 per cent cap and four-year carry-forward.
  - Certifications from the commencement of Act No. 45 of 2024 to 2027-03-31.
  - Batteries are not listed.
- **GX Promotion Act** (current, 2026-04-01):
  - Art 7: FY2023-FY2032, PFA art 4(1) override, and compensation for STMA 42-12-6(6)-(7).
  - Art 8: redemption by FY2050.
  - Art 111(1)(i)-(x) and (2).
  - Art 33: Cabinet Order emissions threshold.
- **GX Promotion Act** (2024-02-16 revision): art 11 levy from FY2028; art 15 allocation from FY2033; art 23(3); art 66.
- **IPA Act**: art 47(1)(xii)-(xv); art 55 (FY2025-FY2032); art 61; art 69 (FY2025-FY2030); art 70 (FY2050); art 71 (new account); art 72 (2.2 trillion yen plus Shoko Chukin share proceeds).
- **ESPA** (2026-09-18): arts 7, 14, 31, 34, 42 and the Appended Table (NIBIOHN, JOGMEC, NEDO), 44, 50 (electricity, gas, oil refining and others listed; port transport in item viii), 63, 85-2 and 85-8.
- **Hydrogen Act**: art 3 and art 10. In force 2024-10-23.
- **CCS Act**: arts 3, 4 and 45.
- **Offshore wind Act** (current title 海洋再生可能エネルギー発電設備の整備に関する法律, which confirms the rename): arts 1, 33 and 37.
- **Electricity Business Act** art 27-29-2: 40 years plus authorised extension, 2025-06-06 revision.
- **JOGMEC Act**, 2027-03-15 UnEnforced revision: art 11(1)(i) items イ-チ, (i-2), (i-3) and (vii-2).
- **Commencement dates**: e-Gov revision lists re-read for GX, ESPA, H2, CCS, JOGMEC, ICE, IPA, Offshore wind, EBL, RE Act and REU Act. Every effective date cited in the batch appears as a revision date.

**Corrections made:**
1. `stma-spc-evs` and `stma-spc-semis`: `amount_jpy` (400000; 16000) and `fiscal_measure: authorized` removed and set to null. A per-unit tax credit rate is not a ceiling, budget line or revenue-loss estimate, and could be summed by mistake.
2. Tax credit summaries:
   - Added the statutory limit to the lesser of the per-unit amount and the investment amount (all three provisions).
   - Added the certification deadline 2027-03-31 and the wage and investment conditions (art 42-12-6(14)) to the vehicles provision.
   - Added the 20 per cent year-of-use cap for semiconductors.
   - Removed "sustainable aviation fuel" as the reading of 燃料. It was not in the text read; the definition is in ICE Act art 2(14).
3. `provision_authority.csv`:
   - **Deleted** the row `...:art72-filp-transfer -> jp_filp_act (conditions)`. IPA Act art 72 does not refer to a FILP Act; the transfer is from the FILP Special Account investment account, so the relationship was inferred.
   - `...:ch6-bonds -> jp_special_accounts_act`: source changed to the bill text (art 2 of the amending Act).
   - `...:ch5-2-overseas -> jp_jbic_act_2011`: effect changed from amends to conditions, and downgraded to ai_extracted. The JBIC Act amendment text was not read.
4. `art1-2-ebl`: limitation added. e-Gov shows six EBL revision dates attributed to Act No. 49 of 2020 (2020-06-12 to 2022-11-01).

**Not refuted / no change:** Act numbers, promulgation dates, bill numbers, `congress` values, enacted and lapsed statuses, and the not-yet-in-force flags (JOGMEC 2027-03-15; ESPA 2027-12-16). No program_appropriations, budget or envelope amounts are recorded in this batch. The GX 20 trillion yen envelope is correctly kept out. Geography labels, vocab values, instrument ids, sector ids, institution ids and authority ids all match the master and vocab lists. All committee ids exist in parliament/committees.yml.

**Additional open questions found by the verifier:**
- **P2.** Later Acts that amend Acts recorded here, none recorded:
  - Act No. 92 of 2026: 原油等の安定的な輸送の確保のための指定水路の利用の合理化に関する法律, a new Act promulgated 2026-12-09 (222nd session) that also amends the JOGMEC Act from 2026-12-09, 2027-06-08 and 2028-04-01.
  - Act No. 29 of 2026: an ICE Act amendment, promulgated 2026-06-05. It may affect the certifications behind the STMA credits.
  - Act No. 22 of 2026: Ministry of the Environment Establishment Act amendment, which amends the CCS Act from 2026-07-01. The CCS text cited is that revision.
  - Act No. 98 of 2026: consequential amendments to the RE Act and the REU Act, promulgated 2026-12-18.
  - Act No. 64 of 2026: Financial Instruments and Exchange Act amendment, which touches ESPA and the ICE Act.
- **P3.** The JOGMEC 2027-03-15 revision text read by the verifier may also include changes made by Act No. 92 of 2026. The item-by-item attribution to Act No. 94 rests on the bill text the researcher read.
- Residual: the ESPA critical-infrastructure provision stays ai_extracted. Its article captions were not re-read, but art 50 now confirms electricity and gas among the covered businesses.

Verdict: the batch largely holds. No invented legislation or committee events were found. Four corrections were made and one inferred crosswalk row was deleted.

