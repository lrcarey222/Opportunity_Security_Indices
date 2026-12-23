# Batch auth_energy_trade: notes (2026-12-21)

## What was done
- 19 authority records written to `authorities.yml` (fields as the Australian authorities.yml, plus `title_ja`; amendments also carry `act_ja` where useful).
- 63 rows in `institution_authority.csv` (Australian header).
- 66 sources in `sources.csv`. Each e-Gov law has one source for the current text (`jp_egov_<law>_text`, law_data API) and one for its revision history (`jp_egov_<law>_revs`, law_revisions API). Separate sources cover specific historical or not-yet-in-force revisions, two Cabinet Orders and 20 Shugiin bill-progress pages.
- Two sources are not cited in a record: `jp_egov_ebl_2023_text` (used only for the 2023-to-2024 caption diff that confirmed which provisions Act No. 44 of 2023 added from 2024-04-01) and `jp_sangiin_home_page` (Diet session evidence, below).
- Primary texts were read in Japanese from the e-Gov Laws API (current revisions listed in each source note). English titles are working translations. japaneselawtranslation.go.jp was not used, so no official English translation version is cited.
- `source_checked` means a value was read in the fetched Japanese text or on a Diet page. Crosswalk rows that rest on bureau-level inference (ANRE, MOF International Bureau, METI Trade Policy Bureau, Customs, METI as the battery business minister) are `ai_extracted`.

## Findings worth flagging
- **Diet baseline session:** the 222nd session (extraordinary). It was convened on 2026-10-05 and extended to 2026-12-23 (House of Councillors home page). Shugiin has no bill list for a 223rd session.
- **2025 EEZ amendment to the offshore wind Act was enacted:** Act No. 59 of 2025 (bill 217-cabinet-46), promulgated 2025-06-11 and in force 2026-04-01. It renamed the Act 海洋再生可能エネルギー発電設備の整備に関する法律 and added Chapter 4 (EEZ). The 2024 bill (213-53) stalled in the House of Councillors.
- **Electricity Business Act amended by Act No. 68 of 2026** (bill 221-cabinet-36, promulgated 2026-07-24). Provisions in force by 2026-12-02 include certified backbone transmission plans, OCCTO loans to certified TSOs and large generators, and a budget subsidy power to OCCTO (art 28-56-2). The restructuring of the wholesale exchange is still pending (scheduled 2027-07-23).
- **FEFTA amended by Act No. 30 of 2026** (bill 221-cabinet-27, promulgated 2026-06-05). Its main provisions are not yet in force; e-Gov lists 2027-01-04. A few minor provisions took effect on promulgation (2026-06-05). It adds indirect acquisitions via foreign entities, mitigation-change notifications, and art 29-2 powers over non-notified investments. (Corrected in verification.)
- **Resource Effective Use Act amended by Act No. 52 of 2025** (in force 2026-04-01). Batteries (sealed lead up to 234 kC, alkaline, lithium) and lithium-battery power units are designated recycling products under Cabinet Order Appended Table 6. Act No. 43 of 2026 is partly in force (stages 2026-06-19 and 2026-09-16); its last stage is pending (2028-12-18). (Corrected in verification.)
- **The reprocessing Act's legal number is Act No. 48 of 2005.** The master id `jp_reprocessing_act_2016` refers to the 2016 restructuring (Act No. 40 of 2016). It was renamed again in 2024 under the GX power supply Act.
- **No legal term for the LTDA, capacity market or revenue cap in the EBL:** none of these names appears in the statute. They rest on OCCTO's art 28-40(1)(v) task with business rules approved by METI, and on arts 17-2 and 18. This is flagged in interpretation_flags.

## Could not fetch / not read
- METI and ANRE pages were not attempted (known 403). OCCTO business rules, ministerial ordinances, notices (FIT/FIP prices, non-fossil targets) and most Cabinet Orders were not read.
- e-Gov does not serve the text of amending Acts (for example Act No. 44 of 2023). Their structure was read from the Supplementary Provisions reproduced in the amended Acts.
- These original titles come from general knowledge, not a fetched source: FEFTA (1949), Reprocessing Act (2005), JAEA Act (2004), REU Act (1991).

## ids_referenced_missing (suggested, not created)
- Nuclear Reprocessing and Decommissioning Organisation (使用済燃料再処理・廃炉推進機構, NuRO); suggested id `jp_nuro`.
- Atomic Energy Commission (原子力委員会); mapped to jp_cao here.
- Japan Green Investment Corp. for Carbon Neutrality (株式会社脱炭素化支援機構); suggested `jp_jicn`.
- MAFF (art 4(2) of the RE Act; GW Act art 64); suggested `jp_maff`.
- Council on Customs, Tariff, Foreign Exchange and Other Transactions (関税・外国為替等審議会).
- Atomic Energy Basic Act (原子力基本法): an authority amended by art 5 of Act No. 44 of 2023 that is not in the master list.

## Open questions
- **P1:** Should the master list add `jp_nuro` and an Atomic Energy Commission id? The reprocessing and final disposal records currently route these bodies to jp_meti and jp_cao only.
- **P1:** Committee ids for crosswalks. The bills were examined by the 経済産業 committees of both Houses. The exceptions are offshore wind (国土交通 in 2018, 内閣 in 2025), FEFTA and the Customs Tariff Act (HR 財務金融, HC 財政金融) and the GW Act (環境). The committee batch should mint the ids.
- **P2:** FEFTA commencement. Confirm the Cabinet Order that fixes 2027-01-04 for Act No. 30 of 2026.
- **P2:** EBL Act No. 68 of 2026. Trace which provisions took effect on 2026-07-24, 2026-08-03 and 2026-12-02.
- **P3:** Confirm attribution of FEFTA art 27-2 to Act No. 60 of 2019. (The GW Act Chapter 6 attribution to Act No. 60 of 2022 was confirmed in verification.)

## Corrections for existing records
- None. The master authority id `jp_reprocessing_act_2016` should be read as Act No. 48 of 2005 as restructured in 2016, and renamed in 2024.

## Verification
Adversarial verification on 2026-12-22. Primary sources were re-fetched this session:
- e-Gov law_revisions for all 18 Acts.
- e-Gov law_data current texts for all 18 Acts, plus the AD Cabinet Order, the REU Cabinet Order and the FEFTA 2027-01-04 unenforced revision.
- 13 Shugiin bill-progress pages: 211-26, 221-36, 221-27, 222-13, 217-46, 213-53, 197-5, 213-16, 200-13, 221-6, 217-28, 177-51 and 190-17.
- The sangiin.go.jp home page.

**Confirmed (more than 40 claims):**
- Every Act number and promulgation date.
- Every current-revision date and every pending-revision date, including EBL 2026-12-02 / 2027-07-23, RE Act 2026-12-18, FEFTA 2026-08-12 / 2027-01-04 and Energy Conservation 2025-06-01 / 2027-03-15 (Act No. 94 of 2026).
- The 222nd extraordinary session, convened 2026-10-05 and extended to 2026-12-23.
- Bill numbers, committee referrals (経済産業, 財務金融/財政金融, 国土交通, 内閣) and passage dates.
- The following article contents:
  - EBL arts 1, 2-12, 17-2, 27-3-2, 27-3-3, 27-28-2, 27-29-2(1)-(5) (including the Atomic Energy Commission opinion in para 5), 27-29-7, 28-4, 28-40, 28-41(3), 28-49, 28-50, 28-50-2, 28-56-2 and 66-2.
  - H2 Act arts 1-3, 7(5)(v), 10, 32-34, 37 and 42.
  - CCS Act arts 1, 3, 45 and 54.
  - RE Act arts 2-2, 2-6, 4, 15-2, 15-5, 36, 37 and 43.
  - OSW Act arts 1, 6, 10, 13, 31-33.
  - FEFTA arts 1, 10, 25, 27, 27-2, 48, 55-5 and new arts 27-3 and 29-2.
  - CTA arts 6-9, and AD Cabinet Order arts 7 and 18.
  - Oil Act arts 4, 5, 7, 29, 31 and 42.
  - RRL art 43-3-32.
  - Reprocessing Act arts 1, 5, 11, 49, 54 and 55.
  - Final Disposal Act arts 3, 6, 11 and 56.
  - JAEA Act arts 17, 25 and 28.
  - BEA arts 11 and 12.
  - GW Act arts 8, 20, 22-2, 26, 36-2, 57-4 and 64, and the chapter TOC.
  - REU Act arts 23(3)-(4), 53, 54 and 65(1)(vi).
  - Mining Act arts 2, 3, 6-2, 38 and 145.
  - EC Act arts 3, 7 and 149.
  - Sophisticated Methods Act arts 3, 5 and 7-9.

**Corrected:**
1. jp_fefta_1949, Act No. 30 of 2026:
   - It was described as "not yet in force". In fact minor provisions took effect on promulgation, 2026-06-05 (Suppl. Prov. art 1 proviso; e-Gov revision 2026-06-05); the main provisions are pending (2027-01-04).
   - It was wrongly said to add art 28-2. Art 28-2 already exists in the current text; the Act inserts a new para 7 in arts 27-2 and 28-2.
   - The status_note was updated.
2. jp_fefta_1949: statutory_purpose now records art 1, which was read this session.
3. jp_fefta_1949: the Act No. 28 of 2022 summary now gives both stages (2022-05-10 and 2023-06-01).
4. jp_offshore_wind_act_2018:
   - Art 6(4) states that the Prime Minister drafts the basic policy and seeks a Cabinet decision. The crosswalk limitation saying a Cabinet decision was "not stated" was wrong and has been corrected, along with authorized_activities and decision_maker.
   - price_floor_cfd was removed from permitted_instruments. It is not supported by the Act's text; price support rests on the RE Act.
   - The limitation's reference to art 23 was corrected: art 23 concerns succession to a selected operator's status.
5. jp_resource_effective_use_act:
   - Act No. 43 of 2026 was described as "not yet in force". It is partly in force (e-Gov stages 2026-06-19 and 2026-09-16); only the 2028-12-18 stage is pending.
   - The Act No. 52 of 2025 summary now includes the 2025-06-14 partial stage.
6. jp_global_warming_act:
   - Chapter 9 spans arts 43-57-19, not arts 43-57-18 (citation corrected).
   - Act No. 60 of 2022 is confirmed as the source of Chapter 6 (arts 36-2 to 36-39), by its Supplementary Provisions.
7. jp_re_special_measures_act_2011: under art 37 METI *certifies* electricity-intensive establishments for surcharge reduction. The record said it "sets reductions".
8. jp_electricity_business_act_1964: the Act No. 46 of 2022 summary now lists all three e-Gov stages.
9. jp_reprocessing_act_2016: the 2005 original title is now supported by the amending Act title in the e-Gov list, so it is no longer general knowledge only.
10. jp_oil_stockpiling_act: a limitation was added because the 1975 original title was not checked.

**Nothing deleted.** No invented authorities, amounts or relationships were found. This batch contains no program_appropriations, no yen amounts and no funding rows. Every row uses geography "Japan (national)". No source id equals an entity id, and no URL is reused. All vocab values are valid.

**Residual items (not changed):**
- Bureau-level crosswalk rows remain ai_extracted: ANRE, MOF IB, METI TPB and Customs.
- jp_egc "reviewer" cites Suppl. Prov. of Act No. 68 of 2026 art 4(2), which was not re-read.
- The CCS row cites art 19(4), which was not re-read.
- The JAEA Act lists rd_grant_mission/grant although JAEA performs R&D itself under operational grants. This is a classification question for review.
- The original titles of the 1949 FEFTA, the 1991 REU Act and the 2004 JAEA Act remain general knowledge.
- The attribution of FEFTA art 27-2 to Act No. 60 of 2019 is still not traced.

