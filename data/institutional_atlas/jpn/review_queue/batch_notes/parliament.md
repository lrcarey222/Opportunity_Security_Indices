Baseline Diet session: 222nd Diet (第222回国会), extraordinary session (臨時会), convened 2026-10-05, 80 days (69 days plus an 11-day extension), closing 2026-12-23; in progress on 2026-12-21. Sources: jp_hc_current_session_page ("令和8年10月5日～令和8年12月23日（80日間）") and jp_hr_session_list_page (convened 2026-10-05; 80 days = 69 + 11; end date not yet printed). `congress` = 222 in every record.

# Staging batch: parliament (Japanese Atlas)

## What was done

* Confirmed the session sequence from the HoR session list: 219th extraordinary (2025-10-21 to 2025-12-17), 220th ordinary (convened 2026-01-23 and the HoR dissolved the same day), 221st special (2026-02-18 to 2026-07-25), 222nd extraordinary (from 2026-10-05).
* `committees.yml`: 32 records for the 222nd Diet.
  * HoR (15): 13 standing committees (Cabinet; Internal Affairs and Communications; Foreign Affairs; Financial Affairs; Education, Culture, Sports, Science and Technology; Health, Labour and Welfare; Economy, Trade and Industry; Land, Infrastructure, Transport and Tourism; Environment; Security; Fundamental National Policies; Budget; Audit and Oversight of Administration) and 2 special committees (Reconstruction from the Great East Japan Earthquake and Investigation of Nuclear Power Issues; Regional Revitalisation, Children Policy and the Formation of a Digital Society).
  * HoC (17): 13 standing committees (Cabinet; General Affairs; Foreign Affairs and Defense; Financial Affairs; Education, Culture and Science; Health, Welfare and Labour; Economy and Industry; Land and Transport; Environment; Fundamental National Policies; Budget; Audit; Oversight of Administration), 2 special committees (ODA, International Cooperation, Humanitarian Assistance; Digital Society and Artificial Intelligence) and 2 research commissions (Natural Resources and Energy, and a Sustainable Society; National Life and Economy).
  * There is no special committee on economic security or on energy in either House in the 222nd Diet (HoR list of 7 special committees and HoC list of 9 checked). Energy is covered in the HoC by the research commission on resources and energy. Nuclear issues are covered in the HoR by the reconstruction and nuclear special committee.
  * The two digital special committees were included because the 2026 amendment of the Information-technology Promotion Act (the IPA Act) was examined by committees of the same name in the 221st Diet. They are not on the task list; remove them if they are out of scope.
  * `formal_jurisdiction` translates HoR Rules art. 92 and HoC Rules art. 74 in full for each committee. Both texts were read on the House websites. Special committee and research commission remits are translated from the establishing resolutions in the plenary minutes (NDL Diet Record API, 2026-10-05 and 2025-10-21). Chairs come from each committee's member list; the HoC romanisation is from the HoC English officers page, and the HoR romanisation is the agent's, from the furigana.
  * `committee_kind` uses `standing_committee`, `special_committee` and `research_committee`. Extra fields beyond the Australian schema: `name_ja`, `members`, `chair`, `chair_ja`, `chair_as_of`.
* `committee_institution.csv` has 118 rows: 106 `subject_allocation`, 4 `statutory_oversight` and 8 `inquiry`.
  * A row is `source_checked` only where the rule names the body itself: the ministries, the JFTC, the Cabinet, the Cabinet Office, local public entities (HoR) and the Board of Audit (HoR). Rows for agencies and corporations under a ministry are derived. They are `source_checked` where this session read the Act's competent-minister article (主務大臣): NEDO art. 20, JOGMEC art. 23, JETRO art. 15, IPA art. 59, JBIC art. 43-2, DBJ art. 29, JFC art. 64, JICA art. 43, JAEA art. 28, and NRA via NRA Establishment Act art. 2. All other derived rows are `ai_extracted`.
  * Shared allocations are recorded on purpose and are not duplication: JFC (MOF and METI committees), JAEA (MEXT and METI committees), JICA (foreign-affairs and finance committees).
  * Budget committees are linked to `jp_mof_budget` (inferred; the rule allocates "the budget").
  * Audit and oversight committees are linked with `statutory_oversight` to `jp_boa` and `jp_mic_aeb`.
* `authority_committee.csv` has 122 rows: 102 `formal_rule`, 8 `reported_or_markup`, 6 `inferred` and 6 `appropriations_allocation`. Every master authority id is covered.
  * The administering ministry was established from the current e-Gov text of each Act (API v2): the competent-minister article where one exists, otherwise the ministers named in the main provisions. A `formal_rule` row is `source_checked` only where a competent-minister article was read, or where a bill progress page confirms the same committee. Rows that rest on minister counts are `ai_extracted`.
  * `reported_or_markup` rows come from HoR bill progress pages (議案審議経過). They cover cases where a committee other than the ministry committee examined a bill: ESPA and JBIC 2026 in the Cabinet committees, offshore wind 2025 in the Cabinet committees, IPA Act 2026 in the digital special committees, and the GX Power Supply Act, which is an amending Act. The `referral` basis was not used, because the validator flags it.
* `sources.csv` has 81 rows, all fetched this session. They comprise the House Rules, the Diet Act, House web pages, NDL minutes, 14 bill progress pages and 35 e-Gov Act texts. The e-Gov sources use ids `jp_egov_<law_id>` and the canonical law URL, so they cannot clash with ids from other batches.

## Bill referrals read (for the legislation batch; HoR bill progress pages)

| Bill | HoR committee (referred) | HoC committee (referred) | Promulgated |
|---|---|---|---|
| 208th Cabinet No. 37 ESPA | Cabinet (2022-03-17) | Cabinet (2022-04-13) | 2022-05-18, Act No. 43 of 2022 |
| 211th Cabinet No. 12 GX Promotion Act | ETI (2023-03-09; amended) | Economy and Industry (2023-04-14; amended) | 2023-05-19, No. 32 |
| 211th Cabinet No. 14 JBIC Act amendment | Financial Affairs (2023-03-15) | Financial Affairs (2023-04-03) | 2023-04-14, No. 11 |
| 211th Cabinet No. 26 GX Power Supply Act | ETI (2023-03-30; amended) | Economy and Industry (2023-05-10) | 2023-06-07, No. 44 |
| 213th Cabinet No. 1 Income Tax Act etc. amendment (FY2024 tax reform) | Financial Affairs (2024-02-13) | Financial Affairs (2024-03-08) | 2024-03-30, No. 8 |
| 213th Cabinet No. 16 Hydrogen Society Promotion Act | ETI (2024-03-12) | Economy and Industry (2024-04-24) | 2024-05-24, No. 37 |
| 213th Cabinet No. 17 CCS Business Act | ETI (2024-03-12) | Economy and Industry (2024-04-24) | 2024-05-24, No. 38 |
| 213th Cabinet No. 25 ESPA amendment | Cabinet (2024-03-19) | Cabinet (2024-04-17) | 2024-05-17, No. 28 |
| 217th Cabinet No. 11 IPA Act and Special Accounts Act amendment | ETI (2025-03-25) | Economy and Industry (2025-04-16) | 2025-05-14, No. 30 |
| 217th Cabinet No. 24 DBJ Act amendment | Financial Affairs (2025-04-08) | Financial Affairs (2025-04-16) | 2025-05-16, No. 36 |
| 217th Cabinet No. 28 GX Promotion Act and Resource Effective Use Act amendment | ETI (2025-04-22) | Economy and Industry (2025-05-19) | 2025-06-04, No. 52 |
| 217th Cabinet No. 46 offshore wind amendment (introduced in the HoC first) | Cabinet (2025-05-27) | Cabinet (2025-04-07) | 2025-06-11, No. 59 |
| 221st Cabinet No. 30 ESPA and JBIC Act amendment | Cabinet (2026-04-28; amended) | Cabinet (2026-05-27) | 2026-06-17, No. 38 |
| 221st Cabinet No. 53 Digital Administration Act and IPA Act amendment | HoR regional and digital special (2026-04-21) | HoC digital and AI special (2026-06-12) | 2026-07-17, No. 57 |

## Could not fetch or not read

* The official English translation of the House Rules was not read, and the HoR English pages fetched do not list committee names. HoR English names are the commonly used translations; the HoC English names come from the HoC officers page.
* For the 217th offshore wind bill, the HoR referral date shown (2025-05-27) is later than the HoC referral date (2025-04-07). Verifier: the page shows the bill was introduced in the House of Councillors first (HoC received 2025-03-07, passed 2025-04-11; HoR received 2025-04-11). It is a 217th Diet submission, not a carry-over.
* Cabinet Orders that set competent ministers were not read: FEFTA art. 69-2, ESPA product allocation, and the customs tariff Cabinet Orders.
* Also not read: the organisation orders for bureaux and external agencies (ANRE, the SME Agency, NTA, ATLA, AEB, MOF bureaux), and the Acts establishing AIST, JST and NUMO's supervision.
* Not read: the reports of the HoC research commissions for 2026 (shigen2026.pdf, kokumin2026.pdf).
* meti.go.jp was not needed. No WebSearch was used.

## Open questions

* P1: Confirm whether the two digital special committees and the HoC ODA special committee are in scope. They are included because the IPA Act and JICA links depend on them.
* P1: Committees are recorded once, under the 222nd Diet. Legislation from earlier sessions (208th, 211th, 213th, 217th, 221st) was examined by committees with the same names. Standing committee names under Diet Act art. 41 do not appear to have changed in that period, but this was not verified for each session. Special committees are re-established each session.
  * Decide whether the legislation batch should link earlier-session activity to these ids, as done here, or whether session-specific committee records are needed, as in the Australian 46th/47th records.
* P2: HoC Rules art. 80-2 says research commissions are set up in the first Diet convened after an ordinary election. That was the 218th Diet (2025-08-01 to 2025-08-05). The minutes show the three commissions were established on 2025-10-21, in the 219th Diet. The reason was not checked. The expiry date (July 2028, the end of the term of the half elected in 2022) was also not checked.
* P2: The GX Promotion Act, NEXI Act, RE Special Measures Act, oil stockpiling, mining, reprocessing, final disposal and sophisticated-methods Acts have no general competent-minister article (the text search found none). Their METI attribution rests on minister counts in the main provisions (ai_extracted).
* P2: The STMA strategic-production credit is linked to the 213th tax bill (Act No. 8 of 2024) from knowledge. The Act text inserting it was not read.
* P3: `jp_nss` is linked to the Security and Foreign Affairs and Defense committees, because the NSC is excluded from the Cabinet committee. NSS business other than NSC matters may fall to the Cabinet committees.
* P3: The House of Councillors Board of Information Oversight and Review (情報監視審査会) now also oversees the designation of important economic security information (重要経済安保情報). No master authority exists for the 2024 Act on the Protection and Utilization of Critical Economic Security Information, so the board is not recorded. Consider adding it if economic-security information protection is in scope.
* P3: `jp_ndl` is allocated by the Committees on Rules and Administration (HoR art. 92 item 16(5); HoC art. 74 item 16), which were not recorded. Its committee_institution rows are therefore missing.

## Corrections for existing records

* Offshore wind Act (`jp_offshore_wind_act_2018`): e-Gov's current title is 海洋再生可能エネルギー発電設備の整備に関する法律 (Act No. 89 of 2018). The Act was renamed by the 2025 amendment (Act No. 59 of 2025, promulgated 2025-06-11, examined by the Cabinet committees). Its former title was 海洋再生可能エネルギー発電設備の整備に係る海域の利用の促進に関する法律.
* `jp_reprocessing_act_2016` is Act No. 48 of 2005. Its current e-Gov title is 原子力発電における使用済燃料の再処理等の実施及び廃炉の推進に関する法律. The 2016 amendment created the current fund and organisation scheme. The id year refers to that amendment, not to the enactment.
* Hydrogen Act (`jp_hydrogen_society_act_2024`): the exact title is 脱炭素成長型経済構造への円滑な移行のための低炭素水素等の供給及び利用の促進に関する法律 (Act No. 37 of 2024). It reads "移行のための", not "移行の推進のための".
* Sophisticated methods Act (`jp_sophisticated_methods_act`): e-Gov's current title is エネルギー供給事業者によるエネルギー源の環境適合利用及び化石エネルギー原料の有効な利用の促進に関する法律 (Act No. 72 of 2009; latest amendment promulgated 2022-05-20). Check this against any record that uses the 非化石エネルギー源 title.
* ESPA (`jp_espa_2022`): in force as amended. The amendments include Act No. 28 of 2024 and Act No. 38 of 2026 (ESPA and JBIC Act amendment, promulgated 2026-06-17); e-Gov's current revision took effect 2026-09-18.
  * The JBIC Act (`jp_jbic_act_2011`) is also amended by Act No. 38 of 2026.
* IPA Act (`jp_ipa_act`): amended by Act No. 30 of 2025 (IPA Act and Special Accounts Act) and by Act No. 57 of 2026 (Digital Administration Act and IPA Act).
* Special Accounts Act (`jp_special_accounts_act`): amended by Act No. 30 of 2025.
* DBJ Act (`jp_dbj_act`): amended by Act No. 36 of 2025.
* GX Promotion Act (`jp_gx_promotion_act_2023`): amended by Act No. 52 of 2025, together with the Resource Effective Use Act.

## Verification

Adversarial verifier, 2026-12-22. Primary sources re-fetched this session: the HoR Rules (art. 92 in full, arts 94-100, supplementary provisions to 2026-02-18), the HoC Rules (arts 74 to 74-4, 80-2), the Diet Act (arts 41, 45, 54-2; e-Gov), the HoR session list (kaiki.htm), the HoR committee list, six committee member lists (HoR ETI, Budget, Reconstruction and Nuclear; HoC Environment, Fundamental National Policies, National Life and Economy research commission), the plenary minutes via the NDL API (HoR 222nd 2026-10-05, HoC 222nd 2026-10-05, HoC 219th 2025-10-21), 14 HoR bill progress pages, and the e-Gov texts of 16 Acts (ESPA, Hydrogen, CCS, JBIC, DBJ, Electricity Business, Global Warming, JAEA, JICA, NEDO, GX Promotion, offshore wind, IPA, Resource Effective Use, 5G Promotion, Industrial Competitiveness Enhancement) plus the NRA Establishment Act.

Confirmed (about 45 claims): the 222nd Diet (extraordinary, convened 2026-10-05, 80 days = 69 + 11; the session list does not print the end date, which the HoC page gives as 2026-12-23); the 13 + 2 HoR and 13 + 2 + 2 HoC records exist under those Japanese names; no special committee on economic security or energy in either House (HoR list of 7, HoC resolution establishing 8 special committees on 2026-10-05); member counts in art. 92 and art. 74 match every standing committee record; jurisdiction translations of art. 92 items 1, 2, 5, 9, 11, 12, 14, 15 and art. 74 items 1, 5, 9, 11, 13-15 are faithful; special committee and research commission remits match the minutes; the sampled chairs are right (IWATA Kazuchika, SAITO Ken, MUTO Yoji, INOGUCHI Kuniko, ASADA Hitoshi, NOGAMI Kotaro); all 14 bill referrals, examination results, promulgation dates and Act numbers in the referral table; the competent-minister articles cited for ESPA art. 86, Hydrogen art. 42, CCS art. 136, JBIC art. 43-2, DBJ art. 29, Electricity Business art. 113-2, Global Warming art. 64, JAEA art. 28, JICA art. 43, NEDO art. 20, IPA art. 59, Resource Effective Use art. 65 and 5G art. 34; no competent-minister article in the GX Promotion Act or the offshore wind Act; the NRA is an external bureau of MOE (NRA Establishment Act art. 2).

Corrections made in place:
* Offshore wind 217th Cabinet bill No. 46: the claim that it was "first submitted in the 213th Diet and carried over" is not supported by the bill page. The page lists it as a 217th Diet bill introduced in the House of Councillors first, which explains why the HoC referral came before the HoR referral. Corrected in committees.yml (jp_hr_cabinet limitations), in both authority_committee rows and in this file. The unsupported reason for the Cabinet-committee referral ("covers the Cabinet Office (comprehensive ocean policy secretariat)") was removed.
* GX Promotion Act formal_rule rows (2): downgraded to ai_extracted. The Act has no competent-minister article, so the METI attribution rests on counting minister mentions, which is the batch's own rule for ai_extracted.
* Industrial Competitiveness Enhancement Act rows (2): downgraded to ai_extracted. Art. 147 makes the competent minister for most items the minister in charge of the business concerned, so it does not name METI alone.
* Boilerplate in authority_committee limitations, "the Act names that ministry's minister as competent minister", was false for 42 rows. In 36 rows based on minister counts it now reads that the minister is taken to be the competent minister. In 6 NRA-based environment-committee rows (Electricity Business Act, Reactor Regulation Act, JAEA Act) it now says the Act assigns functions to the NRA, which is an external bureau of MOE (the NRA is a commission, not the minister).
* committee_institution jp_nra subject_allocation rows (2): source changed to the new source jp_egov_424ac1000000047 (NRA Establishment Act art. 2), which the rows relied on but sources.csv lacked.
* sources.csv: 11 rows added. 10 HoR bill progress pages (208-37, 211-12, 211-14, 213-1, 213-16, 213-17, 213-25, 217-11, 217-24, 217-28) are cited in committees.yml and the referral table but were missing from sources.csv, so the researcher's count of "14 bill pages" had only 4 sources. The 11th is the NRA Establishment Act.
* Research commission expiry: Diet Act art. 54-2(2) (read) provides that a commission lasts until the term of half the members of the House of Councillors expires. Records updated; the exact July 2028 date was not checked.

Not refuted but noted:
* 5G Promotion Act art. 34(1)(v) also names the Minister of Finance, and ESPA art. 86(1)(i) and (3) name the PM and the Minister of Finance. No Financial Affairs committee rows are recorded for either Act. This is an omission, not an error; review whether to add them.
* The HoR also has an Information Oversight and Review Board (情報監視審査会; on the HoR committee list), not only the HoC. Open question P3 applies to both Houses.
* The HoC Cabinet committee jurisdiction excludes Cabinet Office matters that fall to the Foreign Affairs and Defense, Financial Affairs and Economy and Industry committees. Rows that link jp_cao_econsec and jp_csti to jp_hc_cabinet should keep ai_extracted.
* `relationship` value `inquiry` (8 rows) is not used in the Australian or US crosswalks. The validator does not enumerate relationship values. Confirm it at merge, or map it to `statutory_oversight`.
* The 222nd Diet closes 2026-12-23. The baseline is only two days from the session's end, and committee chairs and rosters will change in the next session.

Additional corrections for existing records (e-Gov revision metadata read 2026-12-22):
* Electricity Business Act: current revision in force 2026-12-02, amended by Act No. 68 of 2026 (電気事業法の一部を改正する法律). The legislation batch should check this Act.
* DBJ Act: current revision in force 2026-08-12, amended by Act No. 64 of 2026 (Financial Instruments and Exchange Act and Payment Services Act amendment; consequential).
* JAEA Act, JICA Act and NRA Establishment Act: current revision in force 2026-12-18, amended by Act No. 98 of 2026 (consequential amendments for the Act on beneficial-ownership information).
* IPA Act: e-Gov's current revision (in force 2026-10-01) reflects Act No. 43 of 2025 (consequential amendments for the Act on preventing harm from unauthorised acts against important computers). Act No. 57 of 2026, promulgated 2026-07-17, is not yet shown as the current revision, so its parts may not yet be in force. Check enforcement dates before recording it as in force.

Verdict: the batch largely stands. No invented committees or chairs were found. One factual error was corrected (the offshore wind carry-over). Four rows were downgraded, the boilerplate wording was corrected, and the missing sources were added.
* Bill-page sources were also added to provenance.sources of the committee records that cite those bills (26 references). sources.csv now has 92 rows; every source is used and none is missing. All files parse (python -X utf8 -I); CSV headers match the Australian crosswalks.
