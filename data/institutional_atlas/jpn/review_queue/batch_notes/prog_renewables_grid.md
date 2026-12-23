# Batch prog_renewables_grid: notes (2026-12-21)

## What was done

Eleven program records were written to `programs.yml`: JPN-GI-PEROVSKITE, JPN-GX-RE-SUPPLY-CHAIN, JPN-FIT-FIP, JPN-OFFSHORE-WIND-ACT, JPN-GI-OFFSHORE-WIND, JPN-OCCTO-MASTER-PLAN, JPN-LTDA, JPN-TSO-REVENUE-CAP, JPN-GRID-STORAGE-SUBSIDY, JPN-PEROVSKITE-DEPLOYMENT and JPN-OFFSHORE-WIND-INDUSTRY-VISION. Each started from the IPS record. Every fact was checked again against a source.

Two accounts were written to `appropriations_accounts.yml`: JP-SA-ENERGY-SUPPLY-DEMAND and JP-FUND-GREEN-INNOVATION.

The crosswalk fragments are in `crosswalks/`. They use the Australian headers; `program_appropriations` has `amount_jpy` in place of `amount_aud`. The fragments are:

- program_instrument: 20 rows
- program_authority: 20 rows
- institution_program_role: 57 rows
- program_appropriations: 10 rows
- program_budget_account: 5 rows
- program_sector_node: 35 rows
- ips_mapping_review: 31 rows

`sources.csv` holds 53 rows. Every file was parsed with `python -X utf8 -I`, and every source_id used has a row in sources.csv. No source id repeats a URL, and none equals an institution, authority, program, committee or legislation id.

### Sources read this session (primary)

- **e-Gov Laws API.** These texts were read:
  - Current texts of the RE Special Measures Act (423AC0000000108), the Offshore RE Act (430AC0000000089), the Electricity Business Act (339AC0000000170), the NEDO Act and the Special Accounts Act.
  - Historical EBA versions as in force on 2020-07-01, 2020-10-01, 2021-04-01, 2022-04-01, 2022-11-01, 2023-04-01, 2023-06-07, 2024-04-01, 2025-06-06, 2026-07-24 and 2026-08-03.
  - The revision lists for the RE Act, the Offshore RE Act and the EBA.
- **House of Representatives bill-progress pages.** Bills 177-51, 197-5, 201-26, 211-26 and 217-46, the 217th-session bill list, and the session notices on the top page.
- **OCCTO.** The long-term policy page, the 2023 master-plan notice and PDFs, and the grid-plan pages. The Japan Sea route HVDC basic requirements (2024-04-03) and the deadline extension (2025-12-24). The LTDA about, summary, mechanism and schedule pages. The LTDA results PDFs and winner lists for the FY2023, FY2024 and FY2025 rounds.
- **NEDO Green Innovation Fund.** The overview page, and the offshore wind and next-generation solar project pages (overview, basic information, implementers).
- **MOF Climate Transition Bond allocation-project sheets** for FY2024, FY2025 and FY2026 (PDF). The project sheets extracted legibly. The summary tables extracted misaligned and were not used.
- **Mitsubishi Corporation withdrawal material (2025-09-04).** A company document posted on the MLIT site.

### Facts that bear on other batches

- **Diet baseline.** The 222nd Diet session (extraordinary) was convened on 2026-10-05, according to the shugiin.go.jp top page. The 221st session (special) was convened on 2026-02-18. The 219th session (extraordinary) ended on 2025-12-17. Recommended `congress` baseline: 222.
- **EBA amendment Act No. 68 of 2026** (電気事業法の一部を改正する法律). Promulgated 2026-07-24. It came into force in stages on 2026-07-24, 2026-08-03 and 2026-12-02, with a further stage on 2027-07-23. As in force on 2026-12-02 it adds:
  - OCCTO loans for certified backbone transmission plans (art. 27-3-2; art. 28-40(1)(ix));
  - OCCTO loans for certified large generation plans (art. 28-40(1)(x)).

  It also amends the RE Act from 2027-07-23. The content of that amendment was not read.
- **Offshore RE Act Act No. 59 of 2025.**
  - It went through the House of Councillors first: received 2025-03-07, Cabinet Committee, passed 2025-04-11. The HR Cabinet Committee followed, and the HR passed it on 2025-06-03. It was promulgated on 2025-06-11.
  - The main provisions came into force on 2026-04-01.
  - The Act's title is now 海洋再生可能エネルギー発電設備の整備に関する法律.
- **Revenue-cap approval (EBA art. 17-2).** It is absent from the EBA text in force on 2022-04-01 and present in the text in force on 2022-11-01. The intermediate versions dated 2022-05-20, 2022-06-17 and 2022-06-22 were not checked.

## Could not fetch

- meti.go.jp and enecho.meti.go.jp returned 403, including through WebFetch. Not read:
  - the METI R&D plans for the GI projects;
  - the GX supply-chain public-offering guidelines and adoption lists;
  - the Next-Generation Solar Cell Strategy (2024);
  - the offshore wind industry visions;
  - the FIT/FIP tariff notices and auction results;
  - the revenue-cap guideline;
  - the METI LTDA design documents.
- sii.or.jp returned 403, so the grid-storage adoption lists were not read. Award details for that program rely on the NEIS ledger.
- emsc.meti.go.jp (EGC) did not respond.
- The MOF budget books (予算書) were not read. Two things follow:
  - Placing the GX items in the Energy Supply and Demand Account is an inference.
  - The FY2024 amounts are budget-proposal (予算案) figures. They were recorded as appropriated (ai_extracted) on the assumption that the budget was enacted unchanged.
- WebSearch was used three times: the GX supply-chain budget, the Mitsubishi withdrawal, and the perovskite strategy target. Results were used only as leads.

## Open questions

### P1

1. **Committee ids.** The authorizer rows use proposed committee ids that are not on the master list:
   - jp_hr_economy_trade_industry and jp_hc_economy_trade_industry (経済産業委員会);
   - jp_hr_land_infrastructure_transport and jp_hc_land_infrastructure_transport (国土交通委員会);
   - jp_hr_cabinet and jp_hc_cabinet (内閣委員会).

   The committee batch should confirm or rename them.
2. **Budget legislation ids.** program_appropriations uses these proposed legislation ids: jp-initial-budget-fy2024-2024, jp-initial-budget-fy2025-2025, jp-supplementary-budget-fy2025-2025 and jp-initial-budget-fy2026-2026. Two open points:
   - The enactment dates were not checked, including the FY2025 supplementary budget and the FY2026 initial budget after the early-2026 special session.
   - On the supplementary-budget rows, effective_date 2025-12-17 is the day the 219th session ended, not the enactment date.
3. **Green Innovation Fund appropriations.** The budget behind the fund's creation (2 trillion yen, March 2021) is not confirmed. It is generally reported as the FY2020 third supplementary budget. Also unconfirmed is whether each top-up (FY2022 second supplementary, 300 bn yen; FY2023 initial, 456.4 bn yen) went through the general account or the energy special account. These belong with the batch that holds JP-FUND-GREEN-INNOVATION, probably the JPN-GI-HYDROGEN benchmark batch. Merge the two accounts on account_id.
4. **Grid storage before FY2024.** The appropriation amounts for the FY2021 supplementary, FY2022 supplementary and FY2023 lines were not found. The FY2021 supplementary budget is dated 2021-12-20 from general knowledge, not checked.

### P2

5. **LTDA legal basis.** OCCTO cites only its business rules (arts 32-18 and 32-23-2). The link to EBA art. 28-40(1)(v) is an agent reading.
6. **GI Fund legal basis.** NEDO Act art. 16-3, the specified public-offering R&D fund, is an agent reading. NEDO pages do not cite it.
7. **Perovskite deployment.** Not verified: the strategy date (2024-11-26 in IPS), the 20 GW by 2040 target, the "dedicated FIT/FIP category" and installation on public buildings.
8. **Offshore Wind Industry Vision.** Not verified: the day of the first vision (2020-12-15) and the council name. Also unverified is the IPS statement that the vision is reflected in tender supply-chain criteria. The Offshore Act requires evaluation criteria (art. 16(2)(xv)), but their content was not read.
9. **TSO revenue cap.** Not verified: the first regulatory period (FY2023-FY2027) and EGC's review role.
10. **LTDA coal units.** The FY2023 retrofit units (Hekinan 4-5, Kobe 1-2, Tomato-Atsuma) and the FY2024 Saijo 1 retrofit were identified as coal-fired from their unit names. The winner lists do not state the fuel.

### P3

11. **Ledger cell choices.** In the NEIS ledger, the GX supply-chain fuel-cell awards are filed under Green Hydrogen|Components and the electrolyser stacks under Green Hydrogen|Assembly. These rows follow the ledger.
12. **Offshore Act Round 1.** The Choshi withdrawal and any re-tendering after Mitsubishi's 2025-08-27 withdrawal were not checked against METI or MLIT decisions.
13. **Tokyo grid-storage subsidy.** The Tokyo Metropolitan Government subsidy cited in the IPS record is prefectural and was not checked. It could be recorded as a separate prefectural-level program.

## Ids referenced but not created here

- **Committees:** jp_hr_budget, jp_hc_budget, plus the six proposed committee ids listed under P1.
- **Legislation:** jp-initial-budget-fy2024-2024, jp-initial-budget-fy2025-2025, jp-supplementary-budget-fy2025-2025, jp-initial-budget-fy2026-2026.
- **Institutions:** jp_meti, jp_meti_anre, jp_mlit, jp_moe, jp_nedo, jp_occto, jp_egc.
- **Authorities:** jp_nedo_act_2002, jp_gx_promotion_act_2023, jp_special_accounts_act, jp_re_special_measures_act_2011, jp_electricity_business_act_1964, jp_gx_power_supply_act_2023, jp_offshore_wind_act_2018.

All of these are master ids or proposed ids for other batches.

## Corrections for existing records

These are IPS corrections, suggested for `data/reference/industrial_policy/jpn/records.yml`.

- **JPN-GI-PEROVSKITE.** financial_value_usd (1.19bn) and the ledger row JPN-122 (105.1 bn yen) equal the project budget ceiling (予算上限), not awards. The ceiling now covers tandem cells too.
- **JPN-GI-OFFSHORE-WIND.**
  - The ledger row JPN-121 (210.97 bn yen) is the project ceiling, and the ledger files all of it under Wind|Deployment. The NEDO implementer list shows component R&D (bearings, towers, floating foundations).
  - The first adoption was on 2022-01-21. The IPS announcement_date is 2021-12-01.
- **JPN-GX-RE-SUPPLY-CHAIN.**
  - From FY2025, HVDC cables are an eligible field. The ledger records an Electric Grid|Components award (Furukawa, JPN-103).
  - The FY2024 line was 548億円 with 4,212億円 of treasury liabilities.
  - The outcome target changed to 65% or more domestic procurement by 2040 (second vision, August 2025).
- **JPN-OFFSHORE-WIND-ACT.**
  - The Act was retitled by Act No. 59 of 2025. The EEZ provisions came into force on 2026-04-01.
  - The 30-year maximum applies to both the occupation permit and the plan certification (arts 13(4), 16(3)).
- **JPN-OFFSHORE-WIND-INDUSTRY-VISION.** A second vision (August 2025) sets 65% or more domestic procurement by 2040. The record mentions only the 2020 vision and its 60% target.
- **JPN-LTDA.**
  - Coal|Deployment is direct observed use (ammonia co-firing retrofits), not indirect.
  - No geothermal unit was awarded in FY2023-FY2025.
  - From the FY2024 round, existing-nuclear safety investment is a separate category.
  - The first auction opened in January 2024. The IPS implementation date is 2023-04-01.
- **JPN-GRID-STORAGE-SUBSIDY.**
  - The program also funds water electrolysers used as power storage.
  - The budget lines run from the FY2021 supplementary budget, not only FY2025.
  - The Tokyo subsidy is a separate prefectural measure.
- **JPN-TSO-REVENUE-CAP.** The Electric Grid Assembly and Components mappings are demand effects, not program coverage.
- **JPN-OCCTO-MASTER-PLAN.**
  - The master plan's own estimate is "about 7 trillion yen" (6.0-7.0 trillion yen in the base scenario tables).
  - The statutory instrument is the wide-area grid development plan (EBA art. 28-48; art. 28-47 before 2024). The IPS cites "Art. 28-47" for the plan filed with METI. METI certification of developers' plans came in 2024 (art. 28-49).

## Verification

Adversarial verifier pass, 2026-12-22. Primary sources re-fetched this session. Verdict: **pass with corrections**. No invented records or rows were found and nothing was deleted. Every program_appropriations row is an enacted budget line.

### Re-fetched and confirmed (about 30 claims)

- **MOF Climate Transition Bond sheets FY2024, FY2025 and FY2026 (PDF).**
  - GX supply chain: 548億円 (FY2024, 総額4,212億円), 610億円 (FY2025, 総額1,460億円), 55億円 (FY2025 supplementary, 総額845億円) and 497億円 (FY2026).
  - Grid storage: 85億円 (総額400億円), 150億円, 80億円 (総額616億円) and 350億円.
  - Perovskite deployment: 5,020百万円 (FY2025, new; MOE in cooperation with METI) and 7,000百万円 (FY2026; METI-MLIT joint project).
  - Second offshore wind vision (August 2025): 65% or more by 2040.
  - Responsible divisions as recorded.
- **MOF budget pages.** Enactment dates:

  | Budget | Session | Enacted | Passed as proposed? |
  | --- | --- | --- | --- |
  | FY2024 initial | 213th | 2024-03-28 | yes |
  | FY2025 initial | 217th | 2025-03-31 | no: amended in both Houses |
  | FY2025 supplementary | 219th | 2025-12-16 | yes |
  | FY2026 provisional | | 2026-03-30 | |
  | FY2026 initial | 221st | 2026-04-07 | yes |
  | FY2026 supplementary | 221st | 2026-06-05 | |
  | FY2022 second supplementary (GI Fund top-up) | | 2022-12-02 | |

- **e-Gov revision lists.**
  - RE Act: Act No. 59 of 2016 in force 2017-04-01; Act No. 49 of 2020 in force 2022-04-01, with the title change; Act No. 44 of 2023 in force 2023-06-07 and 2024-04-01. Current text 2026-12-18 (Act No. 98 of 2026); further stages 2027-07-23 (Act No. 68 of 2026) and 2028-06-17 (Act No. 98 of 2026).
  - Offshore Act: in force 2019-04-01; Act No. 59 of 2025, promulgated 2025-06-11, with the main stage and retitling on 2026-04-01.
  - EBA: Act No. 68 of 2026, promulgated 2026-07-24, in force in stages 2026-07-24, 2026-08-03 and 2026-12-02, with a further stage on 2027-07-23. The 2022-11-01 version is an Act No. 49 of 2020 stage.
- **e-Gov texts.**
  - EBA arts 17-2, 28-40(1)(v), (v-2) to (v-4), (ix), (x), (xi) and (xii); 28-40(2)(ii); 28-48.
  - Offshore Act arts 1, 13(4) (30 years) and 13(6), 19, 31, 32 and 37.
  - NEDO Act art. 16-3 (specified public-offering R&D fund).
  - Special Accounts Act arts 85, 88 and 92-3.
- **House of Representatives bill pages.** For each bill the referral committees, the passage dates in both Houses and the promulgation date and Act number all match:
  - 177-51: Economy, Trade and Industry in both Houses; amended in the HR; Act No. 108, 2011-08-30.
  - 197-5: Land, Infrastructure, Transport and Tourism in both Houses; Act No. 89, 2018-12-07.
  - 201-26: Economy, Trade and Industry; Act No. 49, 2020-06-12.
  - 211-26: Economy, Trade and Industry; amended in the HR; Act No. 44, 2023-06-07.
  - 217-46: HC Cabinet Committee first (passed 2025-04-11), then the HR Cabinet Committee (passed 2025-06-03); Act No. 59, 2025-06-11.
- **Diet baseline.** The shugiin.go.jp top page confirms the 222nd session (extraordinary), convened 2026-10-05 and extended to 2026-12-23. It is in progress on the as_of date, so congress = 222.
- **NEDO Green Innovation Fund pages.**
  - Fund: 2 trillion yen in March 2021, plus 3,000億円 (FY2022 second supplementary) and 4,564億円 (FY2023 initial), for a total of 2兆7,564億円 (May 2026).
  - Project ceilings: 1,051億円 (solar) and 2,109.7億円 (offshore wind).
  - Adoption and plan-revision dates as recorded.
- **OCCTO.**
  - LTDA: start "2023年度より開始"; first auction from January 2024.
  - LTDA FY2023 round: 976.6万kW awarded of 1,356.2万kW bid; decarbonised 401.0万kW (2,336億円/yr); LNG 575.6万kW (1,766億円/yr).
  - LTDA FY2024 round: 634.5万kW awarded; 503.0万kW (3,464億円/yr); nuclear safety 315.3万kW; storage 96.1万kW; ammonia 9.5万kW; LNG 131.5万kW (456億円/yr).
  - LTDA FY2025 round: 729.9万kW awarded; 426.1万kW (4,748億円/yr); LNG 303.8万kW (1,444億円/yr); per-type figures as recorded.
  - Master plan of 2023-03-29 made under business rules arts 48-49; "7兆円規模" on p. 53.
  - Japan Sea HVDC: 1.5-1.8兆円 (p. 8); deadline extension 2025-12-24.
- **Mitsubishi material.** The withdrawal was notified to METI and MLIT on 2025-08-27 (p. 2).
- **NEIS ledger.** Grid-storage sums recomputed and matching: FY2021 supplementary, 12 battery awards, 12,255,634,668 yen; FY2025, 37 awards, 36,316,962,018 yen. Also matching: JPN-121 (210.97 bn, Wind|Deployment), JPN-122 (105.1 bn, Solar|Components) and JPN-103 (Electric Grid|Components, 30.66 bn).
- **Checks.**
  - All 11 program ids exist in the IPS records.
  - All vocab values, geographies, instrument ids, sector ids, snapshot dates and source references validate.
  - Crosswalk headers equal the Australian headers, with amount_jpy in place of amount_aud.

### Corrections made in place

1. **program_appropriations, FY2024 rows** (GX supply chain 54.8 bn; grid storage 8.5 bn). These were ai_extracted 予算案 figures and are now source_checked:
   - The FY2025 MOF sheet gives the same figures in brackets as the FY2024 initial-budget amounts (令和６年度当初予算額).
   - MOF records the FY2024 budget as enacted unchanged on 2024-03-28.
   - Source changed to jp_mof_ctb_uop_fy2025.
2. **program_appropriations, FY2025 supplementary rows.** effective_date changed from 2025-12-17 (end of session) to 2025-12-16 (enactment).
3. **program_appropriations, FY2026 rows.** effective_date changed from 2026-04-01 to 2026-04-07 (enactment). A provisional budget was enacted on 2026-03-30.
4. **program_appropriations, FY2025 rows.** Limitations now say that the FY2025 budget was amended by the Diet. The amounts are confirmed by the FY2026 sheet's prior-year column.
5. **JPN-GX-RE-SUPPLY-CHAIN, JPN-GRID-STORAGE-SUBSIDY and JPN-PEROVSKITE-DEPLOYMENT.**
   - status_note, history and provenance now carry the enactment dates.
   - FY2026 history entries are dated 2026-04-07.
   - MOF budget pages added as sources.
6. **JPN-FIT-FIP.** Act No. 98 of 2026 was missing. It was promulgated 2026-12-18 and is in force from 2026-12-18 and 2028-06-17; the 2026-12-18 stage is the current text. It is now added. The snapshot note is corrected: the 2026-12-18 amendment is Act No. 98, not Act No. 68.
7. **JPN-TSO-REVENUE-CAP.** effective_date changed from 2023-04-01 to 2022-11-01. The 2023-04-01 date (start of the first regulatory period) came from IPS and was unverified, but the record is source_checked. It remains in history and status_note as unverified. The intermediate-version question is resolved from the revision list.
8. **JPN-OCCTO-MASTER-PLAN** (financial_exposure, and program_authority row jp_special_accounts_act).
   - The State subsidy to OCCTO under EBA art. 28-56-2 falls under art. 85(5)(i)(ニ).
   - It is paid from the Electric Power Development Promotion Account (電源開発促進勘定, art. 88(2)(ii)(ホ)), not from the Energy Supply and Demand Account.
9. **sources.csv.** Three rows added: jp_mof_budget_fy2024_page, jp_mof_budget_fy2025_page and jp_mof_budget_fy2026_page.

### Not refuted but still open (unchanged)

- **Account placement.** Placing the GX items in JP-SA-ENERGY-SUPPLY-DEMAND is plausible: Special Accounts Act art. 92-3 puts GX bond issuance on that account. The budget books were not read, so it stays ai_extracted.
- **Legal-basis readings.** The LTDA (EBA art. 28-40(1)(v)) and the GI Fund (NEDO Act art. 16-3) readings fit the texts but are not cited by the agencies. They stay ai_extracted.
- **FY2021 supplementary enactment date** (2021-12-20; grid-storage effective_date) is still unverified. The archived MOF FY2021 page could not be fetched.
- **FY2026 supplementary budget** (enacted 2026-06-05). Whether it carries GX supply-chain, grid-storage or perovskite lines was not checked (P2).
- **Committee ids.** The six committee ids proposed by the researcher are confirmed by the bill pages as the referral committees. The committee batch must still mint them:
  - jp_hr_economy_trade_industry and jp_hc_economy_trade_industry;
  - jp_hr_land_infrastructure_transport and jp_hc_land_infrastructure_transport;
  - jp_hr_cabinet and jp_hc_cabinet.
- **Budget legislation ids** for the legislation batch. Each congress below is the session that enacted the budget:

  | Id | Congress | Enacted |
  | --- | --- | --- |
  | jp-initial-budget-fy2024-2024 | 213 | 2024-03-28 |
  | jp-initial-budget-fy2025-2025 | 217 | 2025-03-31, amended |
  | jp-supplementary-budget-fy2025-2025 | 219 | 2025-12-16 |
  | jp-initial-budget-fy2026-2026 | 221 | 2026-04-07 |

- **Act No. 68 of 2026.** The Japanese title given in the researcher notes (電気事業法の一部を改正する法律) was not verified. The e-Gov laws search did not return the amending Act.
