# Batch prog_minerals_batteries_ev: notes (2026-12-21)

## What was done

Twelve program records (`programs.yml`) with the crosswalk fragments in `crosswalks/` (program_instrument 17,
program_authority 18, institution_program_role 68, program_budget_account 4, program_appropriations 5,
program_sector_node 55, ips_mapping_review 34) and `sources.csv` (only sources the batch uses). Programs:
JPN-ECONSEC-BATTERY, JPN-BATTERY-PRODUCTION-BASE-FY2021, JPN-ECONSEC-MINERALS, JPN-JOGMEC-MINERALS,
JPN-RARE-METAL-STOCKPILE, JPN-ADCVD-EMD, JPN-GI-AUTO, JPN-STRATEGIC-PRODUCTION-TAX, JPN-CEV-SUBSIDY, JPN-EV-CHARGING,
JPN-ECO-CAR-TAX, JPN-BATTERY-COLLECTION.

Primary sources read this session:

- e-Gov Laws API v2 (current texts): ESPA (Act No. 43 of 2022) and its Cabinet Order (No. 394 of 2022); JOGMEC Act;
  NEDO Act; STMA (arts 42-12-6, 90-12); ICE Act (arts 2(14), 21-20, 21-22, 21-35); Local Tax Act (supplementary
  provisions of Act No. 2 of 2026); Resources Act and its Cabinet Order; Cabinet Order No. 196 of 2008 (EMD
  anti-dumping duty).
- Shugiin bill progress pages (Shift_JIS decoded): 201-26, 208-37 (ESPA), 208-43, 213-1, 213-23, 217-28; Shugiin home
  page (current session).
- MOF council material on the EMD extension (2024-01-29); Cabinet Office supply-chain page and certification results
  (2026-12-04); NEDO ESPA fund overview PDF (end March 2026) and fund page; JOGMEC critical-minerals grant page and rare
  metal stockpile page; NEDO Green Innovation Fund pages; NRI first-round adoption list (FY2021 battery subsidy); NeV
  (Next Generation Vehicle Promotion Center) pages and the FY2025 supplementary CEV amount table for 2026-01-01 to
  2026-03-31 registrations.

Baseline Diet session for any committee row in this batch: 222nd session (extraordinary, convened 2026-10-05, closing
2026-12-23 after extension; Shugiin home page read 2026-12-21). No committee record carries a `congress` field in this
batch.

## Could not fetch

- meti.go.jp (incl. kansai.meti.go.jp) returned HTTP 403: battery, magnet and minerals ESPA pages (certified plan
  lists, policies for stable supply), CEV and charging budget pages, FY2021 and FY2022 budget PR documents. Facts
  that rest on them are `ai_extracted` with the URL recorded as "not fetched (search summary)".
- MOF supplementary-budget item tables (FY2021, FY2022 2nd, FY2024, FY2025) were not located; no budget line in this
  batch is confirmed on an MOF document.
- The NeV upper-limit table for 2025-12-16 to 2025-12-31 registrations could not be extracted (the IPS "JPY 900,000
  before January 2026" is unconfirmed).
- JOGMEC investment releases and accounts, NEDO GI implementer pages, and FILP plan tables for JOGMEC were not read.

## Open questions

P1
- ESPA budget lines: battery 3,316億円 (FY2022 2nd supplementary) is from a search summary only; the critical-minerals
  (JOGMEC fund) budget by year and the whole-fund line structure (general account item, account id) need MOF budget
  documents. The NEDO overview gives cumulative allocations (batteries 1兆52億円, magnets 464億円); the Cabinet Office
  gives 2兆5,643億円 for all 16 materials. These are recorded as cumulative `funding` rows, never as appropriations.
- Certified plan counts differ by date: storage batteries 44 (Cabinet Office, 2026-12-04) vs 42 (NEDO, end March 2026).
- JPN-STRATEGIC-PRODUCTION-TAX: no certified plans or claims found; commencement date of Act No. 45 of 2024 (set by
  Cabinet Order, within three months of 2024-06-07) not read; `valid_from` uses promulgation.
- CEV subsidy FY2024 vs FY2025 supplementary 1,100億円: a METI document cites 1,100億円 for both; both rows kept
  (`ai_extracted`) until a budget document is read.

P2
- Legal basis of the Green Innovation Fund at NEDO (taken as NEDO Act art. 16-3, specified public-offering R&D fund);
  not stated on the pages read.
- Competent minister and METI division for critical minerals (the Cabinet Office table, as rendered by the fetch tool,
  places 鉱物課 in the Manufacturing Industries Bureau).
- Budget-funded subsidies (FY2021 battery, CEV, charging) have no program Act; `program_authority` links them to a
  general subsidy-procedure law id `jp_subsidies_act_1955` (not in the master list; proposed).
- Which amending Act set the 2026-05-01 to 2028-04-30 weight-tax period (likely the FY2026 tax amendment) and the
  216th-220th session referral of Act No. 2 of 2026 (local tax).

P3
- Rare-metal stockpile: metals held, day targets, start year, funding route.
- When JOGMEC's power to invest in smelting in Japan (not only overseas) was added (Act No. 49 of 2020 or Act No. 46
  of 2022); JOGMEC establishment date.
- Original country coverage of the 2008 EMD duty (current Order covers China only).

## Corrections for existing records

NEIS Japan subsidy ledger (`data/processed/jpn_subsidies/jpn_subsidy_records.csv`):
- The 23 FY2021-supplementary battery rows (JPN-047 to JPN-068, program 令和3年度補正 蓄電池) carry policy_id
  JPN-ECONSEC-BATTERY; they belong to JPN-BATTERY-PRODUCTION-BASE-FY2021 (which has no ledger rows).
- JOGMEC equity and guarantee rows JPN-227, JPN-228, JPN-230 to JPN-235 carry policy_id JPN-ECONSEC-MINERALS; they
  are JOGMEC Act art. 11 instruments (JPN-JOGMEC-MINERALS), not ESPA grants. JBIC loan JPN-308 (Rincon lithium) also
  carries JPN-ECONSEC-MINERALS.
- JBIC copper and lithium loans JPN-257 to JPN-301 carry policy_id JPN-JOGMEC-MINERALS; they are JBIC instruments
  (JPN-JBIC-NEXI-ENERGY-EXPORTS or a JBIC minerals program), so the IPS Electric Grid|Extraction cell for
  JPN-JOGMEC-MINERALS is unsupported by JOGMEC evidence.
- JPN-070 (Goongarrie Hub) is exploration (JOGMEC page): Batteries|Extraction rather than Refining.
- JPN-069 (Mitsubishi Materials black-mass pilot): JOGMEC page gives ~¥1.2bn, ledger ¥1.1bn (conflict kept).
- The JOGMEC page lists Japan Nuclear Fuel's ~¥10bn enrichment grant (FY2024) as an ESPA critical-minerals grant; the
  ledger files it under JPN-NUCLEAR-FUEL. Both program links are kept in the Atlas.

IPS records (`data/reference/industrial_policy/jpn/records.yml`):
- JPN-STRATEGIC-PRODUCTION-TAX: the current STMA article is 42-12-6 (not 42-12-7); per-vehicle amounts are ¥400,000
  for vehicles without an internal combustion engine (excluding light vehicles) and ¥200,000 for other qualifying
  vehicles (incl. light EVs and PHEVs); carryforward is four years; certification window ends 2027-03-31.
- JPN-ECO-CAR-TAX: the environmental performance levies (local taxes) were abolished from 2026-04-01 (Act No. 2 of
  2026); weight-tax exemption for BEVs runs 2026-05-01 to 2028-04-30. Owner should include MIC for the local-tax part
  before 2026-04.
- JPN-ADCVD-EMD: duty extended to 2029-02-25 by Cabinet Order No. 39 of 2024; rates 46.5% / 34.3%.
- JPN-GI-AUTO: project ceilings are ¥151.8bn (batteries and motors) and ¥114.81bn (smart mobility); the batteries
  project also targets recycling (Batteries|Recovery) and materials (Batteries|Components), and smart mobility targets
  EV deployment.
- JPN-ECONSEC-BATTERY: EV|Components reclassified as indirect (no EV component award found).
- JPN-ECONSEC-MINERALS: uranium (Nuclear|Refining) and tungsten awards are also part of the program; the program
  covers permanent magnets (NEDO fund) as well as minerals (JOGMEC fund).
- JPN-CEV-SUBSIDY: confirmed maxima for Jan-Mar 2026 registrations: EV ¥1.3m, PHEV ¥0.85m, FCV ¥2.55m.
- JPN-BATTERY-COLLECTION: the 2025 amendment (Act No. 52 of 2025, in force 2026-04-01) is the GX Promotion Act and
  Resources Act amendment; its recycled-resource duty covers plastics only (Cabinet Order art. 4). Battery provisions
  are now arts 53-55 of the Act.

## Verification

Adversarial verification, 2026-12-22 (verifier). Primary sources re-fetched directly (not through a summarising tool):
e-Gov API v2 texts and revision lists for the ESPA, its Cabinet Order No. 394 of 2022, the JOGMEC Act, the NEDO Act, the
STMA (current text and the text in force 2026-04-01), the ICE Act, the Local Tax Act, the Resources Act and its Cabinet
Order, and Cabinet Order No. 196 of 2008; Shugiin bill progress pages 201-26, 208-37, 208-43, 213-1, 213-23 and 217-28
(referral committees, vote dates, promulgation dates and law numbers); the Shugiin home page (222nd extraordinary session
convened 2026-10-05, extended 11 days from 12-13); Cabinet Office results PDF (172 plans; batteries 44, magnets 6,
minerals 12; 2兆5,643億円; as of 2026-12-04) and supply-chain page; NEDO ESPA fund overview PDF; JOGMEC critical-minerals
grant page (11 decisions, names, approximate amounts, 1/2 rate); MOF EMD council material (2024-01-29); NEDO GI pages
(1,518億円; 1,148.1億円; fund 2兆7,564億円 as of May 2026); NRI first-round adoption list; NeV FY2025 supplementary CEV
table (maxima EV 1,300, PHEV 850, FCV 2,550, ultra-compact 350 thousand yen). About 40 claims checked; the large majority
were confirmed as written (ESPA arts 7, 9, 13, 31(3), 34, 42-43 and Appended Table items 2-3; Cabinet Order art. 1 items 3,
7, 10 and the 36 minerals; NEDO Act arts 16-3, 16-6(1)-(3); JOGMEC Act arts 3, 11(1)(i), (iii), (xiii), 11(5)-(6),
19-2; STMA art. 42-12-6(3), (6) amounts, caps and step-down; art. 90-12 period; ICE Act art. 2(14); Local Tax Act suppl.
provisions of Act No. 2 of 2026 arts 1, 10(2), 15(2), 22; Resources Act arts 53-57 and Act No. 52 of 2025 commencement
2026-04-01; Cabinet Order art. 4 (plastics); EMD order arts 1-3 and Cabinet Order No. 39 of 2024 dates).

Corrections made in place:
- JPN-STRATEGIC-PRODUCTION-TAX: effective_date / valid_from changed from 2024-06-07 (promulgation) to 2024-09-02, the
  main commencement of Act No. 45 of 2024 per the e-Gov ICE Act revision list (the credit's certification window starts
  at commencement). Same change in program_authority, program_instrument, program_sector_node and the three institution
  role rows. History row added. The 2024-01-01 snapshot note was wrong (it said the measure was "in the FY2024 tax reform
  bill (submitted 2024-02-02)"; on 2024-01-01 no bill had been submitted); rewritten as a proposal only.
- JPN-ECONSEC-BATTERY and JPN-ECONSEC-MINERALS funding: NEDO's per-material 予算額 (batteries 1兆52億円, magnets 464億円)
  were recorded as fiscal_measure `appropriated` with no fiscal year, while the same table's total (2兆1,700億円) was
  recorded as `budget_estimate` for "FY2022-FY2030". The per-material figures sum to the total, all as of end March 2026,
  and none is tied to a budget line or year: all three are now `budget_estimate`, period "cumulative to 2026-03-31". NEDO
  execution figures (201/1,488/1,469億円, 2023-2025, all materials) noted for context. Act No. 38 of 2026 (ESPA and JBIC
  Act amendment, promulgated 2026-06-17) added to both programs' history (it was missing).
- JPN-BATTERY-COLLECTION: the 2-million-unit threshold (Cabinet Order art. 30, Appended Table 6) was read as defining who
  is a designated recycling business; it actually sets which businesses can receive recommendations, publication and
  orders under Act art. 59. Designated recycling businesses are all businesses making, processing, repairing or selling
  the products (art. 53(1)). Objective and eligibility rewritten. The Ministry of the Environment role cited "art. 56 area"
  (art. 56 is the JFTC clause; waste-law special provisions are art. 57); now cites art. 65(1)(vi), which makes the
  Minister of the Environment a competent minister for the designated recycling product regime, and is source_checked.
- JPN-ADCVD-EMD: P3 resolved in part. The transitional provisions of Cabinet Orders No. 52 of 2014 and No. 32 of 2019
  refer to refunds of duty on goods of Australian origin and of Spanish or South African origin, showing those origins
  were covered before the 2014 and 2019 amendments. History and limitations updated.
- JPN-ECO-CAR-TAX: the e-Gov STMA revision history attributes the 2026-05-01 to 2028-04-30 period to Act No. 12 of 2026
  (所得税法等の一部を改正する法律, promulgated 2026-03-31); the text in force 2026-04-01 gave 2023-05-01 to 2026-04-30.
  2024-01-01 snapshot now rests on that text (new source jp_stma_text_20260401) instead of the IPS record.
- JPN-JOGMEC-MINERALS: commencement dates of Act No. 49 of 2020 (2022-04-01) and Act No. 46 of 2022 (2023-04-01) added;
  the 2021 snapshot no longer asserts that the 2019 Olaroz guarantee was outstanding.
- JPN-ECONSEC-MINERALS: tungsten hydrometallurgy grantee named (日本新金属株式会社, from the JOGMEC page). jp_meti_mib role
  confirmed directly on the Cabinet Office page (鉱物課 and 金属課 in the Manufacturing Industries Bureau): P2 resolved.
- JPN-GI-AUTO: 2026-10-28 revision of the batteries and motors R&D and social implementation plan added to history.

Rows deleted (relationships inferred without evidence):
- institution_program_role: jp_hr_finance / JPN-ADCVD-EMD (authorizer; the duty is set by Cabinet Order, no Customs
  Tariff Act bill referral was read); jp_hr_finance and jp_hc_finance / JPN-ECO-CAR-TAX (authorizer; sourced to the FY2024
  tax bill, which is not the Act that set the current weight-tax period; the referral of Act No. 12 of 2026 was not read).

Left as is, with residual concerns:
- All five program_appropriations rows remain ai_extracted (METI search summaries or the IPS record); none has been
  checked against an MOF budget document. The FY2024 and FY2025 CEV rows at 1,100億円 each may be one figure attributed
  to two years. They are enacted-budget-type lines (supplementary budgets), so they stay in program_appropriations.
- jp_subsidies_act_1955 and jp_local_tax_act are not in the master authority list (flagged by the researcher).
- GI-AUTO project ceilings are recorded as fiscal_measure `authorized` (METI-set project ceilings, not statutory); the
  legal basis of the GI Fund (NEDO Act art. 16-3) is still not stated on any page read.
- NEDO's overview gives its legal basis for the ESPA fund business as NEDO Act art. 15 item 15 (not added to the crosswalk).
- Rare-metal stockpile facts (metals, days, start year) remain unverified; JOGMEC page not re-fetched.
