# Batch intl: international arrangements (Japanese Atlas)

Staged 2026-12-21/22. Files: `international_arrangements.yml` (40 arrangements), `arrangement_institution.csv` (91 rows,
Australian header), `sources.csv` (32 sources). All files parse (python -X utf8 -I; checks in the batch log below).

## What was done

* **New Japanese arrangements (14):** JPN-ARR-JCM, JPN-ARR-AZEC, JPN-ARR-EU-GREEN-ALLIANCE, JPN-ARR-GBR-HIROSHIMA-ACCORD,
  JPN-ARR-CAN-BATTERY-MOC, JPN-ARR-IND-CRITMIN, JPN-ARR-IND-CLEAN-ENERGY, JPN-ARR-IND-ECONSEC, JPN-ARR-CHL-MINING,
  JPN-ARR-CHL-JBIC-CODELCO, JPN-ARR-CHL-JOGMEC-CODELCO, JPN-ARR-PER-JOGMEC-MINEM, JPN-ARR-JOGMEC-SOUTHERN-AFRICA-2023,
  JPN-ARR-G7-CM-FIVE-POINT. Japan-India records carry `bilateral_mechanism_id` JPIN-M2/M3/M4 from the partnership
  evidence tables.
* **Reused US Atlas ids (19):** USJ-SII, USJ-TRADE, USJ-CMF, USJ-CMA, USJ-CMAP, USJ-DFCJBIC, USJ-EPC, JPKR-M6,
  IA-IPEF-SUPPLY-CHAIN, IA-SEMI-EXPORT-CONTROLS-NLD-JPN, CCRM-M1, CCRM-M2, CCRM-M3, CCRM-M4, CSOL-M1, QUAD-M3, QUAD-M6,
  QUAD-M7, USAU-M7. (CSOL-M2, the US Section 232 polysilicon proclamation, was left out: it is a unilateral US measure in
  which no Japanese institution has a recorded role.)
* **Reused Australian Atlas ids (7):** AUS-ARR-JPN-STRATFIN-MOC, AUS-ARR-TRI-INFRA, AUS-ARR-JPN-CRITMIN,
  AUS-ARR-JPN-DECARB-TECH, AUS-ARR-JPN-ECONSEC, AUS-ARR-JPN-EPA, AUS-ARR-SCMA.
* Reused records are written from the Japanese side (`institution_ids` = Japanese institutions). Where no Japanese source
  was fetched, the record cites the US or Australian Atlas registry (`jp_us_atlas_arrangements`, `jp_aus_atlas_arrangements`)
  and stays `ai_extracted`; Japanese institutional roles there are mostly inferences and are labelled as such row by row.
* `source_checked` records: JCM (MOE page + e-Gov Act text), Hiroshima Accord (GOV.UK), Canada battery MOC (Global Affairs
  Canada text), the three Japan-India records (PMIndia), Chile METI MoC (InvestChile), JBIC-CODELCO, JOGMEC-CODELCO, JOGMEC-Peru,
  JOGMEC-Southern Africa, USJ-SII (JBIC documents), USJ-DFCJBIC (JBIC release), QUAD-M3 (NEXI release),
  AUS-ARR-JPN-STRATFIN-MOC (MOF PDF), AUS-ARR-TRI-INFRA (JBIC release).
* Money: only amounts stated in sources, in their own currency, inside descriptions. USD 550 billion (USJ-SII) is a ceiling
  commitment; JBIC-reported FY2025 supplementary "business scale" (7.15 trillion yen) and industrial investment capital
  (270 billion yen) and the FY2026 revised request figures are described, not entered as appropriations. The 100/200
  million t-CO2 JCM figures are Cabinet-plan targets.

## Could not fetch

* mofa.go.jp (403 to curl and WebFetch): AZEC 2023 leaders' statement, Japan-EU Green Alliance document and work plan,
  Japanese texts of US-Japan instruments, G7 Hiroshima Leaders' Communique.
* meti.go.jp (403): AZEC page, METI releases on the India (0829_004) and Chile (0614_001) MoCs.
* kantei.go.jp page for the 1st AZEC Leaders Meeting (404).
* cas.go.jp `tariff_measures/houmon/pdf/initiative.pdf` and the MOF FILP council document zaito20251016_02.pdf downloaded but
  their text could not be extracted (CID fonts); the 50:50 then 90:10 revenue split of the US-Japan initiative is therefore
  recorded only as a search lead.
* consilium.europa.eu (403); EEAS and GOV.UK guessed URLs (404).
* No official Japan-Argentina critical minerals instrument was found (JOGMEC English release index 2022-2026 and one search);
  no record created.

## Open questions

* **P1** USJ-SII: was the FY2025 supplementary budget line (FILP industrial investment capital of 270 billion yen to JBIC)
  enacted as JBIC reports, and under which account? This belongs in program_appropriations (finance batch) once checked
  against the MOF supplementary budget documents. What is the legal basis of the OESA Account and the Japan Strategic
  Investment Facility (JBIC Act amendment or Cabinet Order; JBIC cites "related Cabinet Order amendments")?
* ~~P1 USJ-DFCJBIC signature date~~: resolved in verification (11 Apr 2024 is the DFC release date; DFC states no signing
  date; JBIC states 10 Apr 2024).
* **P2** JCM: date and partner of the first bilateral JCM document (reported Mongolia, Jan 2013) and the current list of 32
  partners; add an institution id for the JCM Agency (designated implementing body under art. 57-4, operated by the Global
  Environment Centre Foundation) and jp_maff (MAFF is a JCM implementing ministry) if the institution batches agree.
* **P2** AZEC: first Ministerial Meeting (Mar 2023) and first Leaders Meeting (18 Dec 2023) dates, METI's convening role,
  and the reported 4th Leaders Meeting statement of 17 Nov 2026.
* **P2** Hiroshima Accord follow-ons: were the UK-Japan critical minerals MOC (planned by end-2023), the Semiconductor
  Partnership and the Renewable Energy Partnership signed, and by which Japanese ministry?
* **P2** India: Japanese signatories of the 2026 Geology and Mineral Exploration MoC and Batteries MoC; whether the former is
  the JOGMEC-GSI MoC of 30 Jun 2026.
* **P3** IPEF Supply Chain Agreement: Japanese domestic procedure (Diet approval or not) and Japanese representatives on the
  Supply Chain Council; legal_form executive_agreement is a US-side category.
* **P3** Japan's 2023 semiconductor equipment export-control ordinance amendment under FEFTA (date, ordinance name) for
  IA-SEMI-EXPORT-CONTROLS-NLD-JPN.
* **P3** Multilaterals with Japanese membership recorded in the Australian Atlas but not staged here (Clean Energy
  Ministerial, Mission Innovation, IPHE, Paris Agreement, IEA Critical Minerals Security Programme CCRM-M5) and the
  Japan-Korea mechanisms JPKR-M1..M3 in the partnership tables: add in a later round if wanted.

## Corrections for existing records

* **US Atlas QUAD-M3** status_note says the 18 Nov 2026 Tokyo ECA meeting is "not checked": the NEXI release of 19 Nov 2026
  confirms NEXI hosted the Quad ECA leaders meeting in Tokyo on 18 Nov 2026 (source jp_nexi_quad_eca_meeting_2026).
* **US Atlas QUAD-M7**: NEXI states the Framework was issued at the Quad Foreign Ministers' Meeting held in Delhi in May
  2026 and names the Quad ECAs among supporting institutions.
* **US Atlas USJ-DFCJBIC**: JBIC gives the signature date as 10 Apr 2024. The record's 2024-04-11 is the DFC release date;
  the DFC release gives no signing date (verifier re-fetch 2026-12-22). Suggest signed_date 2024-04-10 with the JBIC release
  as source. The critical minerals sector is supported by the DFC release ("supply chains, particularly for critical
  minerals"), so no sector change is needed.
* **US Atlas USJ-SII**: MOU date (4 Sep 2025) and USD 550 billion ceiling are now checked in a JBIC document; the first batch
  agreed on 18 Feb 2026 is synthetic diamonds, crude oil export infrastructure and gas-fired power (no SMR in the first
  batch per the three-ministry release reproduced by JBIC); JBIC loans to Japan Invest 3 LLC (17 Apr 2026) and Japan Invest 6
  LLC (30 Nov 2026, GlobalFoundries, New York) are documented.
* **Australian Atlas AUS-ARR-TRI-INFRA**: JBIC's 2024 release independently confirms the Nov 2018 and Oct 2022 MOUs.

## Validation log

Parsed with `python -X utf8 -I` (yaml.safe_load, csv.DictReader): 40 unique arrangement ids; every international_function
in vocab; every sector in config/institutional_atlas/jpn/sectors.csv; arrangement_type and legal_form in the dictionary
lists; roles in lead/participant/financier/counterpart_liaison; every cited source id defined; no source unused; no URL
reused across source ids; one institution id outside the master list (jp_maff).

## Verification

Adversarial verification, 2026-12-22. Primary sources re-fetched with curl, WebFetch and PyMuPDF (page images for the JBIC
deck, which has CID fonts) and compared claim by claim: MOE JCM page; e-Gov API text of the Global Warming Act (revision
410AC0000000117_20260101_506AC0000000056, amending Act No. 56 of 2024 promulgated 2024-06-19, original Act promulgated
1998-10-09, art. 2(8) and art. 57-4); Kantei AZEC 2024 and 2025 statements; EC Green Alliance item; GOV.UK Hiroshima Accord;
Global Affairs Canada MOC text and release; PMIndia 15th Summit statement, 2025 fact sheet and 16th Summit outcomes; JOGMEC
releases 00449, 00139, 00266, 00428, 00244; InvestChile release; JBIC releases (CODELCO, DFC, DFC-KEXIM, DiGi, JI3, JI6) and
the 26 Feb 2026 deck pp. 13-14; MOF strategic financing MoC; NEXI Quad ECA release; MOE-hosted G7 Five-Point Plan annex; DFC
release on the JBIC MOU. About 60 claims checked (dates, parties, amounts, signatories, article numbers, release dates).
All checked values matched except those corrected below.

Corrections made:
* JPN-ARR-EU-GREEN-ALLIANCE: "27th EU-Japan Summit" removed (the ordinal is not in the source read); added that the
  Commission says the agreement was finalised during the Summit.
* USJ-SII: the 50:50 then 90:10 revenue split and the composition of the USD 550 billion ceiling (JBIC investment and loans
  plus NEXI-insured private loans) are stated on JBIC deck p. 13, so the note now records them as checked. jp_cas removed
  from institution_ids and its arrangement_institution row deleted: the only support was a search lead to a cas.go.jp PDF
  that returned 404 on re-fetch. FY2025 supplementary figures (7.15 trillion yen business scale, 270 billion yen 産投出資) and
  FY2026 revised-request figures (14.35 trillion yen, 50 billion yen) confirmed as JBIC states them; they stay in the
  description only (FY2026 is a request; enactment of the FY2025 supplementary line is not checked here).
* USJ-DFCJBIC: conflict_flagged changed to none. The DFC release (11 Apr 2024) states no signing date, so 11 Apr is a release
  date, not a competing signing date. The DFC release is added as source jp_dfc_jbic_mou_2024_release and supports the
  critical_minerals sector. The correction note for the US record is revised.
* QUAD-M3: arrangement_type changed from plurilateral to institutional_mou to match the US record (an MoC among four ECAs).
* IA-IPEF-SUPPLY-CHAIN: "Japan was the first to deposit" changed to "Japan among the first five". The US record gives only
  the five depositors, not their order.
* AUS-ARR-JPN-CRITMIN: removed the unsourced sentence on JOGMEC gallium and fluorite equity, which was not in the cited
  Australian record and had no source row.
* USJ-TRADE / jp_cas row: limitation now says that the Cabinet Secretariat role is not in the cited US record (general
  knowledge, ai_extracted).
* Record count: 16 records are source_checked and 24 ai_extracted. The researcher summary's 19/21 was a miscount. After the
  edits no record is conflict_flagged. There are 90 arrangement_institution rows and 33 sources.

Confirmed without change, for example: JCM 32 partners, the statutory basis from 1 Apr 2025, JCMA, the 11 Jan 2022 council
of five ministries and the 100/200 Mt-CO2 targets (a Cabinet-decided plan, not appropriations); AZEC dates, co-chairs,
350/120 projects and the named agencies; Canada MOC participants, Dialogue co-chair, 600 GWh preamble and Ottawa ceremony
ministers; India instruments and dates; JOGMEC and JBIC signing dates and counterparts; the JI3 loan (USD 630m, 17 Apr 2026)
and the JI6 loan (up to USD 137m, 30 Nov 2026); MoC signatory ministries and footnote 1 agencies; NEXI 18 Nov 2026 meeting;
G7 USD 13 billion (G7-wide, not Japanese).

Residual issues, not corrected: the AZEC founding dates and the 4th Leaders Meeting remain search leads (ai_extracted). The
USJ-TRADE, CCRM-*, CSOL-M1, QUAD-M6 and USAU-M7 Japanese institution roles are inferences labelled ai_extracted. The jp_maff
id is outside the master list, so the institutions batch must add it or the JCM row must be dropped. Signed dates given to
month only (e.g. 2025-08) are unquoted YAML strings, which is valid.
