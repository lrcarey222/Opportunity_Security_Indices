# Batch inst_core: notes (2026-12-21)

## What was done

- 21 institution records written (`institutions.yml`): jp_cabinet, jp_cas, jp_cas_gx, jp_gx_council, jp_nss, jp_cao, jp_cefp,
  jp_csti, jp_cao_econsec, jp_meti, jp_meti_anre, jp_meti_sme, jp_meti_tpb, jp_meti_mib, jp_meti_commerce_info, jp_mof,
  jp_mof_budget, jp_mof_customs, jp_mof_ib, jp_mof_filp, jp_nta. Field style copied from `data/institutional_atlas/aus/institutions.yml`
  with `name_ja` and `amount_jpy`.
- 42 rows in `institution_authority.csv` (Australian header), master authority ids only.
- 43 sources in `sources.csv`.
- Statute and Cabinet Order texts were read through the e-Gov Laws API v2 (current texts and point-in-time `asof` texts for
  2021-01-01, 2024-01-01 and 2024-07-01): Cabinet Act, Act for Establishment of the Cabinet Office, Cabinet Office HQ Organization
  Order, NSC Establishment Act, Cabinet Secretariat Organization Order, METI Establishment Act, METI Organization Order,
  SME Agency Establishment Act, MOF Establishment Act, MOF Organization Order, Cabinet Order on staff ceilings, GX Promotion
  Act, ESPA, Special Accounts Act, Public Finance Act, Basic Act on Energy Policy, Customs Tariff Act (arts 7-8).
- Official pages read: kantei Cabinet roster (2nd Takaichi Reshuffled Cabinet, 17 Sept 2026, roster at 2 Nov 2026); CAS
  organisation charts (2 Nov 2026), English names, NSS and Assistant Chief Cabinet Secretary pages; GX Implementation Council
  page, establishment decision (revised 19 Aug 2026) and 19th meeting (21 Dec 2026); CAO economic security page; CEFP and
  CSTI top pages; MOF budget database CSVs (FY2026 general account and special accounts initial budgets); shugiin bill lists,
  FY2026 budget progress page, parliamentary group seat table, home page (session data).
- Budget amounts: FY2026 initial general account budget-book values (thousand yen x 1000), summed by 所管/組織. The budget passed
  the House of Councillors on 7 April 2026 with no amendment recorded (after a provisional budget), so values are `appropriated`.
  Supplementary budgets were not included.
- Staffing: statutory staff ceilings (定員) from the Cabinet Order, not headcounts.

## Diet session (for the committees/legislation batches)

- Baseline session: the **222nd Diet** (extraordinary session), convened 5 October 2026, extended to 23 December 2026 (80 days)
  (shugiin home page). The 221st Diet was a special session convened 18 February 2026 (after a House of Representatives election),
  which passed the FY2026 budgets and supplementary budget No. 1.

## Could not fetch or not read

- meti.go.jp / enecho.meti.go.jp not tried (known 403); all METI structure from Act and Order texts.
- MOF FILP plan FY2026 page (content loads by script) and the FILP explanation PDF (AES-encrypted; local pypdf lacks the cryptography
  module; pdftotext lacks Japanese CMaps). FILP plan size not recorded.
- Kantei English page on the Second Takaichi Cabinet (seen only as a search result) and party affiliations of ministers.
- STMA, FEFTA, Electricity Business Act, Renewable Energy Electricity Act, JBIC/DBJ/JFC/NEXI/JETRO/NEDO/IPA Acts not read
  (other batches); rows that rely on them are marked in limitations or `ai_extracted`.
- Per-agency staff ceilings (set by ministerial ordinance) not read.

## Open questions

- P1: METI's **Trade and Economic Security Bureau** (貿易経済安全保障局; export control, inward investment screening under FEFTA,
  economic security policy; METI Organization Order art. 6) and **Innovation and Environment Bureau** (イノベーション・環境局;
  GX, NEDO/AIST oversight, Resources Effective Use Act; art. 7) have no master ids. Their FEFTA, Resources Effective Use Act
  and NEDO Act rows were attached to jp_meti. Proposed ids: `jp_meti_tesb`, `jp_meti_ie`. The Trade Policy Bureau (jp_meti_tpb)
  does NOT handle export controls or investment screening.
- P1: Organic establishing Acts have no master authority ids, so they appear only in `statutory_mandate` text. Proposed:
  `jp_cabinet_act_1947`, `jp_cao_establishment_act_1999`, `jp_nsc_act_1986`, `jp_meti_establishment_act_1999`,
  `jp_mof_establishment_act_1999`, `jp_sme_agency_act_1948`, `jp_national_government_organization_act_1948`.
- P1: Coalition. Official sources show the LDP group (315/465 HR seats at 28 Sept 2026) and Nippon Ishin no Kai voting for
  the FY2026 budget; the coalition agreement (Oct 2025) and Ishin's first Cabinet seat (Nakatsuka Hiroshi, 17 Sept 2026)
  are from a secondary search summary only.
- P2: Establishment date of the CAS GX Implementation Promotion Office not found (assumed mid-2022).
- P2: NSS economic division (reported April 2020) not found in any instrument read.
- P2: Whether the Power GX Strategy (draft at the 21 Dec 2026 council) will be Cabinet-decided; the GX2040 Vision is titled
  on the council page as the revised GX Promotion Strategy (statutory plan under GX Promotion Act art. 6).
- P2: New National Security Strategy decided 18 December 2026 (NSC and Cabinet) not read; may matter for economic security
  program records.
- P3: CEFP/CSTI member lists and the 2026 honebuto not read.
- P3: Whether master id `jp_filp_act` means the Fiscal Loan Fund Act (財政融資資金法, Act No. 100 of 1951) is assumed.

## Facts for other batches

- ESPA was amended by **Act No. 38 of 2026** (ESPA and JBIC Act amendment), in force 18 September 2026 for the CAO Order changes;
  the current text contains Chapter 5-2 'promotion of specified overseas business' (arts 85-2 to 85-10; OESA) and
  public-private councils / research (arts 3-2, 3-3); which of these Act No. 38 inserted was not checked.
- GX Promotion Act art. 7(1): GX transition bonds may be issued FY2023-FY2032 within amounts approved in each budget, charged
  to the Energy Measures Special Account, and also finance the corporate tax revenue loss under **STMA art. 42-12-6(6)-(7)**
  (check whether this is the strategic sectors production credit). Art. 8: redeemed by FY2050 from the fossil fuel levy and
  specified operator levy. Art. 11: METI Minister collects the fossil fuel levy from FY2028.
- Energy Measures Special Account now has four accounts, including an **advanced semiconductor and AI technology account**
  (先端半導体・人工知能関連技術勘定) funding measures under Information-technology Promotion Act art. 69 (Special Accounts Act
  arts 85-87). FY2026 initial expenditure (thousand yen): energy supply and demand 3,241,496,260; power development promotion
  473,227,391; nuclear damage compensation support 11,967,206,114; advanced semiconductor/AI 1,239,004,417.
- FY2026 general account: passed HR 13 March 2026, HC 7 April 2026; a provisional budget preceded it.

## Corrections for existing records

None (no existing Japanese institution records in the worktree).

## Verification

Adversarial verifier, 2026-12-21/22. Verdict: **pass with corrections**. No invented records, amounts, dates or relationships
were found. Every enumerated value is in the jpn vocab.yml, every source_id resolves, no source id equals an entity id, geography
is always 'Japan (national)', and no absolute paths appear. All files parse with yaml.safe_load and csv (sources 9 columns,
institution_authority 11 columns; same header as the Australian crosswalk).

Primary sources the verifier fetched again (e-Gov API v2, shugiin, kantei, CAS, CAO, MOF budget database):
- MOF FY2026 budget-book CSVs (DL202611001b, DL202612001b), with sums recomputed. All match exactly: CAS 113,523,220; CAO HQ
  539,770,844; STI Secretariat 62,824,277; METI total 869,445,245 (HQ 263,504,632; ANRE 498,485,154; SME Agency 88,906,033); MOF
  total 33,611,603,647 (HQ 32,808,469,853; Finance Bureaus 59,104,598; Customs 105,025,346; NTA 639,003,850); Energy Measures
  SA accounts 3,241,496,260 / 473,227,391 / 11,967,206,114 / 1,239,004,417; FILP Fiscal Loan Fund account 26,676,473,344; FILP
  investment account 758,500,041 (all in thousand yen). The general account total is 122,309,247,035 thousand yen. The general
  account column is headed 令和8年度要求額 because the budget book is the Cabinet's submission. Treating these values as
  `appropriated` is correct only because the shugiin progress page shows passage unamended (HR 13 March 2026, HC 7 April
  2026). FY2026 supplementary budget No. 1 also passed in the 221st Diet (kaiji221 list: 成立) and is correctly excluded and
  labelled as such.
- shugiin pages: the budget progress page (supporting groups LDP and Ishin), the seat table (315/465 at 28 September 2026)
  and the home page (222nd Diet convened 5 October 2026, extended to 23 December 2026, 80 days). The 222nd Diet bill list
  shows no FY2026 supplementary budget as of the fetch.
- kantei roster of the Second Takaichi Reshuffled Cabinet (formed 17 September 2026; roster at 2 November 2026). All
  minister names and portfolios cited were confirmed.
- Statute and order texts: Cabinet Act arts 2, 16; GX Promotion Act arts 6, 7, 8, 11; Special Accounts Act arts 50-52, 72,
  85-87 and the Patent SA; Staff Ceiling Order art. 1 and supplementary provisions (1,705; 15,952; 8,068; 73,196; the
  temporary 16,255, 8,146 and 73,242); METI Organization Order arts 2, 5-8, 12, 14, 35, 66, 80, 85, 85-2, 106, 107, plus
  point-in-time texts of 30 June 2024 and 1 July 2024 (confirming the 1 July 2024 reorganisation); MOF Organization Order
  arts 4, 7, 8, 19, 22, 37, 45, 56; MOF Act art. 4; METI Act arts 14, 17-20; CAO Act arts 4, 18, 20-23, 27-30; CAO HQ Order
  art. 1 (nine Directors-General for Policy now, eight at 1 January 2021) and its commencement provisions (1 August 2022;
  18 September 2026 = Act No. 38 of 2026, promulgated 17 June 2026); NSC Act arts 2, 5; Public Finance Act arts 17, 18,
  21, 27; Basic Act on Energy Policy art. 12; Customs Tariff Act arts 7-8; ESPA art. 2.
- CAS: GX Implementation Council establishment decision (all eight revision dates, composition, 10 experts, secretariat
  para 3); 19th meeting page (21 December 2026; submitters as stated); organisation chart (2 November 2026, GX
  Implementation Promotion Office listed); NSS page (National Security Strategy of 18 December 2026, NSC and Cabinet
  decision); Assistant Chief Cabinet Secretaries page (NSC December 2013, NSS January 2014). CAO economic security page.

Corrections made in place:
1. jp_cabinet statutory_mandate: the minister cap of 14 (17) in Cabinet Act art. 2(2) is raised by the supplementary
   provisions to 15 (18) while the Reconstruction Agency exists and to 16 (19) while the International Exposition Promotion
   Headquarters is in place. The record had given only the base figure.
2. jp_cabinet status_note, limitations and provenance: the secondary news source (Yomiuri via Asia News Network,
   18 September 2026) has now been fetched. It says Ishin has been the LDP's coalition partner since October 2025, that
   before the reshuffle Ishin provided only a special adviser to the Prime Minister, and that Nakatsuka Hiroshi (中司宏) is
   a former Ishin Secretary General. These remain secondary-sourced facts. In sources.csv the publisher, date_published
   (2026-09-18), date_accessed and note were corrected; the earlier note said 'not fetched'.
3. jp_meti_commerce_info: the Battery Industry Division is in Organization Order art. **85-2**, not art. 85. Art. 85 (the
   Information Industry Division) has now been read and described.
4. jp_cao_econsec: the record said the unit is the 'secretariat of shipbuilding and aerospace working groups'. The CAO page
   only links these Japan Growth Strategy Council WGs, so the text now says that and states the unit's role is not given.
5. institution_authority.csv: 10 rows were downgraded from source_checked to ai_extracted. In each, the cited Organization
   Order names the function or institution but not the Act, so the link to the Act is inferred: jp_mof_filp-jp_filp_act,
   jp_meti_tpb-jp_nexi_act, jp_meti_tpb-jp_jetro_act, jp_mof_ib-jp_jbic_act_2011, jp_mof-jp_jbic_act_2011, jp_mof-jp_jfc_act,
   jp_mof-jp_dbj_act, jp_mof_ib-jp_jica_act, jp_meti_commerce_info-jp_ipa_act, jp_meti-jp_nedo_act_2002. The two
   Customs Tariff Act rows keep source_checked, with a note that the provision says 関税制度 and does not name 関税定率法.
   Counts are now 27 source_checked and 15 ai_extracted.

Nothing was deleted. No program_appropriations rows exist in this batch. Budget amounts are enacted initial-budget lines
with the correct fiscal_measure.

Residual points (not changed):
- R1: Many institution records are source_checked at record level but carry general-knowledge valid_from dates (2001-01-06,
  1973 for ANRE, 1948 for the SME Agency, 2014-01-01 at month precision for the NSS). Each is disclosed in its limitations.
  The merge step could downgrade or mark these dates.
- R2: The 18 February 2026 inauguration date of the Second Takaichi Cabinet was not confirmed from an official source.
  kantei.go.jp/jp/105/index.html returned 404.
- R3: Some English names of METI divisions are translations. 航空機武器産業課 is literally 'Aircraft and Weapons Industry
  Division'; the record uses 'Aircraft and Defence Industry'.
- R4: The FILP special account has a third (transitional) account, 特定国有財産整備勘定, worth 4,377,380 thousand yen in FY2026.
  It is not in the record and is immaterial.
- The open questions above still apply: the proposed ids jp_meti_tesb and jp_meti_ie, and the organic-act authority ids.
