# Batch inst_other: notes

Scope: 16 institution records (jp_moe, jp_mlit, jp_mext, jp_mofa, jp_mod, jp_atla, jp_mic_aeb, jp_jst, jp_jica,
jp_jetro, jp_ipa, jp_jftc, jp_boa, jp_ndl, jp_sub_prefectures, jp_sub_municipalities) and 19 institution_authority rows.
as_of 2026-12-21. Files: `institutions.yml`, `crosswalks/institution_authority.csv` (Australian header), `sources.csv`
(36 rows; repository sources are in `_staging/repo_sources`).

## What was done

* Statute text read on e-Gov Laws API v2 (current revisions, Japanese) for each establishing Act: MOE, MLIT, MEXT, MOFA,
  MOD and MIC Establishment Acts, MIC Organization Order, Policy Evaluation Act, Board of Audit Act, NDL Act, JST, JICA,
  JETRO Acts, Information Processing Promotion Act (IPA), Antimonopoly Act, Defense Production Base Act. Previous revisions
  were compared for MOE (2024-04-01 vs 2026-07-01), JICA (2022-06-17 vs current), IPA and NDL to identify post-2021 changes;
  revision histories from the `law_revisions` endpoint.
* Authority links: Global Warming Act, Offshore Renewable Energy Act, Energy Conservation Act, Resources Effective Use
  Act, JAEA Act, GX Promotion Act, Hydrogen Society Promotion Act, CCS Business Act and Public Finance Act were read only for
  the articles naming these institutions (cited in each row).
* Staffing: Staff ceilings from the Staffing Order (Cabinet Order No. 121 of 1969, as in force 2026-11-02); Board of Audit
  and SDF figures from FY2026 budget staffing (MOF budget explanation, appended tables p. 102).
* Money: FY2026 general account initial budget by competent ministry (MOF appended tables p. 101, thousand yen converted to
  yen) for MOE, MLIT, MEXT, MOFA, MOD, BOA; FY2026 fiscal expenditure to JST, JICA, JETRO, IPA (MOF table 27.pdf, million
  yen converted). MOF records the FY2026 budget as enacted unchanged on 2026-04-07 (after a provisional budget enacted
  2026-03-30); a supplementary budget (No. 1) was enacted 2026-06-05 and is not included. These are appropriations of the
  whole ministry or of all fiscal transfers to the agency, not program amounts.
* Agency pages read: JST K Program, JETRO supply-chain diversification project, IPA investment standards (approved
  2025-09-02), Board of Audit FY2025 Audit Report page (sent to Cabinet 2026-11-05).

## Changes since 2021 found (status_note / history)

* MOE: Regional Environment Offices became Regional Environment Bureaus from 2026-07-01 (Act No. 22 of 2026); drinking-water
  quality added from 2024-04-01 (Act No. 36 of 2023).
* JICA: Act No. 21 of 2025 (in force 2025-04-17) widened ODA loans to guarantees and bond acquisition and
  sustainability-linked plans, grant aid to debt payment on behalf of partner governments, borrowing to designated parties.
* IPA: Act No. 30 of 2025 (main provisions 2025-08-04) added designated semiconductors, selected-operator support, IPA
  equity, subordinated finance and guarantees, AI/semiconductor bonds (FY2025-FY2030, Energy Measures Special Account).
* MIC AEB: evaluation remit extended to the Digital Agency (2021-09-01) and Disaster Management Agency (2026-11-02).
* MOD: Establishment Act amended 2025-03-24, 2026-03-23 and 2026-07-03 (content not compared).
* Offshore Renewable Energy Act retitled 海洋再生可能エネルギー発電設備の整備に関する法律 and extended to the EEZ from 2026-04-01.

## Could not fetch / not done

* mod.go.jp (ATLA) returned 403; meti.go.jp not tried. env.go.jp, mlit.go.jp, mext.go.jp, mofa.go.jp, jica.go.jp,
  jftc.go.jp, soumu.go.jp, ndl.go.jp were not fetched (statute-only records).
* No program roles (institution_program_role) were written: not in this batch's task.

## Open questions

* P1: ATLA establishment date 2015-10-01 and MOD 2007-01-09 are from general knowledge (the supplementary provisions only
  set a Cabinet-Order date); the ATLA record is ai_extracted for that reason. Check against the commencement Cabinet Orders.
* P1: Which master authority ids should cover the organic Acts? Proposed (not created): jp_moe_establishment_act_1999,
  jp_mlit_establishment_act_1999, jp_mext_establishment_act_1999, jp_mofa_establishment_act_1999,
  jp_mod_establishment_act_1954, jp_mic_establishment_act_1999, jp_policy_evaluation_act_2001,
  jp_defence_production_base_act_2023, jp_jst_act_2002, jp_sti_activation_act_2008, jp_antimonopoly_act_1947,
  jp_board_of_audit_act_1947, jp_ndl_act_1948, jp_local_autonomy_act_1947. Until they exist, mandate_authority_ids for
  MOD, ATLA, AEB, JST, JFTC, BOA and NDL are empty.
* P1: Parent ministry of the AEB (jp_mic) and the Japan Green Investment Corp. for Carbon Neutrality (jp_jicn, supervised by
  MOE under the Global Warming Act arts. 36-2 ff.) are not master institutions.
* P2: IPA selected semiconductor operator, amounts invested/guaranteed and IPA FY2025 supplementary-budget funding
  (program JPN-RAPIDUS) not checked here.
* P2: JST K Program fund balance and legal basis (JST Act art. 25 and Science, Technology and Innovation Activation Act
  art. 27-2 inferred); size of the university fund.
* P2: JETRO supply-chain diversification subsidy amounts and funding source.
* P3: BOA FY2025 Audit Report findings on GX, Green Innovation Fund, ESPA funds not compiled.
* P3: Staffing ceilings (定員) and budget staffing (予算定員) differ (e.g. MOE 3,490 vs 2,996 + 510); both kept in notes,
  not flagged as a conflict because the bases differ.

## Corrections for existing records

* For the authority batch: jp_offshore_wind_act_2018's Act was retitled 海洋再生可能エネルギー発電設備の整備に関する法律
  from 2026-04-01 (Act No. 59 of 2025, promulgated 2025-06-11) and now covers the EEZ (METI designates EEZ recruitment
  areas, chapter 4).
* For the authority batch: the JICA Act competent minister is the Minister for Foreign Affairs, jointly with the Minister
  of Finance for loan-aid finance and accounting (art. 43(1)) - a jp_mof row may be wanted by the MOF batch.
* The GX Promotion Act text in force 2026-04-01 (Act No. 52 of 2025) contains the GX-ETS reporting provision (art. 35);
  the CCS Business Act was amended in force 2026-07-01 by Act No. 22 of 2026 (the MOE Establishment Act amendment).

## Verification

Adversarial verifier, 2026-12-22. Re-fetched and read the primary texts behind about 45 claims: 27 e-Gov Laws API texts (the current
revisions of every establishing and linked Act, plus the ICE Act), e-Gov revision histories for 7 laws, the MOE Establishment
Act revision of 2024-04-01, the MOF FY2026 budget page, the appended tables of the budget explanation (pp. 101-102), the MOF
table of fiscal expenditure to incorporated administrative agencies (27.pdf), and the JST K Program, JETRO supply-chain,
IPA investment-standards and Board of Audit pages.

Confirmed against the sources:
* All 6 general-account amounts by ministry (FY2026 initial and FY2025 initial and after supplementary budget No. 1).
* The 4 incorporated-administrative-agency outlays (JST, JICA, JETRO, IPA).
* All budget-staffing figures, and the staff ceilings for MOE, MLIT, MEXT, MOFA, MIC and JFTC.
* The budget timeline: FY2026 budget enacted 2026-04-07, provisional budget 2026-03-30, supplementary budget 2026-06-05.
* The revision ids and amending Acts with their dates.
* The cited articles in every institution_authority row except the one corrected below.
* The AEB organisation and the evaluation remit covering the Disaster Management Agency.
* JICA Act art. 13, as changed by Act No. 21 of 2025.
* IPA Act arts. 39, 47, 48, 54, 55, 61, 68, 69 and 70.
* The NDL amendment, which commences with the Science Council of Japan Act.
* The Board of Audit report, sent to the Cabinet on 2026-11-05.
No program_appropriations rows are in this batch. Geography labels and vocabulary values are valid. No source id equals an entity id.

Corrections made:
1. jp_mod staffing was 21,418. That is the art. 1(1) figure, but supplementary provisions para. 2 of the Staffing Order sets
   a period ceiling of 21,437 for MOD until 2026-12-31, of which 21,412 are special-service posts. Count changed to 21,437,
   with the base figure kept in the note.
2. jp_ipa / jp_ice_act crosswalk row: relation changed from administrator to delegated_implementer, with source
   jp_ice_act_text added. ICE Act art. 77, read by the verifier, gives IPA only a cooperation function for leakage-prevention
   certification bodies. The jp_ipa operational function text was rewritten to match.
3. jp_ipa: the art. 48 standards cover items xii-xv. The 2025-09-02 standards cover items xiii and xv only, so the text no
   longer says they govern items xiii-xvi.
4. jp_jetro: "eight calls from July 2020 to August 2023" changed. The first call opened 2020-05-26, and the eighth call's
   selection results were published 2023-08-18.
5. jp_mlit status_note: the 2024-04-01 water-supply transfer (Act No. 36 of 2023) is now checked against the MLIT revision
   history, so it is no longer described as inferred. The two promulgated amendments not yet in force were added.

Not refuted, still open:
* The MOD valid_from (2007-01-09) and ATLA valid_from (2015-10-01) dates. The commencement Cabinet Orders are not on e-Gov,
  and mod.go.jp still returns 403. The MOD record remains source_checked at record level, but its valid_from is
  ai_extracted, as its limitations note says.
* The JST, JICA and JETRO valid_from (2003-10-01). The original supplementary provisions set 2003-10-01 for the dissolution
  provisions and dissolve the predecessor body "when the agency is established". The establishment date itself is
  consistent with this but is not stated in the text.
* Merge note: the prog_trade_security_semis batch uses jp_ipa_act_text with the URL form
  https://laws.e-gov.go.jp/api/2/law_data/345AC0000000090. This batch uses https://laws.e-gov.go.jp/law/345AC0000000090.
  It is the same law, so the URLs need to be harmonised at merge.
