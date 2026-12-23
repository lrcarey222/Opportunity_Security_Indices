# Batch auth_finance_tax: notes (2026-12-21)

## What was done

- 19 authority records written to `authorities.yml`: jp_gx_promotion_act_2023, jp_espa_2022,
  jp_stma_strategic_production_credit, jp_stma_other, jp_nedo_act_2002, jp_jogmec_act_2002, jp_jbic_act_2011,
  jp_nexi_act, jp_dbj_act, jp_jfc_act, jp_ice_act, jp_jic_act, jp_5g_promotion_act, jp_ipa_act,
  jp_special_accounts_act, jp_filp_act, jp_public_finance_act, jp_jetro_act, jp_jica_act.
- 57 rows in `institution_authority.csv` (Australian header). 36 sources in `sources.csv`.
- Method: every Act was fetched through the e-Gov Laws API v2 (`laws?law_title=`, `law_data/<law_id>`,
  `law_revisions/<law_id>`) on 2026-12-21. Articles were read in Japanese. Amendment contents were found by comparing
  revision texts sentence by sentence (e.g. JOGMEC 2020/2022/2023/2026, JBIC 2023/2026, NEXI 2022/2026, ESPA
  2024/2026, JICA 2025, GX Act 2024 vs 2026, STMA 2024-06-01 vs 2024-09-02), not by reading the amending Acts.
  Records are `source_checked` for the statutory text cited; limitations notes say which facts (mostly
  effective dates of agency establishment and bureau attributions) come from general knowledge.
- English titles and summaries are the agent's translations. The official English translations on
  japaneselawtranslation.go.jp were not consulted (they may be older than the current text).
- meti.go.jp / enecho.meti.go.jp were not needed and not used. No WebSearch was used.

## Points to note for integration

- GX Promotion Act: the Act sets no total for Climate Transition Bonds; issuance is FY2023-FY2032 within each year's
  Diet-approved amount, redemption by FY2050 from the fossil fuel levy (from FY2028) and the specified-operator
  charge (from FY2033). The ~20 trillion yen figure is a policy envelope and belongs in program `funding` as an
  announced amount. Mandatory emissions trading (arts 32-76) is in force from 2026-04-01 under Act No. 52 of 2025.
- There is no separate "energy transition account" in the Special Accounts Act: GX is accounted in the Energy
  Supply and Demand Account, the Electric Power Development Promotion Account and (from 2025) the Advanced
  Semiconductor and AI-Related Technology Account of the Energy Measures Special Account (GX Act art 9; SA Act art 87).
- STMA strategic production credit is STMA art 42-12-6(3)-(8) (inserted by Act No. 8 of 2024, in force 2024-09-02);
  GX bonds may compensate revenue lost under paras (6)-(7) only (non-semiconductor products).
- Carbon neutrality investment promotion tax is the same article, paras (1)-(2) (certification window to 2028-03-31).
- IPA Act art 72 caps FILP investment-account transfers to the semiconductor/AI account at 2.2 trillion yen (plus
  Shoko Chukin share proceeds): a statutory ceiling, not an appropriation.
- JIC rests on ICE Act Chapter 4; disposal target 2050-03-31 (art 110(2)).
- Pending (enacted, not in force): JOGMEC Act amendment Act No. 94 of 2026 (e-Gov lists 2027-03-15); ESPA medical
  sector addition (2027-12-16); NEDO Act amendment by Act No. 41 of 2026 (2027-06-18); IPA Act by Act No. 57 of 2026
  (2028-01-16).

## Could not fetch / not read

- Cabinet Orders and ministerial ordinances under each Act (ETS emissions threshold, specified critical materials
  list, specified semiconductors, STMA product requirements).
- GX Promotion Strategy text and date; ESPA Basic Policy.
- Act on Special Measures for Long-Term Operation of the Fiscal Loan Fund (Act No. 7 of 1973): title only.
- Text of the amending Acts themselves (amendment content inferred from revision comparison).

## Open questions

- P1: Is the Green Innovation Fund at NEDO the specified publicly solicited R&D fund of NEDO Act art 16-3? (Recorded
  as an interpretation flag only.) Confirm from NEDO/METI documents.
- P1: ETS emissions threshold quantity under GX Act art 33(1) Cabinet Order (commonly reported as 100,000 t CO2;
  not recorded because not read).
- P2: Which amending Acts introduced DBJ specified investment operations, extended them to 2031-03-31, and renamed
  JIC / set the 2050 disposal target.
- (Resolved by verifier) Competent ministers for JBIC's specified-overseas-project business: the Prime Minister and the
  Minister of Finance (JBIC Act art 43-2(1) proviso); likewise ESPA art 86(3) for ESPA Chapter 5-2.
- P2: Which Cabinet Office unit administers ESPA (jp_cao_econsec vs Cabinet Secretariat / NSS).
- P3: Ministry of Internal Affairs and Communications (competent minister for 5G systems under the 5G Promotion Act
  art 34) has no master institution id; it is not referenced.

## Corrections for existing records

None (no existing Japanese records in data/institutional_atlas/jpn/ at the time of writing).

## Verification

Adversarial verification on 2026-12-22. Every Act was re-fetched from the e-Gov Laws API v2 (`law_data/<law_id>`
and `law_revisions/<law_id>`) and the cited articles were re-read in Japanese.

**Confirmed against the e-Gov text (about 60 claims).** These include:
- All 17 law numbers and promulgation dates, and the current e-Gov revision ids.
- The amendment Act numbers and enforcement dates for the GX Act, ESPA, NEDO, JOGMEC, JBIC, NEXI, IPA, 5G, JICA, ICE
  and STMA (2024-2027 entries), including pending (UnEnforced) revisions.
- GX Act:
  - arts 1, 6(3)-(4), 7 (FY2023-FY2032 issuance; compensation for STMA 42-12-6(6)-(7)), 8 (redemption by FY2050), 9, 11
    (levy from FY2028), 25, 27-28 (from FY2033), 33(1), 35 (reports to METI, MOE and the business minister), 36 (hold
    allowances on 31 January), 77 and 111.
  - Original suppl. arts 6 and 6-2 (2033-03-31), and Act No. 52 of 2025 suppl. arts 1, 4, 10 and 11.
- ESPA: the chapter and section structure, arts 2(3), 8(4), 42, 44(2), 85-2, 85-3, 85-7 and 86, and the annexed table
  (NIBIOHN, JOGMEC, NEDO).
- STMA:
  - art 42-12-6(1)-(2): 30%, 10/5/8/3%, the 50 billion yen cap, and the window to 2028-03-31.
  - art 42-12-6(3)-(8): the window to 2027-03-31, the per-product amounts, the 20%/40% caps, and the 3-/4-year
    carry-forwards.
  - art 90-12: 2026-05-01 to 2028-04-30.
- ICE Act:
  - arts 2(14), 21-20 and 21-22(1), (5).
  - JIC provisions: arts 21-35, 81, 102, 110(2) (2050-03-31) and 116.
- NEDO arts 6, 15(i), (xiv), (xv), 16-3 to 16-6, 20 and 21. JOGMEC arts 11(1)(xxiv)-(xxviii), 11(4), 18 and 23.
- JBIC arts 1(1)-(2), 11(iv), (iv-2), (vi), (ix) and 43-2. NEXI arts 4, 16-4 and 28.
- DBJ art 29 and suppl. arts 2(1), 2-12 to 2-14 (2031-03-31) and 2-16. JFC art 64(1)(i)-(ii).
- 5G Act arts 13-24, 29 and 34. IPA Act arts 61, 65, 69, 70 and 72 (2.2 trillion yen ceiling).
- SA Act arts 5, 50, 51, 85-87. FILP Act art 10 (foreign bonds at most 1/10). PFA arts 15, 29 and 44.
- JICA art 43 and JETRO art 15.

**Corrected.**
1. jp_stma_strategic_production_credit. The semiconductor credit was described as "16,000 yen per logic semiconductor
   unit". The Act counts 200 mm-wafer equivalents sold: 16,000 yen for logic chips at 130 nm or finer and 4,000 yen
   for other semiconductors, with the 100/75/50/25% phase-down. The phase-down wording for other products is also
   made precise.
2. jp_gx_promotion_act_2023 amendment summary. The reference ceiling transaction price and the adjustment reference
   price are main-text provisions (arts 39 and 116(2)). Act No. 52 of 2025 suppl. art 4 only sets the FY2026 values at
   1 April 2026. The summary had placed them in the supplementary provisions.
3. jp_jbic_act_2011 decision_maker. The record said the other ministers were "not read". It now says that, under the
   art 43-2(1) proviso, the Prime Minister and the Minister of Finance are the competent ministers for the specified
   overseas project work. A jp_cao row was added to institution_authority.csv (source_checked) and jp_cao was added
   to implementing_institution_ids.
4. jp_espa_2022 decision_maker and the jp_mof/jp_cao ESPA rows. Added art 86(3): the PM and the Finance Minister for
   Chapter 5-2. Added the 2026-06-17 enforcement stage of Act No. 38 of 2026.
5. institution_authority.csv rows:
   - jp_mof / jp_special_accounts_act: art 5 gives budget preparation to the Cabinet, not MOF. The citation is now
     art 51 (FILP SA management).
   - jp_jfc / jp_ice_act: the citation now includes art 21-24, which sets out JFC's facilitation work. Art 21-20(2)
     only covers the guidelines.
   - jp_mof / both STMA rows: removed the unsourced phrase "MOF Tax Bureau drafts tax legislation". The citation is
     now limited to the 財務省令 delegations that appear in the text.

**Not refuted but weaker than labelled (left as is, with limitations notes).**
- Agency establishment effective dates come from general knowledge, as each record states.
- Amendment-content summaries for which revision texts were not compared by the verifier: ESPA 2024 and 2026 details,
  JOGMEC 2020/2022/2026 details, JBIC 2023, NEXI 2022/2026, JICA 2025.
- MLIT's role under STMA art 90-12 is the researcher's reading.
- Bureau attributions (jp_mof_ib, jp_meti_tpb, jp_mof_filp) come from organisational knowledge.
- STMA 42-12-6(3)/(6) eligibility runs from the "enforcement date" of Act No. 45 of 2024. e-Gov lists that Act's stages
  as 2024-06-07, 2024-09-02 and 2025-04-01. The researcher's reading that the main enforcement date is 2024-09-02 is
  consistent with the STMA revision of the same date, but the Act's suppl. art 1 was not read.

**Checks.**
- No program_appropriations rows and no yen amounts recorded as appropriations. The GX 20 trillion yen figure appears
  only as an interpretation flag, described as a policy envelope.
- All enumerated values are in vocab.yml and instruments.csv. Every institution id is in the master list.
- Every source_id resolves. No source id equals an entity id. All URLs are unique, and the historical-revision and
  Act No. 7 of 1973 URLs return HTTP 200.
- Geography labels are all 'Japan (national)'. All files parse.

Verdict: pass with corrections (no invented records; 7 field corrections, 1 row added, 0 rows deleted).
