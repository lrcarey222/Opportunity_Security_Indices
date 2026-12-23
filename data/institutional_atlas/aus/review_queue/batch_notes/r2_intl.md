# Batch r2_intl: notes (as_of 2026-12-20)

A scratch Python script outside the repo generated the files in this folder (`yaml.safe_dump`, csv module). They were then checked with `python -I`. Every new id is absent from the canonical `international_arrangements.yml`. Every institution, authority, function, sector and source id resolves. No new `source_id` equals an institution, authority or program id, and none reuses a canonical source id or URL. Every crosswalk institution appears in its record's `institution_ids`.

## What is here

| File | Rows | Content |
|---|---|---|
| international_arrangements.yml | 10 | 9 new AUS-ARR-* records plus CCRM-M5, which reuses the US Atlas id because the US file already records the IEA Critical Minerals Security Programme |
| arrangement_institution.csv | 18 | Canonical header, seven provenance columns |
| sources.csv | 19 | 18 external sources and 1 placeholder for web-search leads |

| id | legal_form / status | verification |
|---|---|---|
| AUS-ARR-GBR-FTA | treaty / in_force (signed 16-17 Dec 2021, in force 31 May 2023) | source_checked |
| AUS-ARR-IND-ECTA | treaty / in_force (signed 2 Apr 2022, in force 29 Dec 2022) | source_checked |
| AUS-ARR-JPN-EPA | treaty / in_force (signed 8 Jul 2014, in force 15 Jan 2015); energy and minerals content only | ai_extracted |
| AUS-ARR-TRI-INFRA | mou / signed (2018 MOU; new MOU 14 Oct 2022) | source_checked |
| AUS-ARR-SCMA | framework / signed (launched 12 Dec 2022) | source_checked |
| CCRM-M5 | framework / operating | ai_extracted (iea.org 403) |
| AUS-ARR-CEM | framework / operating | source_checked (membership) |
| AUS-ARR-MI | framework / operating | source_checked |
| AUS-ARR-IPHE | framework / operating | ai_extracted |
| AUS-ARR-PARIS | treaty / in_force (ratified 9 Nov 2016) | source_checked |

Access: legislation.gov.au epub HTML and PDF documents, gov.uk Command Papers, treaties.un.org, exportfinance.gov.au, jbic.go.jp, canada.ca, mission-innovation.net, cleanenergyministerial.org and iphe.net all worked. dfat.gov.au, aph.gov.au, iea.org, mofa.go.jp and austlii.edu.au returned 403 or Cloudflare blocks. treaties.mfat.govt.nz was unreachable, and minister.industry.gov.au timed out.

## IPEF Supply Chain Agreement: entry into force for Australia and legal form

Existing record IA-IPEF-SUPPLY-CHAIN. Not re-added.

- **Entry into force for Australia.** Not verified in an official source in this session. dfat.gov.au, aph.gov.au (the JSCOT report) and the NZ treaty database (the depositary record) were all blocked or unreachable.
  - Search leads: DFAT says Australia ratified on 12 Sep 2024. The general entry into force was 24 Feb 2024 (DFAT and US Commerce).
  - The agreement's entry-into-force article is reported to provide for entry into force 30 days after deposit for later parties. On that rule, entry into force for Australia would be about 12 Oct 2024. This is an inference, not a value read in any source.
  - A search lead says the NZ treaty database lists 12/10/2024 under its entry. It is unclear whether that row is for New Zealand or for Australia.
- **Signature date conflict (lead only).** DFAT and the NZ database give 14 Nov 2023; a JSCOT report summary gives 16 Nov 2023.
- **Legal form.** For Australia the agreement went through treaty processes: a National Interest Analysis tabled for JSCOT (the URL path is JSCT/2024 and also covers the IPEF Clean Economy agreement), JSCOT Report chapter 4, then ratification. That points to a binding treaty for Australia. The US Atlas records `executive_agreement`, which reflects the US domestic form. The canonical AU record copies `executive_agreement`.
  - Suggestion: keep the shared id, but set the AU record to `legal_form: treaty`, or flag the difference in `status_note`.
  - Do not change the value until an ATS citation or the JSCOT report is read.
- **Sources to read (P1):**
  - DFAT IPEF Supply Chain Agreement page: https://www.dfat.gov.au/trade/organisations/wto-g20-oecd-apec/indo-pacific-economic-framework/ipef-supply-chain-agreement
  - JSCOT Report chapter 4: https://www.aph.gov.au/Parliamentary_Business/Committees/Joint/Treaties/ILO191/Report/Chapter_4_-_IPEF
  - National Interest Analysis: https://www.aph.gov.au/-/media/02_Parliamentary_Business/24_Committees/244_Joint_Committees/JSCT/2024/IPEF_Clean_Economy/NIA.pdf
  - NZ depositary record: https://www.treaties.mfat.govt.nz/search/details/t/4010/c_3
  - The Australian Treaties Database, for the ATS number.

## Corrections for existing records

| id | field | old | new | source |
|---|---|---|---|---|
| IA-IPEF-SUPPLY-CHAIN | legal_form | executive_agreement | (proposed, not yet applied) treaty for Australia, or keep and flag | Leads only (see above); needs DFAT, JSCOT or ATS confirmation before change |
| IA-IPEF-SUPPLY-CHAIN | status | unknown | (proposed) in_force, with valid_from to be confirmed (about 2024-10-12 inferred) | Same; do not apply on the inference alone |

No other correction to canonical records was found.

## Open questions

**P1**
- Confirm the IPEF Supply Chain Agreement's entry into force for Australia, its ATS number and legal form (above).
- AUS-ARR-JPN-EPA: read Chapter 8 (Energy and Mineral Resources) and Annex 5 in the DFAT or MOFA text. Confirm the article titles (8.6 regulatory measures, 8.7 cooperation, 8.8 Sub-Committee) and whether the Sub-Committee meets. The UNTS English text (vol. 3134) is a scanned image. Until then the record stays ai_extracted.
- CCRM-M5: iea.org is blocked. Confirm the 2022 establishment, the 2026 Ministerial Declaration date, and which Australian department represents Australia (DCCEEW and DISR are inferred).

**P2**
- AUS-ARR-PARIS: valid_from 2016-12-09 is derived from Article 21(3), which was not read. Confirm it from the ATS entry ([2016] ATS 24) or the UNFCCC.
  - NDC contents (the June 2022 updated NDC; the 2035 target communicated in 2025) are not recorded. If wanted, add them as `history` entries from a DCCEEW or UNFCCC NDC registry source. Keep the 2035 target separate from s 10, which does not contain it.
- AUS-ARR-IND-ECTA: the critical-minerals and energy content (tariff commitments on minerals) was not checked, and neither was the Customs Amendment (India-Australia ECTA Implementation) Act 2022 (Act number, assent). CECA negotiations are a proposed arrangement and are not recorded.
- AUS-ARR-GBR-FTA: the companion Customs Tariff Amendment (A-UKFTA Implementation) Act 2022 (No. 58, 2022) has not been fetched.
  - The Atlas has no authority record for the Customs Act 1901 rules-of-origin provisions (Part VIII Division 1J-type FTA origin rules) or the Customs Tariff Act FTA schedules, so FTA records link no authority.
  - Decide whether FTA implementing Acts need legislation records (`au-customs-amendment-aukfta-implementation-2022` and similar). They are not written here.
- AUS-ARR-TRI-INFRA: term of the 2022 MOU, current activity, and whether any transaction is attributed to it. Not checked.
  - Link to AUS-ARR-AIFFP: none is established in the sources read.
- AUS-ARR-SCMA: the Australian ministerial release (minister.industry.gov.au) timed out, so the signatory and DISR lead are not confirmed.
  - A Canadian 2024 annual report reportedly gives the launch as December 2020 and adds Sweden as a member (search lead). Read it and set conflict_flagged if confirmed.

**P3**
- AUS-ARR-IPHE: Australian membership is inferred from the IPHE Australia country page, and the IPHE establishment year (2003) is not checked.
- AUS-ARR-CEM: establishment year, Australia's initiative and campaign participation, and the lead department are not checked.
- AUS-ARR-MI: the A$208m 2020 doubling figure is recorded as printed (not exactly 2 x A$108m). Mission roles are as shown on an undated page.
- Vocabulary: `international_functions` has no climate or emissions value, so AUS-ARR-PARIS has an empty list. Sector tags for FTAs are cross-cutting tags (advanced_manufacturing, industrial_infrastructure) and do not mean the agreement targets those sectors. Consider whether to leave FTA sectors empty instead.

## Verification

Adversarial verifier, 2026-12-21 (as_of 2026-12-20). Verdict: **pass, with one correction**.

Primary sources re-fetched in this pass:
- Act No. 59, 2022 (C2022A00059, epub text). Confirmed: the title, No. 59, 2022, assent 23 Nov 2022, and s 2 item 2 (Sch 1 commences on the later of assent and A-UKFTA entry into force; column 3 gives 31 May 2023 with F2023N00121).
- F2022N00329 (epub text). Confirmed: the title; s 3 authority (the Treasury Laws Amendment (AI-ECTA Implementation) Act 2022 and the FATA Amendment (India Free Trade Agreement) Regulations 2022); entry into force 29 Dec 2022 under Article 14.7; notifications exchanged 29 Nov 2022.
- JBIC press release of 17 Oct 2022. Confirmed: MOU signed 14 Oct 2022 by JBIC, DFC, DFAT and EFA, building on the November 2018 MOU; the original and added sectors match.
- NRCan release of 12 Dec 2022. Confirmed: Montreal at COP15, the seven members, and voluntary commitments.
- Mission Innovation Australia page. Confirmed: representatives, mission roles, Steering Committee, TAG chair, IC7, and the A$108m / A$208m figures as printed.
- Climate Change Act 2022, as-made table of contents. Confirmed: the s 15 heading is CCA advice on targets in a new or adjusted NDC, which supports the au_cca row.

Corrections made:
- **AUS-ARR-MI.** The MI page contradicts itself. The Minister's quoted statement calls Australia a co-lead of the "Clean Hydrogen and Net Zero Industries Mission", but the role list shows Net-Zero Industries as core membership only. Both values are kept, the limitations explain it, and provenance.conflict is set to `conflict_flagged`.
- **arrangement_institution.csv, AUS-ARR-MI / au_dcceew.** effective_date 2021-06-01 is blanked. The page gives only "June 2021" for the MI 2.0 launch, so the day was invented.

Checked and left unchanged:
- Vocab values: `multilateral` is allowed by DATA_DICTIONARY 2.7, and the legal_form, international_functions and roles values are all allowed.
- Every institution, authority and source id resolves.
- Geography labels are all allowed values.
- The YAML and CSV files parse with `python -I`.

Not re-fetched in this pass (accepted on the batch's own fetch):
- the UK Command Paper volumes;
- the UNTS vol. 3135 cover note;
- the UNTC Paris status page;
- the PM 2018 joint statement;
- the CEM and IPHE pages.

The ai_extracted records (JAEPA, CCRM-M5, IPHE) are correctly downgraded. The IPEF proposals stay unapplied, which is right because they rest only on leads.
