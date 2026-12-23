# Batch: parliament (47th and 48th Parliaments)

Staging output for the Australian Industrial Policy Institutional Atlas. Descriptive only: no rankings or judgements.
Generated 2026-12-20 by an AI agent. The generator script was kept outside the repository (session scratchpad), so the files here are the record.

## Files

| File | Rows | Verification |
|---|---|---|
| committees.yml | 62 committees (30 for the 47th, 30 for the 48th, plus 2 47th-Parliament select committees) | 8 source_checked (statutory joint committees), 54 ai_extracted |
| committee_institution.csv | 115 | 6 source_checked (JCPAA to ANAO/PBO, PJCIS to Home Affairs), 109 ai_extracted |
| authority_committee.csv | 111 | 2 source_checked (JCPAA to PGPA Act), 109 ai_extracted (`inferred`) |
| sources.csv | 13 | |

Committees covered in each Parliament:
- Senate legislation and references committees for Economics; Environment and Communications; Finance and Public Administration; Foreign Affairs, Defence and Trade; Rural and Regional Affairs and Transport; Education and Employment; Legal and Constitutional Affairs.
- Community Affairs Legislation only, added because ARPANSA sits in the Health portfolio.
- The Senate Scrutiny of Bills, Scrutiny of Delegated Legislation and Selection of Bills committees.
- Five House general purpose standing committees.
- Seven joint committees: JCPAA, Public Works, PJCIS and PJCCFS (statutory); Treaties, FADT and Northern Australia (standing, appointed by resolution).

Select committees (47th Parliament only): the House Select Committee on Nuclear Energy and the Senate Select Committee on Energy Planning and Regulation in Australia. Their dates are `unknown`.

`relationship` values in committee_institution.csv: `estimates_allocation`, `statutory_oversight` and `subject_allocation`. These follow the batch brief, not the US `authorizing|appropriations|oversight` values. Whoever merges the batches must decide which set to use. No `inquiry` rows were written, because no inquiry records were fetched.

## What was checked

- **Checked against the Federal Register of Legislation** (EPUB text behind `/latest/text`), so these can be cited:
  - Public Accounts and Audit Committee Act 1951 ss 5 and 8.
  - Public Works Committee Act 1969 ss 5AA, 7, 17 and 18. The $15,000,000 threshold is in s 18(9).
  - Intelligence Services Act 2001 ss 28 and 29.
  - ASIC Act 2001 ss 241 and 243.
  - Parliamentary Service Act 1999 ss 64Q to 64XA.
- **Administering departments from the FRL API** (`api.prod.legislation.gov.au/v1/titles?$filter=name eq '...'&$expand=administeringDepartments`). I queried each master Act; the results are used in the authority_committee limitations. Notable results:
  - The NZEA Act 2024 is administered by DISR.
  - The NAIF Act 2016 and the NVES Act 2024 are administered by the Infrastructure department.
  - The Customs Act 1901 is administered by Home Affairs and DISR.
  - The CCA 2010 has five administering departments.
  - The FFSP Act 1997, the Snowy Hydro Corporatisation Act 1997 and the ARPANS Act 1998 returned no administering department.

## What could not be fetched

- **aph.gov.au and parlinfo.aph.gov.au return HTTP 403 to WebFetch.** The auto-mode permission classifier blocked a curl test with a browser user agent and a Wayback Machine fetch, so I did not retry them. As a result, none of these was read:
  - the Senate Standing Orders;
  - the 47th- and 48th-Parliament resolutions allocating portfolios to committees;
  - House SO 215;
  - the joint committee resolutions of appointment;
  - the select committee pages and estimates programs.
- One web search result summary said the Economics Legislation Committee examines the Treasury and Industry, Science and Resources portfolios. That is recorded as a lead only.

## Open questions for a human reviewer

1. **[P1]** Fetch the Senate resolution allocating departments and agencies to committees for the 48th Parliament (Journals of the Senate, July 2025) and the 47th (July 2022). Record the dates and Journals entries, then upgrade the `estimates_allocation` rows to `appropriations_allocation` / `formal_rule` with `source_checked`.
2. **[P1]** Check where the Infrastructure, Transport, Regional Development, Communications, Sport and the Arts portfolio sits. Environment and Communications versus Rural and Regional Affairs and Transport matters for NAIF, IA, NVES and DITRDCA. Also check the 47th-Parliament name ("... Communications and the Arts").
3. **[P1]** Check the names of the House general purpose standing committees in SO 215 for the 48th Parliament. The 48th records assume the 47th names: Economics; Industry, Science and Resources; Climate Change, Energy, Environment and Water; Regional Development, Infrastructure and Transport; Employment, Education and Training.
4. **[P1]** Find the estimates committee for these entities:
   - Offshore Infrastructure Regulator (NOPSEMA): Economics is assumed; Environment and Communications is possible.
   - Snowy Hydro Limited: no row was written.
   - NZEA: Economics is assumed because DISR administers its Act.
   - ANAO and PBO: Finance and Public Administration is assumed.
5. **[P2]** Get the select committees' exact names, resolution dates, reporting dates and terms of reference: the House Select Committee on Nuclear Energy and the Senate Select Committee on Energy Planning and Regulation in Australia. Also check whether 48th-Parliament select committees exist that are relevant to energy or industry policy. One lead is a Senate select committee on information integrity on climate change and energy, possibly 2025; I did not create a record for it because it is unverified.
6. **[P2]** Confirm the standing order numbers: SO 23 (Scrutiny of Delegated Legislation), SO 24 (Scrutiny of Bills), SO 24A (Selection of Bills), SO 25 (legislative and general purpose standing committees) and SO 26 (estimates).
7. **[P2]** Confirm that the Joint Standing Committee on Northern Australia was re-appointed in the 47th and 48th Parliaments, and record the appointment resolutions for JSCOT and JSCFADT.
8. **[P3]** Check for compilations of the Parliamentary Service Act 1999 later than 2019-03-01. The `latest/text` URL served the 2019 compilation. Also check whether the Public Works Committee Regulations set a threshold other than $15m.
9. **[P3]** For the 47th Parliament, check the portfolio placement of each entity before May 2025. The FRL administering-department data reflects the current Administrative Arrangements Order only. These entities were left out of the 47th rows: au_nzea, au_annpsr, au_asca, au_defence_odis and au_disr_oscr.
10. **[P3]** Bill-level committee activity (legislation_committee.csv) was not in scope for this batch. It needs Senate referral reports from the Selection of Bills Committee.

## Ids

- **Master ids used:** institutions as listed in committee_institution.csv; authorities as listed in authority_committee.csv.
- **Not used:**
  - au_cis_authority and au_crit_min_reserve_authority: their legal basis is unknown, so no committee can be inferred.
  - au_nel: a state law, outside the Commonwealth Parliament's committees.
  - au_adgsm: an instrument; its disallowability was not checked.
  - au_snowy_act_1997 and au_arpans_act_1998: no administering department was returned.
  - ASIC: not a master institution. The PJCCFS is recorded, but it has no institution rows.

## Verification

Adversarial verifier pass on 2026-12-20. Pre-edit copies of the files are in the verifier's session scratchpad, not in the repository.

**Re-fetched and confirmed**
- These Acts were re-fetched as EPUB text from legislation.gov.au, and the quoted text and membership numbers match the records:
  - Public Accounts and Audit Committee Act 1951: ss 5(1) and 5(2) (16 members: 6 Senate, 10 House); s 8(1)(a), (c) and (g).
  - Public Works Committee Act 1969: s 7(1) and 7(3) (9 members: 3 Senate, 6 House); s 17(1); the s 18 definition of threshold amount ($15,000,000 unless the regulations specify another amount).
  - Intelligence Services Act 2001: s 28(1) and (2) (13 members); s 29(1)(a), (b), (ba) and (baaa).
  - ASIC Act 2001: s 241(2) (10 members, 5 and 5, with the note that the committee was continued from the 1989 Act); s 243 duties.
  - Parliamentary Service Act 1999: s 64S(1) and s 64XA, in the 2019-03-01 compilation.
- FRL API administering departments were re-queried for 19 Acts and agree with the batch: NZEA Act (DISR); NAIF Act, NVES Act and IA Act (Infrastructure); OEI Act, CEFC Act, AEM Act and Fuel Security Act (DCCEEW); ANNPS Act and DTC Act (Defence); EFIC Act and EMDG Act (DFAT); SOCI Act (Home Affairs); FMIA Act (DISR and Treasury); IR&D Act (DISR); Customs Act (Home Affairs and DISR); FFSP Act (none returned).
- **New primary sources fetched**:
  - Administrative Arrangements Order of 13 October 2022, compilation 2024-07-29 (`au_aao_2022`). This is the 47th-Parliament portfolio structure.
  - Administrative Arrangements Order of 13 May 2025, compilation 2025-07-01 (`au_aao_2025`). This is the 48th-Parliament portfolio structure.

**Corrected**
1. **47th Senate Environment and Communications and Rural and Regional Affairs and Transport records** (aus47_sen_ec_leg, aus47_sen_ec_ref, aus47_sen_rrat_leg, aus47_sen_rrat_ref): the Infrastructure portfolio name used the 2025 name ("... Communications, Sport and the Arts"). The 2022 AAO names it "Infrastructure, Transport, Regional Development, Communications and the Arts", and Sport sat in Health and Aged Care. Corrected the text.
2. **All Senate legislation and references committee records**: added a verifier note that the portfolio names were checked against the AAO for that Parliament. The allocation of portfolios to committees remains unchecked.
3. **aus47_jnt_pjcis**: the 13-member figure comes from the 2026 compilation. The endnotes show s 28 was amended by No. 53, 2023 (assent 11 Aug 2023; Schedule 1 items commenced 12 Aug 2023), so the figure is now qualified as possibly not applying early in the 47th Parliament. The record stays source_checked for the current text.
4. **Select committees** (aus47_hor_select_nuclear, aus47_sen_sel_energy_planning): `effective_date` was 2022-07-26, the opening of the Parliament, which is not the appointment date. It is now `unknown`. Leads are recorded in the limitations:
   - Energy Planning and Regulation: established 2024-09-16 and chaired by Senator David Van (search summary only); final report released 2024-12-20 (secondary source fetched, `au_wattclarity_epra`).
   - Nuclear Energy: appointed 2024-10-10; inquiry into nuclear power generation in Australia; interim report February 2025; ceased at dissolution with no final report (search summaries only).
   - `valid_from` and `valid_to` stay `unknown` because the Journals and Votes and Proceedings were not checked.
5. **Notes added from the AAOs**:
   - committee_institution rows: au_naif, au_ia, au_ditrdca, au_oir, au_nzea (48th) and au_arpansa.
   - authority_committee rows: NAIF Act, IA Act, NVES Act (47th), OEI Act, NZEA Act (48th) and FMIA Act.

**Added** (4 authority_committee rows, `inferred`, ai_extracted)
- Both AAOs place the Snowy Hydro Corporatisation Act 1997 with DCCEEW and the ARPANS Act 1998 with Health; the FRL API had returned no department for either. Added:
  - au_snowy_act_1997 to aus47_sen_ec_leg and aus48_sen_ec_leg;
  - au_arpans_act_1998 to aus47_sen_ca_leg and aus48_sen_ca_leg.

**Deleted**
- authority_committee `au_nzea_act_2024, aus47_sen_econ_leg, 47`. It rested only on the current (2025) administering department. The NZEA Act is not in the 2022 AAO compilation of 2024-07-29, and the batch itself excluded au_nzea from the 47th rows because its 47th-Parliament portfolio was unknown.

**Not changed (still unverified)**
- All 93 estimates_allocation rows remain ai_extracted. aph.gov.au and parlinfo returned 403 again on this pass, and the Senate estimates page was re-tried.
- The House SO 215 names for the 48th Parliament are unconfirmed. A search lead says the House general purpose standing committees were appointed on 23 July 2025, but it did not name the Industry or Climate Change committees.

**Vocabulary and id checks**
- Passed: committee_kind, chamber, verification_status, conflict, jurisdiction_basis and source_type all use vocab values; every institution and authority id is a master id; every source_id resolves to sources.csv.
- YAML and both CSVs parse.
- committee_institution `relationship` values are still outside any vocab list (see P2 above).

**New open questions**
- **[P1]** Find the estimates committee for the Net Zero Economy Authority, and the portfolio that administered the NZEA Act between its commencement (late 2024) and the 13 May 2025 AAO.
- **[P2]** Find the estimates committee at which Snowy Hydro Limited appears (Environment and Communications versus Finance and Public Administration). No committee_institution row was written for it.
- **[P2]** Confirm the PJCIS membership in force from 2022-07-26 to 2023-08-11.

**Counts after verification**: committees 62 (8 source_checked); committee_institution 115 (6 source_checked); authority_committee 114 (2 source_checked); sources 16.
