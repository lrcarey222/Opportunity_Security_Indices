# Batch inst_finance_energy: notes (2026-12-21)

## What was done

- 14 institution records: jp_jbic, jp_nexi, jp_dbj, jp_jfc, jp_gx_org, jp_jic, jp_jogmec, jp_nedo, jp_occto, jp_nra,
  jp_egc, jp_jaea, jp_numo, jp_aist. Field style copied from `data/institutional_atlas/aus/institutions.yml` (CEFC, EFA, ARC).
- 28 rows in `institution_authority.csv` (Australian header).
- `sources.csv`: 37 sources, all fetched this session.
- Every establishing Act was read in Japanese from e-Gov Laws API v2 (current revision, recorded in each source note).
  Amendment history comes from the e-Gov `law_revisions` endpoint (amending Act number, promulgation and enforcement
  dates). For the JOGMEC Act, the revision scheduled for 2027-03-15 (Act No. 94 of 2026) was compared line by line with
  the revision in force. The same was done for Electricity Business Act art. 28-40 (OCCTO), comparing the 2025-06-06
  revision with the 2026-12-02 revision.
- Financial positions recorded where an official figure was read: JBIC (investor presentation, Sept 2026), NEXI
  (annual report FY2025, profile page), DBJ (DBJ material to the MOF review group, 2025-12-22), JIC (company and
  performance pages), GX Promotion Organization (FY2025 business report), NEDO Green Innovation Fund (fund page), and
  FY2026 FILP plan lines for JBIC, DBJ, JOGMEC and OCCTO (MOF FILP Report 2026, Part IV pp. 48-50).
- Measures are kept apart and never added. FILP plan lines are funding ceilings (fiscal loans, industrial investment,
  government guarantees), not appropriations or spending. Capital is recorded as `historical_deployment` (cumulative
  paid-in capital). The GX guarantee frame (`保証枠` = credit fund x 10) is recorded as `remaining_authority` but is the
  total frame, not unused authority. Please review the measure choice.

## New facts worth flagging to other batches

- **Act No. 38 of 2026** (ESPA and JBIC Act amendment, promulgated 2026-06-17, in force 2026-09-18) adds "certified
  specified overseas business promotion operations" to JBIC (JBIC Act arts. 1(2), 11(ix), 13-4 to 13-6, 26-2(iii);
  ESPA arts. 85-3 to 85-7). The legislation/authorities batches should check that it is recorded.
- **Act No. 94 of 2026** (JOGMEC Act amendment, promulgated 2026-12-16; main provisions from 2027-03-15) restructures
  JOGMEC art. 11. It adds equity for overseas oil and gas transport (pipeline, rail, ship), overseas biofuel production,
  metal extraction from recycled resources (Recovery stage), and the whole CO2 capture, transport and storage chain. It
  also adds equity to acquire domestic offshore oil, gas and mineral rights, and grants to keep CCS chain businesses going
  (new art. 11(1)(vii-2), arts. 18-2 and 18-3). This was enacted but is not yet in force at as_of.
- **Act No. 92 of 2026** (designated waterways for crude oil transport, promulgated 2026-12-09) amends the JOGMEC Act
  from 2027-06-08 and 2028-04-01. Its content was not read.
- **Act No. 68 of 2026** (Electricity Business Act amendment, promulgated 2026-07-24) lets OCCTO lend to certified
  TSOs for backbone transmission and to certified large-scale generators (art. 28-40(1)(ix)-(x)). The FY2026 FILP plan
  gives OCCTO a new fiscal-loan line of JPY 54 billion.
- **Act No. 36 of 2025** (DBJ Act amendment, in force 2025-05-16): the current text sets the deadline for specified
  investment decisions at 31 March 2031 and for completing the operations at 31 March 2041.
- **JBIC Japan Strategic Investment Facility** (Japan-US Strategic Investment Initiative): the FY2026 FILP plan for JBIC
  is JPY 8,582.7 billion, against FY2025 initial JPY 1,468.0 billion and FY2025 revised JPY 5,553.0 billion. The US Atlas
  arrangement id `USJ-SII` exists for the initiative. The arrangements batch should link jp_jbic and jp_nexi to it.

## Could not fetch / not done

- The MOF FY2026 FILP plan tables (zt002.pdf, and the budget PDF p. 522) are AES-encrypted or have no text layer. Figures
  were taken from the FILP Report 2026 panels instead. JIC and JFC FILP lines were not extracted.
- The JOGMEC Integrated Report 2026 PDF download was truncated, so JOGMEC risk-money balances (equity and guarantee
  outstanding), oil stockpile volumes and rare-metal stockpile are not recorded.
- NEDO specified semiconductor (Post-5G) fund and ESPA fund balances: not fetched.
- GX Promotion Organization support decision PDFs (amounts): not opened. The source does not identify which budget lines
  funded the credit fund and the capital.
- meti.go.jp and enecho.meti.go.jp were not used.

## Open questions

- **P1.** Authority ids needed but missing from the master list: `jp_nra_act_2012` (NRA Establishment Act, Act No. 47 of
  2012), `jp_meti_establishment_act` (Act No. 99 of 1999; legal home of the EGC), `jp_aist_act_1999` (Act No. 203 of
  1999) and `jp_iaa_general_rules_act` (Act on General Rules for Incorporated Administrative Agencies, Act No. 103 of 1999;
  governs JOGMEC, NEDO, AIST and JAEA). Until these exist, jp_nra, jp_egc and jp_aist carry only partial
  mandate_authority_ids.
- **P1.** Several dates come from general knowledge and were not checked against an official source: valid_from for
  JFC (2008-10-01), JOGMEC (2004-02-29), NEDO (2003-10-01), OCCTO (2015-04-01), NRA (2012-09-19), EGC (2015-09-01),
  JAEA (2005-10-01), NUMO (2000-10-18) and AIST (2001-04-01), plus the INCJ predecessor of JIC. Each is stated in the
  record's limitations. The JFC record is ai_extracted for this reason.
- **P2.** Institution types to review: GX Promotion Organization (recorded as government_corporation; the vocabulary also
  allows interagency_body), NUMO (government_corporation, but it is an authorised corporation) and OCCTO
  (interagency_body, following the vocabulary note).
- **P2.** (Revised by the verifier.) DBJ material p. 8: the 繰入れ arrow (DBJ own account to the specified investment
  account) carries JPY 70 billion for FY2025, and JPY 140 billion appears as the FY2025 total (read as government JPY 70
  billion plus DBJ JPY 70 billion; layout reading). Only the government JPY 70 billion is recorded.
- **P2.** JIC paid-in capital to funds is recorded as outstanding_commitments, the closest measure. Review.
- **P3.** NEDO: the Green Innovation Fund's basis as a specified public-offering R&D fund (NEDO Act art. 16-3) is an
  inference; the fund page does not cite the article.
- **P3.** Board of Audit reports on JOGMEC risk money, the NEDO funds and the GX Promotion Organization would be
  candidates for the Evidence Base. None were read.

## Verification (adversarial verifier, 2026-12-22)

Verdict: **pass with corrections**. No invented records, no proposed or requested amounts recorded as enacted, no
program_appropriations rows in this batch. Re-fetched this session: all 14 Acts from the e-Gov API v2 (revision ids
match the source notes), the e-Gov revision lists for the JBIC, NEXI, DBJ, GX Promotion, JOGMEC and NEDO Acts, the JBIC
investor presentation (September 2026), the MOF FILP Report 2026 Part IV, the DBJ MOF review material (2025-12-22), the
GX Acceleration Agency FY2025 business report, FY2026 business plan, Japanese and English sites and news list, the NEXI
profile page and annual report FY2025, the JIC company and performance pages, the NEDO Green Innovation Fund page and the
MOF FY2026 budget page. About 45 claims were checked, including every yen figure, staffing count, law number, promulgation
and enforcement date, and the cited articles.

Confirmed: JBIC capital JPY 2,703bn, 795 staff, Governor AMAKAWA, USD 100.8bn loans and equity, USD 9.0bn guarantees,
JBIC Act arts. 1(2), 11(ix), 13-2, 13-4, 26-2, 35, 43-2; NEXI capital, 302 staff, JPY 16.2tn / 8.4tn and components; DBJ
profile figures, JPY 1,500.7bn decisions, Act No. 36 of 2025 deadlines; FILP FY2026 lines for JBIC (85,827), DBJ (7,150),
JOGMEC (1,048) and OCCTO (540) 億円; GX capital 245,000 + 1,660 百万円, guarantee and equity tables, staff quota 36, start
date 2024-07-01, capital 2,766.6億円, deep-tech JPY 200bn/5 years (government-wide); JIC 出資金 and fund table; NEDO GI
fund JPY 2,756.4bn and components; Electricity Business Act arts. 28-4, 28-13, 28-40 (items v-2 to v-4, ix-x, xi), 28-55,
66-2 to 66-13; NRA Act arts. 2-3, 5-7, 27; JAEA Act arts. 4, 17, 28; AIST Act arts. 3, 11, 13; Final Disposal Act arts.
34-35, 40, 53, 56, 58-59, 64, 67, 69; ICE Act arts. 80-84, 94-95, 110, 116, 119, 121-124; JOGMEC Act arts. 3 and 11
(items x-xiii, xix-xxviii, (2)); NEDO Act arts. 15, 16-3 to 16-6; all amending-Act numbers and dates in history entries.

Corrections made:
1. FY2026 FILP plan lines (JBIC, DBJ, JOGMEC, OCCTO): the researcher left Diet passage unchecked and dated them
   2026-03-31. The MOF page states the FY2026 budget was enacted on 2026-04-07 as the government draft (provisional
   budget enacted 2026-03-30). as_of set to 2026-04-07; source jp_mof_budget_fy2026_page added.
2. JBIC decision_authority: the art. 43-2(1) proviso was read in full; for certified specified overseas business promotion
   operations the competent ministers are the Prime Minister and the Minister of Finance.
3. DBJ: the FY2026 FILP total 7,150億円 is stated in the source (not computed); the 繰入れ/140bn reading corrected (see P2);
   crisis-response wording corrected - the DBJ Act sets a statutory duty (附則 art. 2-7), it does not state that DBJ is a
   designated financial institution; 附則 art. 2-20 is a duty to endeavour, not a hard disposal deadline; 附則 arts.
   2-8/2-9 added. Crosswalk row jp_dbj-jp_jfc_act reworded with a limitation.
4. GX organisation: official English name is "GX Acceleration Agency" (acronym GXA), per its English site; name changed
   (id unchanged). Art. 137 was read (METI to cooperate with the Minister of the Environment) and art. 118(2) (METI consults
   the Environment Minister on support standards) added; officer names dated to 31 March 2026 (president is part-time);
   the 2025-07-14 Terawatt Technology equity decision added; publisher name in sources updated.
5. EGC: the gas and heat functions were attributed to "METI Establishment Act supplementary provisions". The basis is
   Electricity Business Act art. 66-3 (EBA, Gas Business Act, Heat Supply Business Act, RE Act), with transitional powers in
   the supplementary provisions of Act No. 47 of 2015 (arts. 35, 57). Corrected; jp_re_special_measures_act_2011 added to
   mandate_authority_ids with a new crosswalk row.
6. JIC: art. 110(2) is a duty to endeavour to dispose by 31 March 2050; the company page field is 出資金, not 資本金; the INCJ
   former name was sourced to the company page, which does not mention INCJ - re-sourced to the ICE Act supplementary
   provisions with a note.
7. NEXI: "export credit insurance" corrected to "export insurance" (source wording).
8. Crosswalk jp_nra-jp_reactor_regulation_act downgraded to ai_extracted: the NRA Act does not name the Reactor Regulation
   Act.
9. Partial dates (2026-06, 2025-03, 2018-09, 2026-05) quoted as strings.

Not refuted but still open: the general-knowledge valid_from dates (agency sites for OCCTO, NRA, NUMO, AIST, JAEA, JOGMEC,
NEDO, EGC and JFC returned 403/404 or no date to the verifier); JOGMEC art. 11(1)(x) "on commission from the State" and
art. 19-2 not re-read; GX art. 111(1)(viii)(c) still truncated. FILP plan lines and the GX credit fund are recorded as
available_funding and the GX guarantee frame as remaining_authority - measure choices left for review (vocab
fiscal_measures lists FILP plan limits under authorized). Additional fact for other batches: the GX Promotion Act was also
amended by Act No. 30 of 2025 (Information-technology Promotion Act and Special Accounts Act amendment; enforced
2025-08-04).
