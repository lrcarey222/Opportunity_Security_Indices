# inst_c notes (2026-12-13)

Batch: public_finance (exim, dfc, ustda, sba, treasury_irs, treasury_otp, ffb, usda_rus) and
infrastructure_regulation_deployment (ferc, nrc, epa, dot, dot_fhwa, dot_fta, dot_marad, joint_office, permitting_council, tva).

Statute text was read from the OLRC US Code HTML title downloads (prelim release point P.L. 119-154, 2026-12-02), so
amendments by P.L. 119-60 (FY2026 NDAA) are included. ferc.gov, nrc.gov and tva.com returned HTTP 403 to automated
fetches; facts from those sites are search-summary leads only. The shared web-search budget ran out before EPA staffing,
GGRF litigation, MARAD Maritime Action Plan status and RUS New ERA status could be checked.

## Status changes since 2025 (headline)

- **EXIM charter and CTEP expire 2026-12-31** (12 U.S.C. 635f, 635(l)(3)(C)). The exposure cap is $135 billion through FY2027 (635e).
  S. 3772 (to 2036) sits in Senate Banking. A House Financial Services minority release (2026-12-09) says a five-year
  extension is in the FY2027 NDAA agreement, but that NDAA was not enacted as of 2026-12-13. **Recheck after 2026-12-31.**
- **DFC reauthorized** by P.L. 119-60 (2025-12-18): MCL $205 billion (from $60 billion); sunset 2031-12-31; a $5 billion
  equity revolving account authorized FY2026-2031; equity up to 40 percent per project and 35 percent of exposure; new
  advancing-income and high-income tiers; the 20 wealthiest countries are barred except Five Eyes and energy, critical
  minerals and ICT sectors; high-income support is capped at 10 percent of MCL.
- **DFC domestic role**: EO 14241 sec. 6 delegated DPA 301-303 to the DFC CEO for domestic mineral production loans.
- **EXIM Project Vault**: up to $10 billion direct loan approved 2026-02-02; EO 14415 sec. 6 refers to it.
- **IRS**: Commissioner vacant. A non-statutory CEO (Bisignano) has run the IRS since October 2025, and the IRS said on
  2026-03-13 (IR-2026-36) that the acting Commissioner's FVRA service had expired (no end date given). TIGTA counts a net 28 percent staffing decrease from January 2025 to January 2026.
- **TVA**: the board lost quorum in April 2025 after removals and regained it on 2025-12-18. Two departures at end-2026 put
  quorum at risk.
- **NRC**: EO 14300 reform and reorganization. A commissioner was removed in June 2025 despite the 5841(e) for-cause clause.
- **Joint Office**: staff reportedly cut from 50 to 17. P.L. 119-75 transferred $75 million of its NEVI set-aside.
- **EPA**: the endangerment finding rescission was published 2026-02-18 (FR 2026-03157). ORD was reportedly eliminated.
- **SBA**: reorganized in 2025 (about 43 percent cut planned; later reported as over 50 percent) and again in 2026.
- **RUS**: Rural Development relocation announced 2026-06-17 and then paused or stayed by a court. Current status unknown.

## Open questions for reviewers

1. (legal) EXIM: if the charter lapses on 2026-12-31, confirm the enacted vehicle and date of any extension and of the CTEP
   sunset, and whether the 635e cap (FY2020-FY2027) was changed.
2. (legal) DFC: the statute still names the USAID Administrator as a board member (22 U.S.C. 9613(b)(2)(B)(i)(II)). Who
   sits in that seat after USAID's 2025 absorption into State?
3. (legal) Removal protection: FERC (42 U.S.C. 7171(b)) and NRC (5841(e)) have for-cause clauses, while TVA (831a) has
   none. Record the outcome of the 2025-2026 Supreme Court removal-power litigation (Trump v. Slaughter and related
   cases), which was not checked here.
4. (subject) FERC roster: confirm whether LaCerte (term reported to end 2026-06-30) is serving as a holdover.
5. (subject) NRC roster as of December 2026 and the RIF totals (GAO-26-108737 not read).
6. (congressional) committee_institution rows are all ai_extracted from recall of Rule X and Rule XXV. Check in particular:
   FFB authorizing committee; House jurisdiction over TVA (T&I vs Energy and Commerce); Permitting Council (HSGAC,
   House Natural Resources or Oversight?) and its appropriations placement (FSGG assumed); Senate FTA (Banking).
7. (fiscal) The FY2026 appropriations act numbers came from CRS: EXIM admin $125.0 million, programs $20.0 million, OIG
   $8.86 million; USTDA $87 million (P.L. 119-75). Confirm the act and public law for EXIM (P.L. 119-75 is assumed to be the
   NSRP/SFOPS vehicle, which is not confirmed).
8. (subject) The IRS CEO role is administrative and absent from 26 U.S.C. 7803. Record it as a decision authority or as status only?
9. (subject) OTP: confirm the Treasury Order that assigns tax policy to an Assistant Secretary (TO 101-05), and the current holder.

## Proposed new ids (not used in crosswalks)

- institutions: `usda` (Department of Agriculture, parent of usda_rus; parent_id left null meanwhile), `usda_rd` (Rural
  Development mission area), `gsa` (PAM code GSA appears in interventions_curated.csv, but GSA is not in the master list),
  `treasury_irs_cc` (IRS Office of Chief Counsel, a co-author of tax guidance), `exim_oig`, `tva_oig`.
- authorities: `rea_1936` (Rural Electrification Act, 7 U.S.C. 901 et seq.), `tva_act_1933` (16 U.S.C. 831 et seq.),
  `era_1974_nrc` (Energy Reorganization Act 1974 sec. 201, 42 U.S.C. 5841), `reorg_plan_3_1970`, `fpa_nga_7` (Natural Gas
  Act sec. 7 certificates, 15 U.S.C. 717f), `merchant_marine_title_xi` (46 U.S.C. ch. 537), `iija_divj_joint_office`
  (Joint Office establishment), `small_business_act_organic` (15 U.S.C. 633), `irc_7801_7803` (IRS administration).
- programs: `US-EXIM-MMIA` (Make More in America), `US-DFC-DPA-MINERALS` (DFC DPA Title III domestic minerals lending
  under EO 14241), `US-FAST41-DASHBOARD`.

## Crosswalk caveats

- `joint_office` to `iija_nevi_formula` uses relation `consulted_party` as the nearest vocabulary value. The statute
  assigns technical-assistance and data functions, not a consultation requirement. A reviewer may prefer to drop the row
  or add an `implementing_support` relation.
- `treasury_otp` to `irc_*` rows use `regulator` to mean the guidance-drafting office. The decision maker in statute is
  "the Secretary" (treasury, owned by another batch).
- The 24 tax program roles (IRS administrator, OTP policymaker) are generic and ai_extracted. Credit-specific DOE roles
  (48C, 45V, 45U) belong to the DOE and tax batches.
- external_ids: DFC `pam_code: DOS_DFC` is a misnomer, because DFC is not part of the Department of State. PAM code `TREASURY`
  (Treasury-wide) was not assigned to treasury_irs or treasury_otp. PAM `DOE_GDO;FERC` and `CONGRESS;FERC` map to ferc.

## Coverage gaps

- No staffing for EXIM, DFC, USTDA, FFB, RUS, FERC, NRC, EPA, DOT modes, Permitting Council or TVA.
- Budget figures recorded only for EXIM (FY2026 admin and program limits) and USTDA (FY2026).
- DOT, FHWA, FTA and MARAD leadership and 2025-2026 reorganizations were not checked. The MARAD Title XI and Maritime Action Plan status is unknown.
- EPA: GGRF and Solar for All termination litigation and EPA headcount were not checked (search budget exhausted).
- No institution_evidence rows were written.

## Verification (2026-12-13, fact-check pass)

Method: primary texts re-read from the cached OLRC/GovInfo statute files and the enacted public laws (P.L. 119-60, P.L. 119-75, P.L. 117-58),
with fresh fetches of the OLRC current text (through P.L. 119-154), the Federal Register API, CRS IF10017 (PDF), CRS R48996
(EveryCRSReport mirror), the TIGTA PDF, and IRS, DFC, EXIM, SBA and HFSC releases. The shared web-search budget was exhausted, so
claims that needed open search (rosters, quorum dates, litigation) could not be checked. ferc.gov and tva.com still return HTTP 403.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | EXIM charter ends at close of business 2026-12-31 (12 U.S.C. 635f) | confirmed (still in OLRC text current through P.L. 119-154, 2026-12-02) | uscode.house.gov/us/usc/t12/s635f |
| 2 | EXIM exposure cap $135,000,000,000 for each of FY2020-FY2027; freeze at a 2 percent default rate (635e(a)) | confirmed | 12 U.S.C. 635e |
| 3 | EXIM temporary Board after 120 days without a quorum (USTR, Treasury, Commerce plus sitting directors) | confirmed; citation 635a(c)(6) added | 12 U.S.C. 635a(c)(6) |
| 4 | EXIM reauthorization in the FY2027 NDAA (five years) | unverifiable whether enacted between 2026-12-02 and 2026-12-13; the HFSC minority release describes an agreement only, with no expiry date and no passage stated. Recheck after 2026-12-31. | HFSC Democrats release 2026-12-09 |
| 5 | EXIM FY2026: admin $125.0M, program $20.0M, OIG $8.86M; vehicle assumed to be P.L. 119-75 | confirmed and re-sourced to the enacted text (P.L. 119-75 div. F, title VI, 140 Stat. 534-535). The $20M is credit subsidy budget authority, not loan principal. Open question 7 is answered. | P.L. 119-75 |
| 6 | EXIM Project Vault: board approved a direct loan of up to $10B on 2026-02-02, "the largest in EXIM history" | corrected: the amount and date are confirmed, but the EXIM release does not say "largest". CRS IF10017 calls it a record, and the history entry now says so. | exim.gov/news/project-vault; CRS IF10017 (2026-03-13) |
| 7 | EXIM board roster (Jovanovic, Burrows acting First VP, Bachus), FY2025 exposure $34.8B and authorizations $8.7B, staff approval below $25M | confirmed as stated by CRS (March 2026) | CRS IF10017 |
| 8 | DFC MCL $205,000,000,000 (sec. 8753), sunset 2031-12-31 (sec. 8744), $5B equity account FY2026-2031, equity 40 percent per project (from 30) and 35 percent total, high-income cap of 10 percent of MCL and 25 percent per project, wealthy-country bar with Five Eyes exclusion and energy/minerals/ICT exceptions, seven countries of concern | confirmed against P.L. 119-60 div. H title LXXXVII; section range corrected to 8701-8758 | P.L. 119-60; OLRC 22 U.S.C. 9621, 9633 |
| 9 | DFC Board still includes the USAID Administrator (9613(b)(2)(B)(i)(II)); Chief Strategic Officer added | confirmed in the current OLRC text. P.L. 119-60 sec. 8722 changed only the nominee list size (5 to 3) and added Sunshine Act and hearing rules. Who fills the USAID seat remains open. | OLRC 22 U.S.C. 9613 |
| 10 | DFC CEO Ben Black; reauthorization signed 2025-12-18 | confirmed | DFC release 2025-12-18 |
| 11 | EO 14241 sec. 6 delegates DPA 301-303 to the DFC CEO | confirmed; wording corrected from "loan authority" to sections 301-303 authorities, which cover guarantees, loans and section 303 measures | EO 14241 text (FR 2025-05212) |
| 12 | USTDA FY2026 $87,000,000 under P.L. 119-75 | confirmed in the enacted text (div. F, title VI; available to 2027-09-30); budget source changed to pl_119_75 | P.L. 119-75 |
| 13 | IRS: Bessent's FVRA acting service "ended 2026-03-13" | corrected: IR-2026-36 (2026-03-13) says the service had expired but gives no date. The CEO role is confirmed; its 2025-10-06 start date is unverifiable here. | IRS IR-2026-36 |
| 14 | TIGTA: 31,273 departures (about 30 percent), about 2,000 hired, net 28 percent decrease | confirmed | TIGTA 2026-IE-R009 PDF |
| 15 | RUS Administrator appointed by the President without Senate confirmation; Under Secretary for RD confirmed by the Senate | confirmed | 7 U.S.C. 6942(b)(1), 6941(b) |
| 16 | NRC terms of 5 years beginning July 1, at most 3 members from one party, removal for cause (5841(e)); FERC for-cause removal (7171(b)(1)) | confirmed | 42 U.S.C. 5841, 7171 |
| 17 | EO dates: 14300 signed 2025-05-23, 14269 signed 2025-04-09, 14318 signed 2025-07-23, 14241 signed 2025-03-20 | confirmed | Federal Register API |
| 18 | EPA endangerment-finding rescission, FR doc. 2026-03157, published 2026-02-18 | confirmed; added 91 FR 7686 and the effective date 2026-04-20 | Federal Register API |
| 19 | Permitting Council: Executive Director appointed by the President (no Senate consent); FAST-41 sunset repealed by P.L. 117-58 sec. 70801(h) | confirmed | 42 U.S.C. 4370m-1(b)(1); P.L. 117-58 text |
| 20 | Joint Office: $75M transfer under P.L. 119-75; staff cut from 50 to 17; no updates since 2025-01-17 | confirmed, with the wording made precise: the $75M of FY2022 IIJA Joint Office amounts was redirected to FHWA Highway Infrastructure Programs (div. D, title I). CRS attributes the staffing figure to GAO-25-106992. Effective date set to 2026-02-03. | P.L. 119-75; CRS R48996 |
| 21 | SBA 2025 reorganization: 43 percent, about 2,700 of about 6,500 positions, release 25-38 dated 2025-03-21 | confirmed. The over-50-percent figure and release 26-57 (2026-06-05) are unverifiable; the 2026 URL returns 404 on legacy.sba.gov. | SBA release 25-38 |
| 22 | TVA quorum lost April 2025 and restored 2025-12-18; FERC roster (Swett chair since 2025-10-23; LaCerte term) | unverifiable (HTTP 403, no search budget). The FERC and TVA records are downgraded from source_checked to ai_extracted, because their headline current-status facts rest only on search summaries. | none |
| 23 | NRC commissioner Hanson removed June 2025; NRC reorganization in mid-2026 | unverifiable (no search budget) | none |

Structural checks: institutions.yml parses; the CSV headers match DATA_DICTIONARY sections 1.2 and 3; every institution_type, functional_group,
operational_status, international_function, fiscal_measure, verification_status, relation and role value is in vocab.yml; every
committee_id is in committees_api.csv; every institution_id, authority_id and program_id is in ids.yml or the IPS us_pilot records. Every
source_id resolves in sources.csv; a `pl_119_75` source row was added because the EXIM, USTDA and Joint Office records now cite it.
Fixed: the unquoted `fedspend_toptier` values 083, 068 and 069 are now quoted strings, consistent with '020' and '012', so the leading
zero cannot be lost. No conflicts were flagged: no fetched source contradicted another.
