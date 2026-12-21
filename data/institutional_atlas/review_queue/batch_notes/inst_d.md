# inst_d notes (2026-12-13)

Batch: innovation_workforce_regional (nsf, nsf_tip, doe_arpa_e, darpa, dol, dol_eta, arc, dra, nbrc),
evaluation_oversight (gao, cbo, jct, crs, doe_oig, doc_oig, tigta, dod_oig), subnational (3 category records).

Files: institutions.yml (20), institution_authority.csv (8), committee_institution.csv (68),
institution_program_role.csv (10), sources.csv (58).

## Method
- Statute text was fetched from govinfo (`govinfo.gov/link/uscode/...`). uscode.house.gov returned 404 for the section URLs tried.
- FY2026 amounts come from the enacted text of P.L. 119-37 (Div. C Legislative Branch, approved 2025-11-12),
  P.L. 119-74 (CJS / Energy-Water / Interior, approved 2026-01-23) and P.L. 119-75 (Consolidated Appropriations Act, 2026, approved 2026-02-03).
- House Rule X came from the House Manual for the 119th Congress (govinfo HMAN-119). Senate Rule XXV came from the 117th Congress print,
  the latest on rules.senate.gov. Paragraph letters: (c) Armed Services, (f) Commerce, (g) ENR, (h) EPW, (k) Governmental Affairs/HSGAC, (l) HELP, (n) Rules.
- dol.gov, ed.gov and dodig.mil returned 403. I did not work around the blocks, so claims that depend on those sites are marked ai_extracted.

## Status changes since 2025 (recorded)
- GAO: Gene Dodaro's term ended. Orice W. Brown has been Acting Comptroller General since 2025-12-30, per a GAO biography. No confirmed successor was found.
- NSF: an agency-wide "organizational realignment" reduced the number of management layers. TIP continues to operate (organization page updated 2026-12-11).
- ARPA-E: P.L. 119-74 appropriates $350M for FY2026, including $40M for program direction. The authorization of appropriations in 42 U.S.C. 16538(o) runs only through FY2025.
- DARPA: its site names the parent the "Department of War" (EO 14347). Its technical offices now include IPTO and MXO in place of the earlier I2O and MTO. The date of that change was not verified.
- DOE OIG: the semiannual report to 2026-03-31 is signed by an official "performing the duties of the IG", so there was no confirmed IG at that time.
- DOL/ETA: under 2025 interagency agreements, DOL administers Education's adult education and CTE programs. This is not source-checked.
- Regional commissions: FY2026 amounts are ARC $200M, DRA $32M and NBRC $42M, despite budget requests to eliminate DRA, NBRC and most other commissions.
  CRS says P.L. 119-103 extended ARC's authorization through FY2027.
- FY2027: no full-year appropriations had been enacted as of 2026-12-13. The CR in P.L. 119-103 ran to 2026-12-11. The House passed a further CR to 2027-03-19 on 2026-12-09.
  I could not confirm Senate passage or enactment, or whether funding lapsed.

## Open questions for reviewers
1. Congressional (Rule X, cl. 1(r)): House T&I jurisdiction over ARC/DRA/NBRC is inferred, because Rule X cl. 1(r) does not name regional development. Check the referral history (EDRA, P.L. 118-272).
   DRA is codified in title 7, so the Agriculture committees may also have jurisdiction. They are not recorded.
2. Congressional (IG Act): HOGR/HSGAC jurisdiction over the IG offices is inferred from the general clauses in the rules.
3. Congressional (JCT): the hswm00/ssfi00 rows use relationship `oversight` to stand for a statutory membership and reporting link. The vocabulary has no better value.
4. Legal (DARPA): DARPA's organic basis is DoD Directive 5134.10, which was not fetched. 10 U.S.C. 4001 is the Secretary's general R&D authority.
5. Legal (IG removals): 5 U.S.C. 403(b) requires 30 days' written notice to Congress before an IG is removed. The January 2025 IG removals and any litigation are not recorded.
   Current leadership of DOC OIG, TIGTA and DoD OIG is unverified. DoD OIG dates conflict between snippets: confirmation in December 2025 versus taking office on 2026-06-03.
6. Fiscal: DARPA's FY2026 figure ($4.322bn) comes from the agency website, not from the line in P.L. 119-75 Div. A.
   The TIP-specific FY2026 amount and the SEP appropriation are set in the explanatory statement, which was not checked.
7. NEVI: a secondary source says the Consolidated Appropriations Act, 2026 moved about $503.8M of unobligated NEVI formula funds to other highway programs.
   Sources disagree on the number of states affected (28 vs 30), and the amount was not found by name in the P.L. 119-75 text. This needs a check before any program record uses it.
8. CRS: the 2025 dispute over Library of Congress leadership and its effect on CRS (Director Karen Donfried per secondary sources) was not verified.

## Proposed new ids (not used in crosswalks)
- Authorities: `gao_act_31usc7` (31 U.S.C. ch. 7), `cba_1974_cbo` (2 U.S.C. 601-603, 653), `irc_8001_8023_jct`, `lra_1946_crs` (2 U.S.C. 166),
  `ig_act_5usc4` (5 U.S.C. 401-424), `ica_1974_impoundment` (2 U.S.C. 682-688; GAO role), `ardact_1965` (40 U.S.C. 14101 et seq.),
  `dra_act_2000` (7 U.S.C. 2009aa et seq.), `regional_commissions_40usc15301`, `epca_sep_42usc6321`, `purpa_111_2621`, `ssbci_12usc5701`,
  `national_apprenticeship_act` (29 U.S.C. 50).
- Institutions: `state_transportation_departments` (subnational category). State DOTs administer NEVI formula funds, which the three current categories do not cover.
  `nsb` (National Science Board), if board-level decisions need to be shown separately.

## Coverage gaps
- Staffing is not recorded for any institution. Unknown is not zero.
- No institution_evidence or program crosswalks were drafted beyond the 10 role rows. GAO and IG oversight-body roles for individual programs are left to the program agents.
- Account symbols are recorded only where confirmed in the repository (ARPA-E 089-0337). The other account_ids were left out rather than guessed.

## Verification

Fact-check pass on 2026-12-13. Primary texts fetched: govinfo HTML of P.L. 119-37, 119-74, 119-75 and 119-103; U.S. Code sections on govinfo; House Manual 119 (Rule X); the Senate Rules print (Rule XXV); the Federal Register API; the GAO biography PDF; the DOE OIG SAR PDF; nsf.gov and darpa.mil pages; and CRS R45997. The web-search budget ran out partway through, so the post-2026-12-11 CR status could not be searched.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | NSF FY2026: R&RA $7,176,500,000; STEM Ed $938,250,000; MREFC $251,000,000; AOAM $355,000,000; NSB $5,090,000 (P.L. 119-74 Div. A, approved 2026-01-23) | confirmed | P.L. 119-74 text |
| 2 | ARPA-E FY2026 $350,000,000, of which $40,000,000 for program direction (Div. B) | confirmed | P.L. 119-74 text |
| 3 | ARPA-E authorization of appropriations runs FY2021-FY2025 only; Director is PAS (42 U.S.C. 16538(d), (o)(2)) | confirmed | 42 U.S.C. 16538 (govinfo) |
| 4 | ARC $200M, DRA $32M, NBRC $42M FY2026 (Div. B) | confirmed | P.L. 119-74 text |
| 5 | P.L. 119-103 extended ARC's authorization "through FY2027" | conflict: corrected and flagged. Sec. 3102 substitutes 2027 for 2026 in 40 U.S.C. 14703/14704 only "during the extension period" (2026-10-01 to 2026-12-11). CRS R45997 says "through FY2027". Both are kept in the arc status_note, and `conflict: conflict_flagged` is set. The authorization status after 2026-12-11 is unknown; govinfo publishes public-law texts only through P.L. 119-112 (approved 2026-09-25). | P.L. 119-103 secs. 3101-3102; 40 U.S.C. 14704; CRS R45997 |
| 6 | The FY2026 and FY2027 requests proposed eliminating DRA and NBRC | confirmed (CRS). The dra and nbrc status notes now cite CRS instead of "secondary". | CRS R45997 |
| 7 | GAO: Orice W. Brown has been Acting CG since 2025-12-30, succeeding Dodaro, until a successor is confirmed | confirmed. No successor search was possible because the search budget was exhausted. | GAO biography PDF |
| 8 | GAO $811,894,000 (+$35,424,000 offsetting payments); CBO $74,750,000; CRS $136,080,000; JCT $14,000,000 (P.L. 119-37 Div. C, approved 2025-11-12) | confirmed | P.L. 119-37 text |
| 9 | ETA TES $3,981,588,000 (state WIOA $2,919,332,000); Job Corps $1,760,155,000 ($1,603,325,000 ops; $123,000,000 construction); TIGTA $165,000,000 (Div. E); DoD OIG $517,599,000 (Div. A); P.L. 119-75 approved 2026-02-03 | confirmed | P.L. 119-75 text |
| 10 | DOE OIG $90,000,000 (Div. B); DOC OIG $48,000,000 (Div. A) | confirmed | P.L. 119-74 text |
| 11 | DOE OIG SAR DOE-IG-0089: 27 audit/inspection reports; signed by the AIG for Management "Performing the Duties of the Inspector General" | confirmed (signer: Sarah Nelson) | DOE OIG SAR PDF |
| 12 | DARPA FY2026 enacted $4.322bn and FY2027 request $5.039bn; six offices including IPTO and MXO; "Department of War" | confirmed on the agency page. The page footer still shows the old I2O/MTO labels; noted in limitations. The record stays ai_extracted because DoDD 5134.10 was not fetched. | darpa.mil/about |
| 13 | EO 14347 (signed 2025-09-05, 90 FR 43893); EO 14278 (signed 2025-04-23, 90 FR 17525) | confirmed | Federal Register API |
| 14 | IG removal requires written reasons to both Houses 30 days before (5 U.S.C. 403(b)); TIGTA established by 5 U.S.C. 402(a)(2)(B) | confirmed | 5 U.S.C. 402, 403 (govinfo 2025 ed.) |
| 15 | TIP established by CHIPS sec. 10381 (42 U.S.C. 19101), 2022-08-09; NSF realignment text and eight directorates | confirmed | 42 U.S.C. 19101; nsf.gov directorates page (updated 2026-12-11) |
| 16 | House Rule X cites: 1(p)(1), 1(p)(10), 1(c)(11), 1(e)(6) and (15), 1(k)(4), 4(b)(1), 1(n)(4), (6) and (12). T&I 1(r) has no regional-development item, so those rows are correctly ai_extracted. | confirmed | HMAN-119 |
| 17 | Senate Rule XXV cites: 1(c)(1) item 5, 1(f)(1) item 15, 1(g)(1) item 5, 1(h)(1) item 14, 1(k)(1) item 10, 1(k)(2)(A), 1(l)(1) items 1 and 12, 1(n)(1) item 13 | confirmed (117th print) | rules.senate.gov PDF |
| 18 | 26 U.S.C. 8021(e) (JCT review of GAO IRS-investigation requests); 16 U.S.C. 2602(17); 12 U.S.C. 5703(b)(1) designated state agency; 7 U.S.C. 2009aa-1; 40 U.S.C. 15301; 31 U.S.C. 703(a) | confirmed | govinfo U.S. Code |
| 19 | DOL/ETA administering Education AEFLA and Perkins programs under 2025 interagency agreements | unverifiable (dol.gov and ed.gov blocked; no search budget). Left ai_extracted. | none |
| 20 | Status of FY2027 funding after the 2026-12-11 CR expiry | unverifiable. The hedged wording is kept. | none |

Structural checks:
- YAML parses with 20 institutions.
- CSV headers match DATA_DICTIONARY 3 and 1.2.
- All institution_type, functional_group, operational_status, fiscal_measure, international_functions, relation, role, verification_status, conflict and source_type values are in vocab.yml.
- All institution, parent and authority ids are in ids.yml.
- All committee ids are in committees_api.csv, and the subcommittee codes match their names.
- Every source_id is defined and used.
- `US-NSF-ENGINES` is not an IPS record but is listed in ids.yml atlas_programs, so it is OK.
- Note: the P.L. 119-103 citation in the arc record is given by URL in text because no new source row was added. The merge step should add a `pl_119_103` source row.
