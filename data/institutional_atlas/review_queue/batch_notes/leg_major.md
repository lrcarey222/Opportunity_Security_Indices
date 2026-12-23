# leg_major staging batch: notes for reviewers (2026-12-13)

Generator (scratch, not in repo): builds `legislation.yml` (14 bills, 150 provisions), `provision_authority.csv` (117 rows),
`legislation_committee.csv` (99 rows) and `sources.csv` (28 sources). Enrolled public-law HTML for all 11 enacted laws was
downloaded from govinfo on 2026-12-13 and the cited sections were read. Provisions are `source_checked` (91) only where the
recorded heading, amounts and dates were read in that text; 59 are `ai_extracted` (summary details partly from recall,
or section only located). All `legislation_committee.csv` rows are `ai_extracted` because they are copied from the
repository BILLSTATUS table rather than re-fetched.

## Status changes since 2025 recorded here
- P.L. 119-21 sec. 70501-70504: 25E, 30D and 45W end for vehicles acquired after 2025-09-30; 30C ends for property placed in service after 2026-06-30 (all now past).
- sec. 70512/70513: 45Y/48E do not apply to wind and solar placed in service after 2027-12-31 (for projects starting construction more than 12 months after 2025-07-04); prohibited-foreign-entity "material assistance" rules from 2026; 48E domestic content percentages raised.
- sec. 70514: 45X wind components end after 2027; critical minerals phase out 2031-2033; metallurgical coal added (ends after 2029); FEOC rules.
- sec. 70511: 45V begin-construction deadline moved to 2028-01-01. sec. 70515: no 48C reallocation top-ups. sec. 70308: 48D raised to 35 percent (construction must still begin before 2027).
- sec. 50402: IRA 50142 (ATVM appropriation) repealed; unobligated balances of IRA 50123, 50141, 50144, 50145, 50151-50153, 50161 rescinded. IRA 50143 and 50173 are NOT rescinded by this text.
- sec. 50403: EPAct sec. 1706 rewritten ("energy dominance financing"), $1bn new appropriation, commitment authority extended to 2028.
- sec. 20004(a)(40), (b), (c), (d): $2bn NDS, $3.3bn and $5bn Industrial Base Fund, $500m OSC credit subsidy (up to $100bn principal) for critical minerals. sec. 30004: $1bn DPA.
- sec. 60002: GGRF (CAA sec. 134) repealed; sec. 60001 rescinds CAA sec. 132 balances.
- DFC: BUILD Act sunset (originally 2025-10-05) now 2031-12-31 per P.L. 119-60 div. H sec. 8744 (read only on the LII mirror of 22 U.S.C. 9624).

## Open questions (legal / congressional / fiscal)
1. EXIM charter (12 U.S.C. 635f) ends 2026-12-31 under P.L. 116-94 sec. 401. The LII mirror lists no later amendment; uscode.house.gov returned errors and web search was unavailable (session search budget exhausted). Status after 2026-12-13 is UNKNOWN: confirm whether an extension was enacted (e.g. in a continuing resolution or reauthorisation bill).
2. Confirm P.L. 119-60 (FY2026 NDAA) div. H sec. 8744 from the enrolled text; check whether it also changed DFC maximum contingent liability (BUILD sec. 1433, recorded as $60bn, ai_extracted).
3. hr4521-117 passed both chambers in differing versions; vocab `legislative_statuses` has no value for that. Recorded as `passed_one_chamber` with a status_note. Consider adding `passed_both_not_enacted`.
4. Provision id convention: Division J appropriations paragraphs are not sections. Used `hr3684-117:sJ-VIII-nevi` and `hr3684-117:sJ-III-doe`. Subsection suffixes used: `:s102a`, `:s20004a40`, `:s50402b`, `:s70512a` etc. Please confirm.
5. OBBBA sec. 30004 appropriates for the DPA generally; mapped to `dpa_title_iii` with a limitation. Review.
6. Energy Act of 2020 sec. 2001 (HALEU program) mapped to `ira_50173_haleu` because ids.yml has no separate authority id; propose `ea2020_2001_haleu`.
7. sec. 6418(g)(5) (OBBBA 70512(h)) credit list was mapped from clause numbers by recall; needs legal check.
8. ADVANCE Act sec. 301 (foreign ownership) scope recorded from recall; relationship to AEA sec. 103d/104d needs legal review.
9. `legislation_committee.csv`: activities case-normalised (e.g. "Referred To" -> "Referred to"); one BILLSTATUS row for hr1-119/hsbu00 has activity "Unknown" (kept as is).
10. Rescinded amounts under OBBBA secs. 50402, 60001, 60002, 40010, 40011 are not stated in the act; CBO or Treasury figures not recorded.

## Proposed new ids (not used in crosswalks)
- authority `dod_industrial_base_fund_10usc4817` (Industrial Base Fund; OBBBA 20004(b)-(c)).
- authority `ea2020_2001_haleu`; authority `fpa_216_nietc` is covered by `fpa_216_siting` (no new id needed).
- authority `irc_7701_pfe_definitions` (prohibited foreign entity definitions, sec. 7701(a)(51)-(52)), currently mapped as `conditions` on irc_45x/irc_48e.
- authority `caa_134_ggrf` (GGRF, repealed) and `ira_22004_new_era` (USDA rural electric cooperatives) for completeness.
- authority `ecra_1758_emerging_tech` optional (currently under `ecra_2018`).

## Coverage gaps
- IIJA Division J per-proviso DOE amounts not transcribed (see prog_doe staging). IRA 50121/50122 (home rebates), 13301-13304 (building credits) and most OBBBA non-energy titles not mapped.
- S. 4753, S. 1260 and H.R. 4521 provisions: only S. 4753 has four provision stubs (ai_extracted, proposal only, no provision_authority rows). USICA/COMPETES provisions not mapped.
- No CBO/JCT score estimates recorded; RMI tax-expenditure estimates are linked only via rmi_provision_ids.
- P.L. 119-60 (DFC reauthorisation) and any FY2026 EXIM action are outside this batch's bill list but affect hr302-115 and hr1865-116 status.

## Verification (fact-check pass, 2026-12-13)

Structural: `legislation.yml` parses (14 bills, 150 provisions, no duplicate ids, no keys outside the data dictionary);
CSV headers match the dictionary plus provenance columns; every effect, financial_form, fiscal_measure, verification
status, conflict value, source_type, instrument, sector and tech is in vocab / config; every institution and authority id
is in `_staging/ids.yml`; every committee id is in `committees_api.csv`; every source_id is in `sources.csv`. No errors.

Primary sources: govinfo enrolled HTML (PLAW-117publ58, -117publ167, -117publ169, -118publ5, -118publ67, -115publ232,
-116publ94, fetched 2026-12-13) and the govinfo PLAW bulk text for the 119th Congress (P.L. 119-1 to 119-153,
generated 2026-12-10). Web search was unavailable (shared budget exhausted); LII used only as a cross-check.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | hr302-115:s1433 DFC max contingent liability $60bn | corrected: amended to $205bn by P.L. 119-60 div. H sec. 8753 (2025-12-18); summary and status_note updated, amount_usd kept as the as-enacted value | P.L. 119-60 enrolled text; LII 22 U.S.C. 9633 note |
| 2 | hr302-115:s1424 DFC sunset moved to 2031-12-31 by P.L. 119-60 sec. 8744 | confirmed in enrolled text; raised to source_checked (open question 2 resolved) | P.L. 119-60 sec. 8744, 139 Stat. 1963 |
| 3 | hr1865-116:s401 EXIM charter ends 2026-12-31; no later extension | confirmed through P.L. 119-153 (2026-12-02): no public law amends 12 U.S.C. 635f; P.L. 119-75 (FY2026 approps) funds EXIM but does not extend the charter. Enactments after 2026-12-02 unverifiable | 119th PLAW bulk; LII 12 U.S.C. 635f |
| 4 | hr1-119:s20004a40/b/c/d: $2bn NDS (a)(40), $3.3bn IBF grants/purchase commitments (b), $5bn IBF critical minerals (c), $500m DoD Credit Program Account (d), all to 2029-09-30 | confirmed | P.L. 119-21 sec. 20004 |
| 5 | hr1-119:s50402a/b: 50142 repealed; 50123, 50141, 50144, 50145, 50151-50153, 50161 rescinded; 50143/50173 not rescinded | confirmed | P.L. 119-21 sec. 50402 |
| 6 | hr1-119:s70512a: 45Y not for wind/solar placed in service after 2027-12-31; applicable year 2032 | confirmed | P.L. 119-21 sec. 70512(a) |
| 7 | hr1-119 short title "One Big Beautiful Bill Act" | corrected (note): enrolled act has no short title; the name is the House-passed short title in BILLSTATUS; limitation added | P.L. 119-21 text; bill_status.csv |
| 8 | hr5376-117:s60103 GGRF $27bn appropriated | confirmed ($7bn + $11.97bn + $8bn + $30m); raised to source_checked | P.L. 117-169 sec. 60103 |
| 9 | hr4346-117:s102c ITSI Fund $500m ($100m/yr FY2023-27) | confirmed; raised to source_checked | P.L. 117-167 sec. 102(c) |
| 10 | hr3684-117:s41002 ARDP $3.211bn authorized FY2022-27 | amount confirmed; effect corrected conditions -> amends (no provision_authority row affected) | P.L. 117-58 sec. 41002 |
| 11 | FRA secs. 251, 321, 322, 323 headings | confirmed (summaries still ai_extracted) | P.L. 118-5 |
| 12 | ADVANCE Act secs. 101, 201, 202, 206, 208, 301, 501, 505, 506 headings | confirmed (summaries still ai_extracted; sec. 301 scope still needs legal review) | P.L. 118-67 |
| 13 | FY2019 NDAA secs. 871, 1703, 1706, 1717, 1723, 1753, 1754, 1758, 1766 headings | confirmed (summaries still ai_extracted) | P.L. 115-232 |
| 14 | P.L. 116-94 div. I secs. 401, 402, 407 headings | confirmed | P.L. 116-94 |
| 15 | s4753-118 reported 2024-12-19 with S. Rept. 118-336, not enacted | confirmed against repository BILLSTATUS actions/reports (not re-fetched); left ai_extracted | bill_actions.csv, bill_reports.csv |

Remaining concerns: EXIM charter lapses 2026-12-31 unless extended in the next weeks (recheck); hr4521-117 passage dates
(2022-02-04, 2022-03-28) not in the local BILLSTATUS actions extract and unverified; `passed_one_chamber` understates its status
(vocab gap, open question 3); amounts recorded as `authorized` for the 48C allocation cap remain a vocab compromise.
