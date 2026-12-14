# Batch `accounts`: notes for reviewers (2026-12-13)

## What was built
- `appropriations_accounts.yml`: 98 accounts. 69 federal accounts from `program_map.csv` with scope in/adjacent (the `012-*` wildcard row PM0118 is a pattern, not an account, and is excluded), plus 29 accounts the Atlas needs (DFC 077-, EXIM 083-, DoD 097-0361/0362/4555, NSF 049-0100, USTR 011-0400, USTDA 011-1001, USITC 034-0100, BIS 013-0300, ITA 013-1250, CHIPS loan account 013-0521, IRS 020-0912/0913/0919/0921/0931, NRC 031-0200, FERC 089-0212).
- `program_appropriations.csv`: 28 rows for 10 programs. `program_budget_account.csv`: 14 rows.
- Primary sources fetched this session: FY2027 Budget Appendix PDF and FY2027 Public Budget Database (budget authority) from GovInfo; public-law XML from GovInfo bulk data (P.L. 119-21, 119-37, 119-60, 119-74, 119-75, 119-103; 117-167, 117-169).

## Source-id convention
- The FY2027 Budget Appendix is on GovInfo, so FY2027 was used rather than FY2026. Source ids are `omb_appx_fy2027_<agency>` rather than the `omb_appx_fy2026_<agency>` pattern in the brief. Proposed new id: `omb_pbd_fy2027_budauth`.

## Status changes since 2025 (from the documents read)
- FY2026 appropriations were enacted in four laws: P.L. 119-37 (2025-11-12; Agriculture, Leg Branch, MilCon-VA plus CR), P.L. 119-74 (2026-01-23; CJS, Energy-Water, Interior), P.L. 119-75 (2026-02-03; Defense, LHHS, THUD, FSGG, National Security-State), P.L. 119-86 (2026-04-30; Homeland).
- FY2027: CR P.L. 119-103 runs to **2026-12-11**. No later appropriations law is in the GovInfo bulk list (last-modified 2026-12-10, through P.L. 119-153 dated 2026-12-02). **FY2027 funding status after 2026-12-11 is unknown.**
- DPA: P.L. 119-103 sec. 2004 moved the DPA sec. 717(a) termination date from 2026-09-30 to **2026-12-11**. Whether it was extended again is unknown. Legal review is needed on which DPA authorities (including Title III) lapse under sec. 717.
- EXIM: no law extending the 12 U.S.C. 635f charter date (2026-12-31) was found in public laws through P.L. 119-153. Not confirmed from uscode.house.gov this session.
- DFC: the DFC Modernization and Reauthorization Act of 2025 (P.L. 119-60, Div. H, Title LXXXVII) sets termination at **2031-12-31**, raises the maximum contingent liability to **$205bn**, and authorizes $5bn to an Equity Investment Account for FY2026-2031. No account symbol for that account was found; 077-0500-4 is a legislative-proposal schedule in the FY2027 Appendix.
- DOE LPO: P.L. 119-21 sec. 50402 repealed IRA sec. 50142 (ATVM) and rescinded unobligated IRA balances for secs. 50141, 50144, 50145 and others. Sec. 50403 rewrote EPAct05 sec. 1706 as "energy dominance financing", added $1bn (through 2028-09-30), and extended the 1706 commitment authority to 2028. The FY2027 Appendix names the "Office of Energy Dominance Financing". The FY2026 act added $150m (by transfer of IIJA balances) for sec. 1703(b)(4) SMR/advanced reactor loan guarantee costs.
- DoD: P.L. 119-21 sec. 20004 gave $2bn to the NDS Transaction Fund and $500m to the DoD Credit Program Account (OSC; $100bn principal ceiling), plus $5bn for critical minerals through the Industrial Base Fund (10 U.S.C. 4817). OMB titles the OSC account "Defense Strategic Capital Credit Program" (097-0362).
- OCED account 089-2297 has no new budget authority in FY2026-FY2027, and P.L. 119-74 sec. 311 transferred IIJA demonstration balances to other accounts.
- The FY2027 PBD lists the 014-1917 bureau as "Marine Minerals Administration" (formerly BOEM). This is flagged as a conflict and was not verified.

## Programs without an appropriation
- **US-IRC-45X**: tax credit. There is no appropriation. Elective-payment outlays (26 U.S.C. 6417) are recorded in IRS account 020-0963 together with other energy credits and cannot be split by credit from account data. The revenue cost is a tax expenditure (Treasury OTA/JCT).
- **US-48C-ALLOCATIONS**: allocated credit with a capped allocation ($10bn under IRA). There is no appropriation account. IRS/DOE administrative costs are inside general IRS and DOE accounts.

## Open questions
1. The P.L. 119-21 sec. 30004 $1bn "to carry out the DPA" (FY2025) and IRA sec. 30001 $500m: which Treasury account received them? 097-0360 mandatory BA in the PBD does not match obviously. Fiscal reviewer.
2. The P.L. 119-21 sec. 50403 $1bn: confirm it sits in 089-0208 (assumed).
3. EXIM admin and program ceilings are both attributed to 083-0100 following the OMB title. Confirm whether administrative expenses have a separate Treasury account in File B, where 083-0100 is labelled "Administration Expenses".
4. The `funding_type` field comes from PBD BEA categories. "mixed" often reflects mandatory credit reestimates, not program design. A fiscal reviewer may want a rule that ignores reestimates.
5. Mandatory IRS credit accounts and other mandatory/non-budgetary accounts have no appropriations subcommittee ids. Confirm the convention.
6. Institution ids are missing for USDA RBCS accounts (012-1908, 012-2073, 012-3106), GSA 047-4542 and HUD 086-0482. Proposed ids: `usda_rbcs`, `gsa`, `hud`. DOE accounts for SPR, Indian Energy, Technology Commercialization, WAPA and Nuclear Waste are set to `doe` because sub-office ids were ambiguous (for example, whether `doe_ia` means Indian Affairs or International Affairs).
7. Recovery Act accounts 089-0209 and 089-0323 are absent from the FY2027 budget (likely closed). They are `ai_extracted`.
8. The title of 077-4484 is inferred as the DFC direct loan financing account.
9. No FY2025 rows were added. Under P.L. 119-4 (full-year CR) FY2025 amounts are at FY2024 rates, and amounts were not computed.
10. Proposed program id: `US-DOE-LPO-1703` for the sec. 1703 credit-subsidy lines (FY2026 $150m SMR; IRA sec. 50141 $3.6bn/$40bn, since rescinded).
11. The House subcommittee hsap04 is "National Security, Department of State, and Related Programs". The Senate ssap20 is "State, Foreign Operations, and Related Programs". Both are recorded.
12. CHIPS administration under the "US Investment Accelerator" was not verified from a primary source in this batch.

## Verification

Fact-check pass, 2026-12-13. Primary texts: GovInfo public-law text of P.L. 117-167, 117-169, 119-21, 119-60, 119-74, 119-75 and 119-103; GovInfo PLAW bulk-data listing (last file P.L. 119-153, modified 2026-12-10); 12 U.S.C. 635f (LII, with its amendment note); outputs/federal_spending/file_b_lines.csv.gz. The web-search budget for this run ran out, and congress.gov returned 403, so events after 2026-12-10 could not be checked.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | IRA sec. 50144(a): $5bn for EPAct05 sec. 1706, available through 2026-09-30; (b) $250bn commitment authority | confirmed | P.L. 117-169 sec. 50144 |
| 2 | P.L. 119-21 sec. 50403(b) changes the 50144(b) commitment date from 2026 to 2028; sec. 50403(a)(6) adds 1706(f): $1bn through 2028-09-30, of which not more than 3% is for administration | confirmed | P.L. 119-21 sec. 50403 |
| 3 | P.L. 119-21 sec. 50402: repeals IRA 50142 (ATVM) and rescinds its balance; rescinds unobligated balances of 50141, 50144, 50145 and others, with no dollar amount stated | confirmed | P.L. 119-21 sec. 50402 |
| 4 | IRA sec. 50142: $3bn ATVM credit subsidy through 2028-09-30; not more than $25m for administration | confirmed | P.L. 117-169 sec. 50142 |
| 5 | FY2026 Title 17 administration $35m (fees estimated at $240m, so the net general-fund appropriation is about $0); ATVM administration $9.5m; $150m for 1703(b)(4) SMR loan guarantees derived by transfer from IIJA balances | confirmed | P.L. 119-74 Div. B Title III and its general provisions (H.R. 6938, 2026-01-23) |
| 6 | P.L. 119-21 sec. 20004(a)(40) gives $2bn to the NDS Transaction Fund; sec. 20004(d) gives $500m to the "Department of Defense Credit Program Account" with a $100bn principal ceiling, available until 2029-09-30 | confirmed. Omission: sec. 20005(b) appropriates a further **$1bn** to the same account with its own $100bn ceiling. This is now noted on 097-0362 and on the OSC loan_authority row. No new row was added. | P.L. 119-21 secs. 20004 and 20005 |
| 7 | P.L. 119-21 sec. 30004 gives $1bn "to carry out the DPA" until 2027-09-30, with no account named; IRA sec. 30001 gives $500m until 2024-09-30 | confirmed | P.L. 119-21 sec. 30004; P.L. 117-169 sec. 30001 |
| 8 | FY2026 DPA Purchases $321,923,000 (secs. 108, 301, 302, 303, until expended); NDS Transaction Fund $5,700,000; OSC sec. 8134 $97,770,000, of which up to $2.5m is for administration, with a $4.39bn principal ceiling | confirmed | P.L. 119-75 Div. A (H.R. 7148, 2026-02-03) |
| 9 | EXIM FY2026: administrative expenses not to exceed $125m (up to $18.75m available until 2027-09-30); program costs not to exceed $20m until 2029-09-30, with disbursement until 2041-09-30; receipts offset to about $0 | confirmed | P.L. 119-75 Div. F Title VI |
| 10 | DFC FY2026: Corporate Capital Account $983.25m ($243m administrative, $740.25m program, until 2028-09-30); Program Account loan principal cap $15bn | confirmed. Added that offsetting collections bring the net general-fund appropriation to about $547.45m. | P.L. 119-75 Div. F Title VI |
| 11 | DFC Modernization and Reauthorization Act 2025 (P.L. 119-60 Div. H Title LXXXVII; S. 1071; 2025-12-18): termination 2031-12-31 (sec. 8744), maximum contingent liability $205bn (sec. 8753), $5bn authorized to the Equity Investment Account for FY2026-2031 | confirmed | P.L. 119-60 |
| 12 | CHIPS: $19bn (FY2022) and $5bn a year (FY2023-2026) for sec. 9902; up to $6bn of the FY2022 money may pay credit subsidy, supporting up to $75bn of principal | confirmed | P.L. 117-167 Div. A sec. 102(a)(2) |
| 13 | P.L. 119-103 sec. 2004 sets the DPA sec. 717(a) termination at 2026-12-11 (previously 2026-09-30) | confirmed. Any extension after 2026-12-11 is **unverifiable**: no later law is in the GovInfo bulk listing, and the search budget was used up. | P.L. 119-103 sec. 2004 |
| 14 | EXIM charter (12 U.S.C. 635f) ends at close of business 2026-12-31, set by P.L. 116-94 Div. I sec. 401(a). No extension appears in P.L. 119-103 or in the GovInfo list through P.L. 119-153. | confirmed as of 2026-12-10; later action unverifiable | 12 U.S.C. 635f (LII); P.L. 119-103 |
| 15 | 014-1917 bureau name "Marine Minerals Administration" in the FY2027 PBD | conflict, kept as conflict_flagged. The enacted P.L. 119-74 Div. C still uses the heading "Bureau of Ocean Energy Management". This is noted on the record. | P.L. 119-74 Div. C |
| 16 | Appropriations subcommittee ids (hsap01/02/04/06/10/19/20/23; ssap01/02/16/17/20/22/23/24) match the enacted act divisions for the agencies sampled (DOE/NRC/FERC in Energy-Water; EXIM/DFC/USTDA in Div. F; DoD; CJS for BIS/ITA/NSF/USTR/USITC; IRS in FSGG) | confirmed | P.L. 119-74 and 119-75 division headings; committees_api.csv |
| 17 | `in_fedspend: false` for 12 accounts (083-0100, 083-0105, 083-4027, 097-0361, 013-0300, 013-0521, 013-1250, 020-0912, 020-0913, 020-0919, 020-0921, 020-0931) | **corrected** to true. The tracker does pull them as out-of-scope rows (PM0120, PM0164, PM0143, PM0158). The "What was built" line above, which says these 29 accounts are ones the tracker does not pull, is therefore only partly right. | file_b_lines.csv.gz |

Structural checks: the YAML parses (98 accounts, no duplicates). The CSV headers match the data dictionary plus the provenance columns. Every funding_type, fiscal_measure, verification_status and conflict value is in vocab.yml. All subcommittee ids are in committees_api.csv. All legislation ids are in the leg_other/leg_major staging. All program ids are in ids.yml or the IPS records (US-DPA-T3-MATERIALS is an IPS record). All source_ids resolve.

Remaining concerns:
- The FY2027 funding status, DPA authority and EXIM charter after 2026-12-11 are unverified.
- The account placement of the sec. 50403 $1bn (089-0208) and of the DPA $1bn and $500m is still assumed or unknown.
- The sec. 20005(b) $1bn to the OSC account has no row of its own.
- File B labels 083-0100 "Administration Expenses", while the OMB title is "Loans Program Account".
