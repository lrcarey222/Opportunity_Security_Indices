# prog_tax staging batch (P1: tax credits and production incentives): notes for reviewers

Scope: 22 IPS records match the P1 rule in ids.yml, plus 7 atlas ids. Result: **20 program records** (accessed 2026-12-13).
Of these, 17 are `source_checked` and 3 are `ai_extracted` (US-FOSSIL-TAX-PREFERENCES, US-STATE-LNG-INCENTIVES and US-STATE-H2).
The crosswalk rows split 81 `source_checked` and 86 `ai_extracted` (after the verification pass below; originally 66 / 101).
The generator ran from the session scratchpad. Nothing outside this folder was edited.

## Slice and package decisions
- **US-IRC-45X** (ips_package) covers US-45X-BATT, US-45X-SOLAR, US-45X-WIND and US-45X-MET-COAL. In IPS, MET-COAL has
  package_id US-OBBBA-2025. It is folded in here because it is a 45X(c)(6)(R) mineral with a different rate, not a separate credit.
- **US-IRC-48E** (ips_package) covers US-48E-STORAGE, US-48E45Y-SOLAR, US-48E45Y-WIND, US-48E45Y-FIRM and
  US-DOMESTIC-CONTENT-BONUS. The domestic content bonus is a bonus amount inside 48E/45Y, so it is folded in. It is shown as
  a secondary `domestic_content_rule` instrument row.
- These records stay **separate programs**: US-FEOC-45X-BATT and US-FEOC-SOLAR (eligibility restrictions that span several
  credits, with their own guidance in Notice 2026-15); US-48C-ALLOCATIONS (the 48C program; no atlas 48C id was assigned);
  US-45U-NUCLEAR, US-45V and US-45Q; US-OBBBA-AUTO-LOAN-INTEREST; US-FOSSIL-TAX-PREFERENCES; the two Section 232 onshoring
  programs; US-NDAA-FY26-BATTERY-FEOC; and the two state records.
- IPS package US-OBBBA-2025 is a legislation package, not a program. It is not used as a program_id.

## Status changes since 2025 (from P.L. 119-21, P.L. 119-60 and Federal Register text read this session)
- 30D and 45W are terminated for vehicles acquired after 2025-09-30 (secs. 70502, 70503). 25E ends on the same date (sec. 70501).
- 30C is terminated for property placed in service after 2026-06-30 (sec. 70504).
- 48E/45Y wind and solar: no credit for facilities placed in service after 2027-12-31 unless construction began by 2026-07-04.
  For other technologies the applicable year is fixed at 2032, so the credits phase down 2034-2035 and end after 2035. New
  48E domestic-content percentages apply. Prohibited-foreign-entity (PFE) rules apply. EO 14315 and Notice 2025-42 tighten
  the beginning-of-construction rules.
- 45X: wind components end after 2027. Critical minerals now phase out (2031-2033). Metallurgical coal is added at 2.5% and
  ends after 2029. The integrated-component rule is tightened from 2027. PFE rules apply.
- 45V: construction must begin before 2028-01-01. 45U and 45Q: PFE restrictions added, and 45Q gives the same credit amount
  for EOR and utilisation as for storage.
- 48C: revoked allocations are no longer recycled (sec. 70515). IRS says two rounds were provided (about $4bn and about $6bn).
- 48D: rate is 35% for property placed in service after 2025-12-31. The **construction-start deadline is 2026-12-31**
  (18 days after as_of).
- 6418(g)(5): credits cannot be transferred to a specified foreign entity.
- New measures: the 163(h)(4) car-loan interest deduction (2025-2028), the 10 U.S.C. 4865 DoD battery FEOC ban (applies from
  2028), and the Section 232 aluminum (Procl. 11045) and polysilicon (Procl. 11052) onshoring programs.

## Open questions (legal / fiscal / subject reviewers)
1. Should 48C have an atlas id (e.g. US-IRC-48C) separate from the IPS record US-48C-ALLOCATIONS? I used the IPS id.
2. 25E (previously-owned clean vehicles; account 020-0965, map PM0145) is in no program. Proposed id: **US-IRC-25E**, or fold
   it into US-IRC-30D.
3. `implementation_status` has no value for "enacted, not yet applicable" (NDAA battery ban). I used `unknown`. Proposed
   vocab addition: `enacted_not_yet_effective`.
4. The IPS archetype `investment_tax_credit` is used for US-232-ALUMINIUM-ONSHORING and US-232-POLY-ONSHORING (tariff
   reductions or exemptions) and for US-FOSSIL-TAX-PREFERENCES (deductions). The IPS archetypes should be reviewed. Commerce
   application status for both onshoring programs is unknown.
5. Score estimates are the IRA-era JCT amounts as compiled by RMI. I could not check them against JCX-18-22 (jct.gov
   returned 403). The JCT estimate for P.L. 119-21 (credit terminations) is not recorded.
6. Current CNC award status, any rescission of unobligated IIJA CNC balances, and the CNC account symbol (089-0319 is
   inferred from the heading) need checking. 020-0958 (IRA sec. 13802, $500m) may also have been rescinded; not checked.
7. Notice 2026-15 and Notice 2025-42: exact issue dates not read. Have PFE proposed regulations been issued since?
8. Committee authorizer rows use House Rule X cl. 1(t)(3) (read) and Senate Rule XXV para. 1(i) (not read). They need the
   committee batch to confirm.
9. The treasury_otp policymaker rows are general practice. No delegation citation was found.
10. State records (LNG, H2) are unverified. US-STATE-H2 bundles several measures and could be split.

## Proposed new ids (not used in crosswalks)
- Authorities: `irc_163h4_vehicle_loan_interest`, `irc_263c_idc`, `irc_613a_depletion`, `irc_7704d_ptp`,
  `iija_40323_civil_nuclear_credit` (42 U.S.C. 18753), `irc_25e` (listed in ids.yml but not used: no 25E program).
- Program: `US-IRC-25E` (see question 2).

## Source id notes
- I used `repo_ips_us_pilot_records` and `repo_rmi_legislation_provisions`. Sibling batches also use `ips_us_pilot_records`
  and `repo_rmi_provisions` for the same files, so these need reconciling at merge.
- uscode.house.gov returned 404 to automated fetches. Statutory facts are cited to the public laws on govinfo instead of
  uscode_26_* ids.

## Verification

Independent fact-check, 2026-12-13. Primary texts were downloaded from govinfo (P.L. 117-58, 117-167, 117-169, 119-21,
119-60), the Federal Register API, irs.gov (irs-drop PDFs) and rules.senate.gov. The web-search budget was exhausted, so
no secondary search was used and nothing was checked that needed one.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | 30D terminated for vehicles acquired after 2025-09-30 (30D(h)); 45W the same (45W(g)); 25E the same; 30C for property placed in service after 2026-06-30 (30C(i)) | confirmed | P.L. 119-21 secs. 70501-70504 (govinfo PLAW-119publ21) |
| 2 | 48D at 35 percent for property placed in service after 2025-12-31 (sec. 70308); construction must begin by 2026-12-31 (48D(e)) | confirmed | P.L. 119-21 sec. 70308; P.L. 117-167 Div. A sec. 107 (48D(e)) |
| 3 | 45X: wind components end after 2027; critical minerals phase out 75/50/25 percent 2031-2033; metallurgical coal at 2.5 percent, ending after 2029; integrated-component rule from taxable years beginning after 2026-12-31; 45X(c)(1)(C) substitutes "sold before January 1, 2027" | confirmed | P.L. 119-21 sec. 70514(a)-(f) |
| 4 | 45Y/48E: applicable year 2032; wind and solar end for facilities placed in service after 2027-12-31; material assistance applies to construction beginning after 2025-12-31; 48E domestic content 45/50/55 percent from 2025-06-16; fuel cell property after 2025-12-31 | confirmed | P.L. 119-21 secs. 70512(a)-(b), 70513(d)-(g) |
| 5 | 45V construction deadline moved to before 2028-01-01 (sec. 70511) | confirmed | P.L. 119-21 sec. 70511 |
| 6 | 45U PFE rules: SFE from taxable years beginning after enactment, FIE two years later (sec. 70510) | confirmed | P.L. 119-21 sec. 70510 |
| 7 | 48C: revoked allocations no longer added back (sec. 70515); two rounds; Round 2 about $6bn with about $2.5bn in energy communities; Tesla $240,289,310 and Ozinga $14,930,598 certifications | confirmed | P.L. 119-21 sec. 70515; IRS Announcement 2025-23 |
| 8 | 163(h)(4) car-loan interest: $10,000 cap, taxable years 2025-2028, debt after 2024-12-31, first lien | confirmed | P.L. 119-21 sec. 70203 |
| 9 | 6418(g)(5) (no transfer to an SFE) is sec. 70512(h). The record cited the penalties as "(h), (j)". | corrected: limitations period and penalties are sec. 70512(i)-(k). Status note and provenance location updated. | P.L. 119-21 sec. 70512(h)-(k) |
| 10 | 6418 established by IRA "sec. 13801" (program_authority.csv) | corrected to sec. 13801(b) (6417 is 13801(a)) | P.L. 117-169 sec. 13801 |
| 11 | IRA sec. 13802: $500m appropriated for FY2022, available until 2031-09-30, for IRS to carry out Subtitle D | confirmed. No rescission of 13802 or 40323 funds appears in the P.L. 119-21 text. Later acts were not checked. | P.L. 117-169 sec. 13802; P.L. 119-21 (text search) |
| 12 | Civil Nuclear Credit: $6bn, $1.2bn a year FY2022-FY2026, available until expended, under DOE "Nuclear Energy"; no allocations after 2031-09-30 | confirmed. Account symbol 089-0319 is still inferred. | P.L. 117-58 Div. J Title III; sec. 40323(f)(2) |
| 13 | NDAA FY26 sec. 842 adds 10 U.S.C. 4865: new programs 2028-01-01, standard batteries 2029-01-01, existing programs 2031-01-30; exceptions above 95 percent; one-year waiver delegable only to USD(A&S); enacted 2025-12-18 | confirmed | P.L. 119-60 sec. 842 (govinfo) |
| 14 | Proclamation 11045 (signed 2026-07-20, 91 FR 46635): approved companies may import primary aluminum at half the 232 rate, matched to anticipated annual output; construction start by 2029-01-20 | confirmed | FR doc 2026-14990, clause (1) |
| 15 | Proclamation 11052 (signed 2026-08-06, 91 FR 51975): the record said "rate changes effective 2026-12-04 per clause 2" | corrected: clause 4 imposes an additional 15 percent duty on entries from 2026-12-04, and clause 5 sets country rates (15 percent all-in for JPN/KOR/TWN/CHE/LIE/EU, 10 percent for the UK). The onshoring program (clause 6, start by 2029-01-20, duty-free equipment and covered products) is confirmed. | FR doc 2026-16400 |
| 16 | Final-regulation citations: 45X 89 FR 85798 (2024-10-28); 45Y/48E 90 FR 4006 (2025-01-15); 45V 90 FR 2224 (2025-01-10); 6417 89 FR 17546 (2024-03-11); 6418 89 FR 34770 (2024-04-30); EO 14315 90 FR 30821 | confirmed. EO 14315 was signed 2025-07-07 and published 2025-07-10; the history date is the signing date. | Federal Register API |
| 17 | Notice 2025-42 date given as "2025-08" | corrected to 2025-08-15 (PDF creation metadata) in the history and sources.csv | irs.gov n-25-42.pdf |
| 18 | Notice 2026-15 date given as "2026" | corrected to 2026-02-12 (PDF creation metadata); its title and scope (interim MACR safe harbors under 45X/45Y/48E, proposed regulations forthcoming) are confirmed | irs.gov n-26-15.pdf |
| 19 | Senate Finance jurisdiction "Rule XXV, para. 1(i)" (15 ssfi00 authorizer rows, previously ai_extracted) | confirmed and made specific: para. 1(i), item 8, "Revenue measures generally". Rows raised to source_checked; the source URL now points to the PDF. | Standing Rules of the Senate (117th print), rules.senate.gov |
| 20 | JCT score estimates (45X $30.622bn, 48E $50.858bn, 45Y $11.204bn, 48C $6.255bn, 45U $30.001bn, 45V $13.166bn, 45Q $3.229bn, 30D $7.541bn, 45W $3.583bn, 30C $1.738bn) | unverifiable against JCT (jct.gov returns 403). All 10 match config/federal_spending/legislation_provisions.csv. | RMI provisions table |

Structural checks: programs.yml parses (20 records). CSV headers match DATA_DICTIONARY sections 1.2 and 3. All enumerated
values are in vocab.yml. All institution and authority ids are in ids.yml. All ips_policy_ids are in records.yml. All
committee ids are in committees_api.csv. Every source_id used is in sources.csv. One note: the US-IRC-48D sector row
leaves `tech` blank because semiconductors are outside the 11 technologies.

Remaining concerns:
- Whether any 2026 law extended the 48D construction deadline (2026-12-31) could not be searched. Recheck before release.
- 48C's $10bn allocation ceiling is recorded as fiscal_measure `authorized`. It is a credit cap, not an authorization of
  appropriations. The vocabulary may need a cap value.
- The CNC account symbol, CNC award status and US-232 application status are still unchecked. The state records (LNG, H2)
  and US-FOSSIL-TAX-PREFERENCES are still ai_extracted.
- House Rule X cl. 1(t)(3) was not re-fetched in this pass.
