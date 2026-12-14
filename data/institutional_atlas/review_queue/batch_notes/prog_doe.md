# prog_doe staging notes (batch P2, 2026-12-13)

Scope: 39 IPS records matching the P2 rule plus 4 atlas programs (US-DOE-LPO-1706, US-DOE-ATVM, US-DOE-MESC-IRA-50143,
US-DOE-OFFICE-CRITICAL-MINERALS) = 43 records in `programs.yml`. The batch was started in an earlier session; every
primary source behind a `source_checked` value was re-fetched in the final session (see `sources.csv` notes).

## Status changes since 2025 (sourced)

- P.L. 119-21 (2025-07-04): ATVM IRA sec. 50142 repealed and unobligated balance rescinded; unobligated balances of IRA
  secs. 50123, 50141, 50144, 50145, 50151, 50152, 50153, 50161 rescinded (sec. 50402). Sec. 1706 rewritten as Energy
  Dominance Financing, $1bn new credit subsidy (FY2025, to 2028-09-30), commitment deadline 2026 -> 2028 (sec. 50403).
  SPR: $218m maintenance and $171m purchases; TCJA sec. 20003 sale mandate repealed (sec. 50401).
  IRA secs. 50143 (conversion grants) and 50173 (HALEU) are not in the rescission list.
- 90 FR 48705 (2025-10-28): EDF interim final rule amending 10 CFR part 609.
- DOE terminations: 24 OCED awards (>$3.7bn, 2025-05-30); 321 awards / 223 projects (~$7.56bn, 2025-10-01) across OCED,
  EERE, GDO, MESC, ARPA-E, FE. DOE published no award lists with either release.
- Loan portfolio review (2026-01-22): >$83bn of $104bn restructured, revised or eliminated; ~$30bn de-obligated; ~$9.5bn
  wind and solar eliminated; >$289bn loan authority stated available. No borrowers named.
- Organisation: DOE chart (2026-08-03) shows CMEI, EDF, HGEO; no EERE, FECM, OCED, MESC, GDO boxes. CMEI pillars set
  2026-01-28 (incl. Office of Critical Minerals, Materials, and Manufacturing). TFP page now under EDF (three facilitation
  agreements terminated). GRIP 2026 round (SPARK, $1.9bn, 31 projects) run by Office of Electricity.
- FY2026 act (P.L. 119-74, 2026-01-23) sec. 311 repurposed about $5.2bn of unobligated IIJA Div. J balances: $3.1bn to
  Nuclear Energy (Gen III+ SMR, ARDP), $375m to a "Grid Deployment Office" heading (transformer supply chain), and amounts
  under EERE ($1.15bn), NE, FE ($140m), Science and Title 17 ($150m SMR/advanced reactor guarantees). Sources include
  $1.28bn from IIJA sec. 40323 (Civil Nuclear Credit) - outside this batch, flag for the relevant agent.
- 202(c): 68 order entries in 2026 (incl. amendments) through 2026-12-11.

## Open questions for reviewers

1. Legal: does repeal of IRA sec. 50142 (which struck the $25bn ATVM cap in EISA 136(d)(1)) revive the cap? 
2. Fiscal: rescinded amounts under sec. 50402 are not stated in the act; need CBO/OMB figures (score_estimate or
   rescinded lines left blank).
3. Fiscal: account ids for IRA/OBBBA lines (50144, 50145, 50151-50153, 50161, 50173, 1706(f), SPR 50401) not assigned;
   program_map account roles (089-0208 vs 0209, 0322 vs 0323: program vs financing) not checked against the OMB Appendix,
   so all are `credit_program`.
4. Fiscal: TFP 40106(d)(2) $2.5bn is a Treasury borrowing cap on outstanding repayable balances, recorded as
   `loan_authority` for lack of a closer term.
5. Subject: which EDF loans are under sec. 1706 vs 1703 (no section stated on DOE pages); status of named battery, EV,
   solar, hydrogen (ACES Delta) and nuclear (Vogtle, Palisades) loans after the portfolio review.
6. Subject: H2 hubs - press (lead only) reports ARCHES and PNWH2 terminated Oct 2025 and that DOE conceded in litigation the
   October tranche was not based on programmatic factors; status of the other five hubs unconfirmed from DOE.
7. Subject: successor office for MESC programs (50143, 40207, 40209) and for OCED programs (IDP, ARDP pre-2026, H2 hubs).
   `doe_mesc`, `doe_oced`, `doe_gdo` kept as ids per ids.yml rule; `doe_eere` used for CMEI, `doe_fecm` for HGEO,
   `doe_lpo` for EDF.
8. Master-id issues: `irc_tribal_energy_loan_guarantee` has an `irc_` prefix but the program is Energy Policy Act of 1992
   sec. 2602(c) (25 U.S.C. 3502(c); not IRC, and not EPAct 2005 as first written here); `ira_50151_transmission_facilitation` label vs IRA 50151 "Transmission Facility Financing";
   `iija_40314_h2hubs` also covers EPAct secs. 815-816 (electrolysis, manufacturing/recycling).
9. Instrument fit: LNG export authorisations mapped to `export_investment_controls` and 202(c) orders to
   `market_design_reform`; neither is an exact match.
10. Committee appropriator rows for FY2026 lines infer hsap10/ssap22 from the Division B title (ai_extracted).
11. US-DOE-EV-MFG-GRANTS (IPS) and US-DOE-MESC-IRA-50143 (atlas) describe the same statutory program; merge or keep
   the IPS record as a slice.

## Proposed new ids (not used in crosswalks)

- Authorities: `ira_50152_siting_grants`, `ira_50153_transmission_planning`, `ira_50161_aifdp`, `iija_40107_smart_grid`,
  `epact05_959a_ardp`, `energy_act_2020_2001_haleu`, `nga_3_lng_exports`, `epca_spr`, `epact92_2602_telgp`,
  `iija_40323_civil_nuclear_credit`.
- Institutions: `doe_cmei` (or rename `doe_eere`), `doe_hgeo` (or rename `doe_fecm`), `doe_edf` alias of `doe_lpo`.

## Coverage gaps

- FY2024-FY2025 annual Energy-Water amounts and the FY2026 explanatory-statement office split (SETO, WETO, VTO, HFTO,
  GTO) not fetched; whole-heading FY2026 amounts are on records but excluded from `program_appropriations.csv`.
- USDA components of US-RURAL-TRIBAL-ENERGY-FINANCE and WAPA TIP not researched.
- Award-level termination lists not published by DOE; no award counts recorded per program.
- `program_sector_node.csv` covers only the 4 atlas programs (IPS mappings to be imported by the build).

## Verification

Fact-check pass, 2026-12-13. Sources were fetched today: GovInfo public-law HTML for P.L. 117-58, 117-169, 119-21 and 119-74; the
FederalRegister.gov API; and energy.gov pages and PDFs.

Structural checks: `programs.yml` parses (43 records). The CSV headers match DATA_DICTIONARY sections 1.2 and 3. Every enumerated
value is in `vocab.yml`. Every institution and authority id is in `ids.yml`. Every program id is in IPS `records.yml` or the ids.yml
atlas list. Every committee id (hsap10, ssap22) is in `committees_api.csv` for the 119th Congress. Every map_id is in
`program_map.csv`, and every source_id is in `sources.csv`. No errors were found.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | P.L. 119-21 sec. 50402(a): IRA 50142 (ATVM) is repealed and its unobligated balance rescinded. Sec. 50402(b)(2)(A)-(H) rescinds unobligated balances for IRA secs. 50123, 50141, 50144, 50145, 50151, 50152, 50153 and 50161. Secs. 50143 and 50173 are not rescinded. | confirmed | pl_119_21 sec. 50402 |
| 2 | Sec. 1706 / EDF: new sec. 1706(f) appropriates $1bn for FY2025, available through 2028-09-30, with at most 3% for administration. Commitment deadline in 50144(b) moves from 2026 to 2028, against a $250bn ceiling. Eligibility is rewritten: the emissions purpose is struck, and capacity/output and reliability purposes are added. The fossil-controls requirement (old (c)) is struck. "Energy infrastructure" now includes critical minerals. | confirmed | pl_119_21 sec. 50403; pl_117_169 sec. 50144 |
| 3 | The DOE loan fields keep separate fiscal measures. Credit subsidy appropriations ($5bn IRA; $1bn OBBBA) are `appropriated`. The $250bn commitment ceiling is `loan_authority`. No principal is recorded. | confirmed (structure) | as above |
| 4 | IRA amounts and availability: 50142 $3bn (to 2028); 50143 $2bn (to 2031, with a 50% cost share); 50144 $5bn (to 2026); 50145 $75m (to 2028); 50151 $2bn (to 2030); 50152 $760m (to 2029); 50153 $100m (to 2031); 50161 $5.812bn (to 2026); 50173 $100m + $500m + $100m (to 2026). | confirmed | pl_117_169 |
| 5 | Interim final rule 90 FR 48705 (EDF amendments, 10 CFR 609) was published and took effect on 2025-10-28. | confirmed | fr_2025_19675 (FR API) |
| 6 | FY2026 act: P.L. 119-74 = H.R. 6938, enacted 2026-01-23, Div. B. Heading amounts: EERE $3.1bn; Electricity $235m; NE $1.785bn; Fossil Energy $720m; SPR $206.325m; SPR Petroleum Account $0.1m; ARPA-E $350m; Title 17 second paragraph $150m (credit subsidy for SMR/advanced reactor loan guarantees, 1703(b)(4)); ATVM $9.5m administrative; TELGP $6.3m administrative. | confirmed | pl_119_74 Div. B Title III |
| 7 | Sec. 311: $3.1bn transferred to NE for Gen III+ SMR and ARDP, and $375m to a "Grid Deployment Office" heading. Sec. 311(c) derives part of other headings by transfer: EERE $1.15bn, NE $100m, FE $140m, Science $150m and T17 $150m. The $5.165bn comes from IIJA balances, including $1,281,141,701 from sec. 40323. | confirmed, with notes added | pl_119_74 Div. B sec. 311 |
| 8 | The ARDP and Gen III+ SMR records both carried the full $3.1bn sec. 311(a) amount. | corrected: a count-once note was added to both rows in program_appropriations.csv | pl_119_74 sec. 311(a) |
| 9 | The EERE, NE and FE whole-heading amounts did not say that part of each is derived from IIJA balances. | corrected: notes added in programs.yml | pl_119_74 sec. 311(c) |
| 10 | The GRID-RDD status note said GDO is gone. The FY2026 act still has a separate "Grid Deployment" heading ($25m). | corrected: note added | pl_119_74 Div. B Title III |
| 11 | program_appropriations.csv had ARDP $2.477bn as fiscal year 2022. The actual tranches are $677m in FY2022, then $600m a year for FY2023-25. REE $127m was also labelled 2022. | corrected: fiscal_year blanked and tranches noted | pl_117_58 Div. J OCED and FECM provisos |
| 12 | IIJA amounts: 40207(b) and (c) $3bn each ($600m a year); 40207(f) $125m; 40208 $200m ($40m a year); 40209 $750m; 40101 $5bn; 40107 $3bn; 40103(b) $5bn (OCED); TFP $50m ($10m a year); H2 hubs $8bn; electrolysis $1bn; H2 manufacturing and recycling $500m; REE facility $140m. | confirmed | pl_117_58 Div. J Title III |
| 13 | TELGP authority was cited as EPAct 2005 sec. 2602. P.L. 117-169 sec. 50145 cites Energy Policy Act of 1992 sec. 2602(c) (25 U.S.C. 3502(c)). | corrected in program_authority.csv limitations, open question 8 and the proposed id (`epact92_2602_telgp`) | pl_117_169 sec. 50145(a) |
| 14 | Award terminations. On 2025-05-30, 24 OCED awards worth over $3.7bn (mainly CCS and decarbonisation) were terminated. On 2025-10-01, 321 awards and 223 projects worth about $7.56bn were terminated across OCED, EERE, GDO, MESC, ARPA-E and FE. No award lists were published. | confirmed | agency_doe_oced_terminations_2025_05_30; agency_doe_award_terminations_2025_10_01 |
| 15 | Loan portfolio review of 2026-01-22. It covered $104bn. More than $83bn was restructured, revised or eliminated: almost $30bn de-obligated and $53bn under revision. About $9.5bn in wind and solar was eliminated. More than $289bn of loan authority remains available. No borrowers or statutory sections are named. | confirmed | agency_doe_lpo_portfolio_review_2026_01_22 |
| 16 | Org charts. The 2025-11-20 and 2026-08-03 charts show CMEI, EDF and HGEO. EERE, FECM, OCED, MESC and GDO are not shown. The 2026-01-28 release names CM3 as the first of three CMEI pillars. **US-DOE-OFFICE-CRITICAL-MINERALS exists** as an office (CM3 within CMEI), not as a statutory program. | confirmed | org chart PDFs (text extracted); agency_doe_eere_cmei_realignment_2026_01_28 |
| 17 | Battery round 3: CMEI selected seven projects worth $500m on 2026-08-20, with no recipients named. SPARK: the Office of Electricity announced $1.9bn for 31 projects on 2026-09-24, funded through GRIP. TFP terminations took effect 2025-11-04 (Cross-Tie), 2026-01-08 (Cimarron Link) and 2026-06-30 (SWIP-N); Twin States withdrew in March 2024. EDF homepage loan list (Hawaii $3bn, Wyoming $2.8bn, IA/WI $5.1bn, Southern $26.5bn): no statutory section is given for any loan. | confirmed | respective agency releases and pages |
| 18 | The 2026 page of 202(c) orders lists 68 entries, from 202-26-01 (ERCOT, 2026-01-24) to 202-26-54 (Centralia, 2026-12-11). | confirmed | agency_doe_ceser_202c_orders_2026 |

Not checked: H2 hub terminations (ARCHES, PNWH2), battery and EV borrower status, the GM and Stellantis 50143 awards, the
account-role assignments (089-0208 vs 0209, 0322 vs 0323), and the 1703 vs 1706 attribution of EDF loans. These remain
ai_extracted or flagged as above.
