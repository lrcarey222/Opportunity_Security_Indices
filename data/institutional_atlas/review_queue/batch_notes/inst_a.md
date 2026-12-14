# inst_a staging notes (2026-12-13)

Batch: executive coordination (nec, nsc, omb, ostp, cea, ceq, nedc) and industrial/energy policy (DOE and Commerce offices).
Files: `institutions.yml` (27 records), `institution_authority.csv` (41 rows), `sources.csv` (63 sources).

## Status changes found since 2025 (all from fetched DOE/GPO/FR sources unless noted)

- DOE realignment, 2025-11-20 (org charts dated 2025-11-20 and 2026-08-03): EERE renamed Office of Critical Minerals and Energy Innovation (CMEI); LPO renamed Office of Energy Dominance Financing (EDF); FECM replaced by the Hydrocarbons and Geothermal Energy Office (HGEO); OCED and MESC no longer separate chart boxes. OCED is listed as a CMEI division. MESC continues as the Manufacturing Deployment Office (MDO) inside CMEI's CM3 pillar. GDO programs merged into OE. CMEI split into three pillars on 2026-01-28.
- The FY2026 appropriation accounts keep the old titles (EERE, Fossil Energy, Grid Deployment, Title 17) (P.L. 119-74, enacted 2026-01-23).
- P.L. 119-21 secs. 50402-50403: ATVM funding (IRA 50142) repealed and its unobligated balance rescinded; unobligated IRA 50123, 50141, 50144, 50145, 50151-50153 and 50161 balances rescinded; sec. 1706 rewritten as Energy Dominance Financing with $1bn appropriated (available to 2028-09-30); 1706 commitment date moved to 2028.
- P.L. 119-74 Div. B sec. 311 repurposes $5.165bn of unobligated IIJA demonstration balances (incl. $3.1bn to Nuclear Energy for SMR and ARDP awards and $375m to a transformer supply-chain program under the "Grid Deployment Office" heading).
- NREL now appears as "National Laboratory of the Rockies" on DOE's laboratory page. The 2024 Code text still lists NREL, so the record is conflict-flagged.
- CEQ's NEPA regulations were removed from the CFR by an interim final rule (effective 2025-04-11) and a final rule (2026-01-08).
- EO 14213 created the NEDC. EO 14255 created the US Investment Accelerator and put the CHIPS Program Office under it.

## Open questions for reviewers

1. (subject) The Transmission Facilitation Program is shown under OE on the OE TFP page (updated 2026-05-05) and under EDF on the TFP selections page (updated 2026-10-09). Which office now administers it? Both crosswalk rows are kept, and conflict_flagged is set on doe_oe, doe_lpo and doe_gdo.
2. (subject) DOE office pages disagree on OE's reporting line. The energy program offices page says OE reports to the Under Secretary. The science and innovation offices page lists OE (and CMEI, HGEO, NE) under the Under Secretary for Science and Innovation. OE's own history page says S3.
3. (legal) doe_gdo is marked `terminated` because the organisational unit is gone, even though its account and programs continue. Should the build use `active_restructured` for this kind of case?
4. (fiscal) The account for the $1bn sec. 1706(f) appropriation (P.L. 119-21) is not identified. FY2026 EDA S&E and NIST construction accounts are also left blank.
5. (fiscal) Do the sec. 311(d) IIJA balances (40323; EPAct05 title IX subtitle J; 969D; 962(b)(2)(B)-(C)) all come from OCED-managed programs? This needs the explanatory statement or the DOE sec. 311(e) report.
6. (legal) The following DOE office authorities are not in the master authority list: the Natural Gas Act section 3 (HGEO), the CESER Assistant Secretary and SRMA basis, and the OCED organic section 42 U.S.C. 18861.
7. (subject) The account symbols for NE (089-0319), CESER (089-2250) and OCED (089-2297) are taken from repository program_map notes. They have not been checked against the Budget Appendix.
8. (subject) The NEC record relies on EO 12835 signing remarks only. The EO text and its amendments were not re-read.
9. Staffing: no official headcounts were fetched for any institution in this batch. DOE and Commerce staffing reductions in 2025 are known only from secondary reporting.

## Proposed new authority ids (not used in crosswalks)

nsc_act_50usc3021, omb_31usc501, ostp_42usc6611, cea_employment_act_15usc1023, eo_12835_nec, eo_14213_nedc, eo_14255_usia, doc_organic_15usc1501, nist_organic_15usc272, doe_oced_42usc18861, doe_office_of_science_42usc7139, natural_gas_act_s3, epact05_national_lab_definition_42usc15801.

## Proposed new institution ids

doe_hgeo_geothermal: not needed, because doe_fecm now records HGEO. doe_oe_cet (Office of Critical and Emerging Technologies), doe_aiq (Office of Artificial Intelligence and Quantum), doe_fusion (Office of Fusion), doe_ostr (Office of Strategy and Technology Roadmaps) are new S4 offices that have no ids yet.

## Coverage gaps / access notes

- uscode.house.gov returned "Page Not Found" in this session, so statutes were read from GovInfo's 2024 USC edition. Post-2024 amendments (e.g. the sec. 1706 changes) were read from the P.L. text.
- commerce.gov and eda.gov blocked automated access (Cloudflare challenge). Investment Accelerator operations and EDA program pages were not verified.
- The text of DOE's FY2027 budget summary PDFs did not extract (font encoding), so FY2027 request amounts are not recorded. Request volumes are organised by the new office names, including a proposed "Baseload Power" account.
- The web-search budget was exhausted mid-batch. Later facts come only from direct fetches of official URLs.
- No committee_institution rows were written; congressional jurisdiction is left to the committee batches.

## Verification

Fact-check pass on 2026-12-13. All sources were fetched directly. The web-search budget was already used up, so no search engines were queried.

Structural checks: `institutions.yml` parses (27 records). The `institution_authority.csv` header matches DATA_DICTIONARY 3 + 1.2 (41 rows). Every institution, authority and source id resolves against ids.yml and sources.csv. Every enumerated value is in vocab.yml.
Fixed: `doe.external_ids.fedspend_toptier` was written as unquoted `089`, which a YAML 1.1 reader (e.g. R yaml) can turn into the integer 89. It is now quoted as `'089'`.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | P.L. 119-74 (H.R. 6938): CJS (Div. A), Energy-Water (Div. B), Interior (Div. C), approved 2026-01-23 | confirmed | GovInfo PLAW-119publ74 |
| 2 | FY2026 DOE heading amounts: EERE $3.1bn ($224m PD), CESER $190m, Electricity $235m, Grid Deployment $25m, NE $1.785bn ($88m PD), Fossil Energy $720m, SPR $206.325m, Science $8.4bn ($226.831m PD), ATVM admin $9.5m | confirmed | PLAW-119publ74 Div. B Title III |
| 3 | Departmental Administration $300,578,000 | confirmed (note added) | Same heading. The amount is gross; after miscellaneous revenues of about $100.578m the final general-fund appropriation is at most $200m. The location field now says so. |
| 4 | Title 17: $35m admin, "offset by fees, estimated $240m" | corrected / expanded | Same heading. Up to $35m of FY2026 fees are credited, and the final general-fund appropriation is estimated at $0. A missing FY2026 budget line was added: $150m credit subsidy for sec. 1703(b)(4) SMR and advanced-reactor loan guarantees (second paragraph), derived by transfer under sec. 311(c)(5). The financial_authorities text now says this is subsidy budget authority, not loan principal. |
| 5 | Sec. 311: $5.165bn repurposed from IIJA balances; $3.1bn to NE; $375m to "Grid Deployment Office" for transformers; 311(c) derivations | confirmed | Div. B sec. 311(a)-(d). The (d) items sum to exactly $5,165,000,000. |
| 6 | Div. A: EDAP $400m, EDA S&E $66m, sec. 521(a)(1) $60m EDAP rescission; NIST STRS $1,249,239,000 (CPF $405,331,366), ITS $212m (MEP $175m, Mfg USA $37m), construction $385,897,000; sec. 541 CHIPS allocation within 45 days | confirmed | PLAW-119publ74 Div. A |
| 7 | P.L. 119-21 sec. 50402 (repeal of 50142; rescission of 50123/50141/50144/50145/50151-50153/50161), 50403 (1706 rewrite; $1bn FY2025 through 2028-09-30, max 3% admin; 50144(b) 2026 changed to 2028), 50404 ($150m through 2026-09-30, national labs) | confirmed | GovInfo PLAW-119publ21 |
| 8 | EO 14213: established in the EOP 2025-02-14; Interior chair, Energy vice chair; member item numbers cited for NEC/NSC/OMB/CEQ/CEA/OSTP | confirmed; NEDC membership corrected | GovInfo FR 2025-02928 (90 FR 9945). The NEDC organizational_structure omitted the Deputy Chief of Staff for Policy; it now lists the full sec. 3 roster. decision_authority now cites sec. 4(a), (c). |
| 9 | EO 14255: Investment Accelerator inside Commerce, >$1bn investments, Executive Director, responsible for the CHIPS Program Office; signed 2025-03-31 | confirmed | GovInfo FR 2025-05908 (90 FR 14701) |
| 10 | CEQ NEPA rules removed: IFR 90 FR 10610 (published 2025-02-25, effective 2025-04-11); final rule 91 FR 618 (2026-01-08, adopted without change) | confirmed | Federal Register API |
| 11 | CESER status note: "EO 14421 ... 2026-08-31" | corrected | Federal Register API: EO 14421, "Declaring a National Emergency To Secure the United States Bulk-Power System", signed 2026-08-26, 91 FR 55995 |
| 12 | NSC statutory members (50 U.S.C. 3021(c)(1)) | corrected (incomplete) | GovInfo USC 2024. The Director of the Office of Pandemic Preparedness and Response Policy was added to the list. |
| 13 | CFIUS membership: Commerce (k)(2)(C), Energy (k)(2)(G); CEA (15 U.S.C. 1023(a)); CEQ (42 U.S.C. 4342); SC Director (42 U.S.C. 7139); OCED program (42 U.S.C. 18861(b)-(c)); 7133(a)(2)(E) and (a)(4); EPAct05 lab list (17 labs, includes NREL) | confirmed | GovInfo USC 2024 |
| 14 | DOE chart 2025-11-20: CMEI, EDF, HGEO, OE, NE, SC, CESER, IA present; no EERE/FECM/OCED/MESC/GDO boxes; OSTR, OF and AIQ under S4 | confirmed | energy.gov Organization-Chart-11.20.2025-2.pdf |
| 15 | OE history: CESER 2018; OE name 2020; GDO 2022; 2025-11-20 GDO programs merged and OE placed under the Under Secretary of Energy | confirmed | energy.gov/oe/our-history |
| 16 | EDF: $26.5bn Southern Company loan package closed; nuclear long-lead conditional commitment; Strategic Plan 2026-2030; Greg Beard as Director | confirmed. The "$83bn restructured" figure is unverifiable. | energy.gov/edf. The $83bn figure is not on the EDF homepage and remains marked as from another batch. |
| 17 | CHIPS Program Office $39bn and R&D Office $11bn; awards continuing in Dec 2026 | confirmed | nist.gov/chips (awards dated 2026-12-08 and 2026-12-09) |
| 18 | MEP: about 1,400 advisors, >450 locations, authorised 1988, "centers in every state and Puerto Rico" | corrected wording | nist.gov/mep/about-nist-mep says "located across the U.S. and in Puerto Rico". The record now uses that wording. |
| 19 | NREL renamed National Laboratory of the Rockies (date) | unverifiable (date) | nlr.gov uses the NLR name throughout but gives no rename date. The conflict flag is kept. |
| 20 | doe_gdo `terminated` | conflict (kept) | P.L. 119-74, enacted after the realignment, still uses a "Grid Deployment" heading and a "Grid Deployment Office" heading in sec. 311(b). This was added to status_note. Reviewer question 3 still stands. |
| 21 | doc_eda x eda_tech_hubs crosswalk location ("EDA S&E heading") | corrected | In P.L. 119-74 Div. A, the EDAP heading funds Stevenson-Wydler programs. The S&E heading only covers monitoring of secs. 27-30 projects. |

Remaining concerns:
- No staffing data was sourced.
- The account for the $1bn sec. 1706(f) appropriation has not been identified.
- The OE reporting line and the office that now administers TFP are still conflicted.
- NE and EDA records stay `ai_extracted` because their functions and reporting lines were not checked against office pages.
- The NEC record still depends on EO 12835 signing remarks.
