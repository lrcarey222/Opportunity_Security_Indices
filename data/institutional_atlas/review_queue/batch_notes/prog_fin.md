# prog_fin staging notes (P3: finance, defence, innovation, international), 2026-12-13

Scope: 18 IPS records matching the P3 rule (US-NDAA-FY26-BATTERY-FEOC excluded: its id contains "FEOC", so it is P1)
and the 18 atlas-native ids assigned to this batch. 36 program records.

## Status changes found since 2025 (checked against primary text unless noted)

1. **DPA sunset.** 50 U.S.C. 4564(a) terminates DPA Title I (except sec. 104) and Title III (CFIUS sec. 721 excepted).
   The date moved 2025-09-30 -> (CR substitution, P.L. 119-37 sec. 130) -> 2026-09-30 (P.L. 119-60 sec. 8101) ->
   2026-12-11 (P.L. 119-103 sec. 2004). No later extension appears in GovInfo (latest law listed was issued 2026-12-02;
   the uscode.house.gov banner says the Code is current through P.L. 119-154). Press reports a House-passed CR to
   2027-03-19 on 2026-12-09; enactment not confirmed. **DPA Title III and Title I programs are recorded with
   implementation_status `unknown`.** CRS R49178 describes H.R. 7688 (DPA Modernization Act of 2026, a 5-year extension), still pending.
2. **Black mass (US-BIS-BLACKMASS-EXPORTS)** is a DPA sec. 101 allocation order (15 CFR part 700, 91 FR 50701, effective
   2026-08-27 to 2027-08-27), not an EAR export control as the IPS record says. Flagged conflict_flagged.
3. **EXIM charter and CTEP** expire at close of business 2026-12-31 (12 U.S.C. 635f; 635(l)(3)(C)). FY2027 NDAA texts
   reportedly extend to 2031. Not enacted (secondary lead only). Exposure cap USD 135bn through FY2027 (12 U.S.C. 635e).
4. **DFC reauthorized** by the DFC Modernization and Reauthorization Act of 2025 (P.L. 119-60 title LXXXVII): sunset
   2031-12-31, MCL USD 205bn, equity investment account, high-income country support with CEO certification. Scope stays foreign_only.
5. **Outbound investment codified** (COINS Act, P.L. 119-60 title LXXXV, new DPA Title VIII). The title ends 7 years
   after 2025-12-18. Whether new DPA Title VIII falls under the 4564(a) sunset (which lists Titles I-III) is a legal question.
6. **OBBBA defence finance** (P.L. 119-21): USD 2bn NDS Transaction Fund (sec. 20004(a)(40)); USD 5bn critical minerals
   through the Industrial Base Fund (sec. 20004(c)); OSC credit subsidy USD 500m (critical minerals) + USD 1bn (general), each
   with a USD 100bn principal ceiling; USD 1bn to carry out the DPA (sec. 30004, to 2027-09-30). IRA secs. 22004 and 30001
   are not rescinded by P.L. 119-21 (text searched).
7. **CHIPS**: EO 14255 (2025-03-31) placed the CHIPS Program Office under the US Investment Accelerator. Intel grants
   converted to a 9.9 percent equity stake in August 2025 (company release only).
8. **BIS Affiliates Rule** (90 FR 47201) stayed from 2025-11-10; stay extended to 2027-01-10 (91 FR 70789).
9. **EXIM Project Vault**: Board approved a direct loan of up to USD 10bn on 2026-02-02 (IPS says "announced").
10. FY2026 appropriations enacted: P.L. 119-74 (CJS etc., 2026-01-23) and P.L. 119-75 (Consolidated, 2026-02-03).

## Open questions for reviewers

- legal: Do pre-sunset DPA Title I orders (black mass) and Title III agreements stay enforceable after 2026-12-11? Sec. 4564(c) preserves contracts and obligations, but does it cover allocation orders?
- legal: Are the two OBBBA OSC USD 100bn principal ceilings (secs. 20004(d), 20005(b)) additive?
- legal: Authority for the federal equity stakes (Intel, MP Materials preferred, Trilogy, Atlantic Alumina) and for the MP price floor.
- legal: Does OSC eligibility extend to foreign-located projects? US-DOD-OSC-LOANS is recorded as domestic_and_foreign pending review.
- fiscal: How are the CHIPS Act appropriations classified (emergency discretionary vs mandatory)? funding_type is left `unknown`.
- fiscal: Account symbols for the NDS Transaction Fund, DoD Credit Program Account, EXIM, DFC, USTDA, BIS, CFIUS Fund and SBA were not confirmed. Those appropriation rows leave account_id blank.
- subject: The IPS SCRI date is 2025-01-13; EXIM's release says the Board approved it 2025-01-08.
- subject: The IPS DPA-FOSSIL date is 2026-04-20; a CRS footnote cites an FR publication dated 2026-04-23.
- subject: New ERA current status after the March 2025 "release" of obligated funds. Tech Hubs FY2026 amount (in the explanatory statement table). NSF Engines FY2026 funding. NSTC/Natcast status.
- congressional: Authorizer committee rows are inferred from rule text that was not fetched. Every one needs review.

## Proposed new ids (not used in crosswalks)

- authorities: `dod_industrial_base_fund_10usc4817` (IBAS/Industrial Base Fund); `angpa_2004_loan_guarantee` (Alaska Natural Gas Pipeline Act, 15 U.S.C. 720n); `dpa_title_viii_coins` (outbound, if `outbound_investment` is kept for EO 14105/31 CFR 850); `sbia_1958_sbic` (the master id `small_business_act_capital` is mislabelled for SBICs).
- programs: `US-DPA-TITLE-III-FUND` (program-level DPA Fund appropriations are now parked on US-DPA-T3-MATERIALS); `US-DOD-IBF-CRITICAL-MINERALS` (OBBBA USD 5bn, now parked on US-DOD-REE-MAGNETS); `US-EXIM-MMIA` (Make More in America).
- legislation: `s1071-119` (P.L. 119-60), `hr6938-119` (P.L. 119-74), `hr7148-119` (P.L. 119-75), `hr6500-119` (P.L. 119-103), `hr5371-119` (P.L. 119-37). The first three are used in program_appropriations.csv. Add them to the legislation registry.
- institution: none. `dla_sm` is used for the GOES contract; the DLA component is not verified.

## Coverage gaps

- Not reviewed: NDS Annual Materials Plan FY2026 and acquisitions, DPA Title III award list, current EXIM and DFC exposure, CTEP volumes, 31 CFR 850 text, DFARS 225.7018, 10 U.S.C. 4872 amendments, ANGPA guarantee, and the US-Japan investment agreement documents.
- Verification: 22 of 36 programs are source_checked. In those records the statute and funding values were checked, while award-level figures still come from IPS/NIPO or search summaries (see each `limitations`). Pages marked "seen only via web search summary" in sources.csv were not fetched.
- program_sector_node: IPS rows are imported ips_mapping rows. Atlas rows use formal_eligibility where the statute names the sector.

## Verification

Fact-check pass, 2026-12-13. Primary texts fetched: GovInfo HTML of P.L. 119-21, 119-60, 119-74, 119-75, 119-103 and 117-169; Cornell LII copies of 50 U.S.C. 4564, 12 U.S.C. 635, 635e, 635f and 15 U.S.C. 3722a; Federal Register API metadata; the GovInfo PLAW RSS feed; EXIM, NSF and SEC (MP Materials 8-K) pages. Web search was unavailable (the shared search budget was used up), so no secondary searches were run.

Structural checks: programs.yml parses (36 records). All seven CSV headers match DATA_DICTIONARY 3/4. Every enumerated value is in vocab.yml. Every program, institution, authority and committee id is in ids.yml, the us_pilot IPS records or committees_api.csv. Every source_id is in sources.csv. Result: 0 problems, before and after the edits.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | The DPA sunset is 2026-12-11. P.L. 119-60 sec. 8101 moved it 2025-09-30 -> 2026-09-30; P.L. 119-103 sec. 2004 (2026-09-02) moved it to 2026-12-11 | confirmed | P.L. 119-60 sec. 8101; P.L. 119-103 sec. 2004; LII 50 U.S.C. 4564 notes |
| 2 | Scope of the sunset: "Title I (except 104) and Title III" | corrected | 50 U.S.C. 4564(a) also terminates subchapter III (Title VII) except secs. 707, 708 and 721. Status notes on 4 DPA records were rewritten |
| 3 | No DPA extension after 2026-12-11 | confirmed as far as GovInfo shows; status stays `unknown` | The GovInfo PLAW feed runs through P.L. 119-153 (published 2026-12-10) and has no CR or DPA extension. P.L. 119-103 was itself the CR to 2026-12-11, so a successor CR enacted on 12-11/12 may not be published yet. **Recheck.** |
| 4 | OBBBA: USD 2bn to the NDS Transaction Fund (20004(a)(40)); USD 5bn for critical minerals through the IBF (20004(c)); OSC USD 500m and USD 1bn, each with a USD 100bn ceiling (20004(d), 20005(b)), to 2029-09-30; USD 1bn for the DPA (30004), to 2027-09-30 | confirmed | P.L. 119-21 text. Note: 20004(d) and 20005(b) state no fiscal year. The CSV notes now say so. Also unrecorded: 20004(b) gives USD 3.3bn to the IBF for grants and purchase commitments |
| 5 | FY2026: DPA Purchases USD 321.923m; NDS Transaction Fund USD 5.7m; OSC USD 97.77m subsidy with a USD 4.39bn ceiling (Div. A sec. 8134) | confirmed | P.L. 119-75 Div. A. Appropriation rows for NDS, REE-MAGNETS and DPA-T3 were raised to source_checked |
| 6 | FY2026: EXIM program USD 20m (offset to USD 0) and admin USD 125m; nuclear proviso; DFC USD 983.25m (243m admin, 740.25m program; net USD 547.45m), USD 15bn loan ceiling; USTDA USD 87m; SBIC debentures USD 6bn; CFIUS Fund USD 21m | confirmed | P.L. 119-75 Divs. E and F |
| 7 | FY2026: NIST ITS (MEP USD 175m, Manufacturing USA USD 37m); BIS USD 235m (94m until expended); EDAP USD 400m set by the ES table; CHIPS allocation and CR bar (sec. 541) | confirmed | P.L. 119-74 Div. A |
| 8 | IRA sec. 30001: USD 500m to 2024-09-30. IRA sec. 22004: USD 9.7bn to 2031-09-30. P.L. 119-21 has no reference to 22004 or 7 U.S.C. 8103 | confirmed | P.L. 117-169; P.L. 119-21 text search |
| 9 | DFC: termination date 2031-12-31 (sec. 8744), MCL USD 205bn (sec. 8753), CEO certification for advancing- and high-income countries (sec. 8712). NDAA approved 2025-12-18 | confirmed | P.L. 119-60 |
| 10 | COINS Act: adds DPA Title VIII; terminates 7 years after enactment (so 2032-12-18). OSC fee authority is in sec. 906. CFIUS sensitive-sites list is in sec. 8102 | confirmed | P.L. 119-60 secs. 8505, 8521, 906, 8102 |
| 11 | EXIM charter runs to 2026-12-31 (P.L. 116-94). The USD 135bn cap covers FY2020-27, with a freeze at a 2 percent default rate. The CTEP program expires 2026-12-31, with a 20 percent reserve goal | confirmed | LII 12 U.S.C. 635f, 635e(a), 635(l)(3) |
| 12 | Project Vault: board approved a direct loan of up to USD 10bn on 2026-02-02; OEMs and suppliers as listed | confirmed; **corrected** the claim that EXIM called it "more than double its previous largest financing", which is not in the release | exim.gov/news/project-vault |
| 13 | SCRI board approval on 2025-01-08 (IPS says 2025-01-13); no instrument types named | confirmed; conflict flag kept | EXIM release of 2025-01-08 |
| 14 | DPA-FOSSIL date conflict (IPS 2026-04-20 vs CRS 2026-04-23) | resolved, not a conflict: signed 2026-04-20, published 2026-04-23 (91 FR 21927/21933/21935). The 2026 grid and large-scale determinations (91 FR 21929/21931) have the same dates. valid_from set to 2026-04-20 | Federal Register API |
| 15 | MP Materials: USD 110/kg NdPr floor, USD 400m preferred, warrant, USD 150m loan, all 10X magnet output, signed 2025-07-09 | confirmed (8-K). **Conflict:** the 8-K term (10 years from 2025-10-01, ending about 2035-09-30) vs the 10-K end date of 2035-12-31 recorded earlier. The 8-K names DoD as lender and does not mention OSC. conflict_flagged | SEC 8-K 0001193125-25-157310 |
| 16 | BIS Affiliates Rule: effective 2025-09-29 (90 FR 47201); stayed 2025-11-10 to 2026-11-09 (90 FR 50857); stay extended to 2027-01-10 (91 FR 70789) | confirmed | Federal Register API |
| 17 | Black mass order: DPA sec. 101 temporary final rule, 91 FR 50701, effective 2026-08-27 to 2027-08-27 | confirmed | Federal Register API |
| 18 | EO 14255 sec. 3(b) puts the CHIPS Program Office under the Investment Accelerator (signed 2025-03-31) | confirmed | 90 FR 14701 |
| 19 | NSF Engines: 12 new Engines on 2026-07-14 (USD 15m over 2 years each, up to USD 160m over 10 years); 9 inaugural Engines | confirmed (NSF states no total) | nsf.gov release |
| 20 | Tech Hubs authorizations: USD 50m (FY23-27), USD 2.95bn (FY23-24), USD 7bn (FY25-27); at least 20 hubs | confirmed | LII 15 U.S.C. 3722a(k), (d)(2) |

Remaining concerns:
- DPA status after 2026-12-11. A successor CR may have restored or extended it; recheck GovInfo once the December 2026 laws are published.
- EXIM and CTEP lapse on 2026-12-31 unless the FY2027 NDAA or a CR extends them; recheck.
- The 8-K does not establish OSC's role in the MP loan; the war.gov release was not fetched.
- Unverified (secondary or search summaries only): the Intel equity terms and the IPS award totals (DPA T3, REE magnets, Vulcan/ReElement, Serra Verde, GOES, Westinghouse, trade-deal pledges).
- The authorizer committee rows remain `inferred` from rule text that was not fetched.
