# Batch prog_finance: notes (2026-12-21)

## What was done

Eight program records in `programs.yml`: the IPS record JPN-JBIC-NEXI-ENERGY-EXPORTS and the Atlas-minted
JPN-GX-BONDS, JPN-GX-ORG-FINANCE, JPN-DBJ-SPECIFIED-INVESTMENT, JPN-JIC-INVESTMENT, JPN-JFC-SME-FINANCE (GX and
energy windows only), JPN-NEDO-RDD-GENERAL and JPN-CN-INVESTMENT-TAX. Crosswalk fragments: program_sector_node (38),
ips_mapping_review (3), program_instrument (18), program_authority (14), institution_program_role (51),
program_budget_account (5), program_appropriations (4). Four accounts in `appropriations_accounts.yml`
(JP-SA-ENERGY-SUPPLY-DEMAND, JP-FILP-INVESTMENT-JBIC, JP-FILP-INVESTMENT-DBJ, JP-FILP-INVESTMENT-JIC). 44 sources.

Primary sources fetched this session:

- e-Gov Laws API v2 (current texts, Japanese): JBIC Act, Trade and Investment Insurance Act, DBJ Act, JFC Act, NEDO
  Act, GX Promotion Act, Industrial Competitiveness Enhancement Act, STMA (art. 42-12-6 and the supplementary provisions
  of Act No. 12 of 2026), Economic Security Promotion Act (ch. 5-2).
- House of Representatives bill-progress pages for cabinet bills 211-12 (GX Promotion Act), 217-24 (DBJ Act 2025),
  221-3 (FY2026 tax Act), 221-15 (ICE Act etc. 2026, incl. NEXI Act art. 16-2) and 221-30 (ESPA and JBIC Act 2026).
  The 222nd Diet is the latest session listed on shugiin.go.jp on 2026-12-21; whether it is still sitting was not checked.
- MOF: Climate Transition Bond page, FY2023 allocation report, FY2023 impact / FY2024 allocation report, FY2025 and FY2026
  use-of-proceeds lists, FY2026 JGB issuance plan after the supplementary budget, FILP Overview 2026, DBJ Special
  Investment Operations study-group material (2025-12-22).
- GX Promotion Organization: overview page, support criteria (2024-08-13), financial-support news list and eight decision
  releases.
- JFC Environment and Energy Measures Fund pages (both units); NEDO overview page; JIC news list.
- JBIC press release (Menengai, 2024); NEXI releases (Menengai 2024; CFE Mexico 2024; Japan-US Strategic Investment
  Initiative May and August 2026).

## Could not fetch or read

- METI and ANRE pages (not attempted; not needed for the facts recorded).
- JBIC press releases for the CFE Mexico buyer's credits (press_00214/00215) timed out; JBIC loan amounts not recorded.
- FILP plan tables (zt002.pdf) and the FY2026 JGB issuance plan (initial): Japanese text not extractable (font encoding);
  only the row read by position was used. MOF allocation tables have misaligned columns: per-project allocations not recorded.
- JFC SME-unit GX pamphlets (image PDFs).
- Earlier versions of STMA art. 42-12-6 (pre-2026 rates and deadlines).

## Open questions

- P1: Program scope of JPN-JBIC-NEXI-ENERGY-EXPORTS. The IPS record describes power-equipment exports (gas turbines,
  geothermal turbines, nuclear components); the NEIS ledger attributes JBIC overseas project finance for wind, solar and
  ammonia to the same id; NEXI now insures loans to JBIC-established vehicles under the Japan-US Strategic Investment
  Initiative (US gas-fired plants, a crude export terminal). The record keeps all three; reviewers should decide whether
  to split the Japan-US initiative into its own program (arrangement USJ-SII in the US Atlas).
- P1: Which arrangements has the METI Minister designated under NEXI Act art. 16-2 (specified underwriting), and has the
  Specified Overseas Project Promotion Basic Guideline (ESPA art. 85-2) been decided and any project certified?
- P1: FILP plan lines are recorded as `appropriated` (industrial investment expended from the FILP Special Account budget).
  Confirm this convention with the accounts batch; amounts are whole-institution lines.
- P2: GX bonds: the annual issuance ceiling in each year's special account budget general provisions was not read; FY2025
  actual issuance and the FY2025 allocation report were not found. Planned issuance FY2026: 1,048.4 billion yen (issuance
  plan) vs 'planned at 1.0 trillion JPY' (UoP note, rounded); not flagged as a conflict.
- P2: GX Promotion Organization: amounts of equity investments (TeraWatt, Kyoto Fusioneering, JEPLAN, SUN METALON) and
  the split of capital (276.66 billion yen) between government and private contributors. (Resolved by the verifier: the
  UoP legend shows 45 billion yen = FY2025 supplementary, 20 billion yen = FY2026 initial.)
- P2 (resolved by the verifier): DBJ Green Investment Promotion Fund = 22 deals / 107.7 billion yen (p. 14 layout);
  operations began June 2015; Act No. 23 of 2015 promulgated and in force 2015-05-20.
- P2: CN investment tax: enforcement date of Act No. 70 of 2021, pre-2026 rates, number of certified plans and
  revenue-loss estimates.
- P3: geographic_scope choices: JBIC/NEXI foreign_only (assets financed abroad, Japanese exporters and investors
  benefit); GX Organization domestic_only (the Act does not state a location limit; observed decisions are domestic,
  two investees are US-incorporated with Japanese operations); JIC domestic_and_foreign (LP stakes in foreign-domiciled
  funds); NEDO domestic_and_foreign (overseas demonstration, art. 15(1)(iv)).
- P3: JIC energy investments beyond TeraWatt not compiled; the TeraWatt link rests on a FILP Overview photo caption.

## Ids referenced but not created here (master or other batches)

Committees: jp_hr_economy_trade_industry, jp_hc_economy_industry, jp_hr_cabinet, jp_hc_cabinet, jp_hr_financial_affairs
(財務金融委員会), jp_hc_financial_affairs (財政金融委員会), jp_hr_budget, jp_hc_budget.
Legislation: jp-fy2025-special-account-budget, jp-fy2026-special-account-budget (budget legislation ids used in
program_appropriations; rename to the legislation batch's ids at merge).
Institutions and authorities: all from the master list (jp_jbic, jp_nexi, jp_meti, jp_mof, jp_mof_filp, jp_cao, jp_cas_gx,
jp_gx_org, jp_moe, jp_dbj, jp_jic, jp_jfc, jp_nedo, jp_nta; jp_jbic_act_2011, jp_nexi_act, jp_espa_2022, jp_ice_act,
jp_gx_promotion_act_2023, jp_public_finance_act, jp_special_accounts_act, jp_dbj_act, jp_jic_act, jp_jfc_act,
jp_nedo_act_2002, jp_stma_other).
Accounts minted here may duplicate the accounts batch: JP-SA-ENERGY-SUPPLY-DEMAND, JP-FILP-INVESTMENT-JBIC,
JP-FILP-INVESTMENT-DBJ, JP-FILP-INVESTMENT-JIC.

## Corrections for existing records

- NEIS Japan subsidy ledger (data/processed/jpn_subsidies/jpn_subsidy_records.csv): rows JPN-250 (Idemitsu e-fuels,
  HIF Global equity) and JPN-251 (Infinium Holdings e-fuel equity) are JOGMEC equity rows tagged
  `JPN-JBIC-NEXI-ENERGY-EXPORTS`; they look mis-tagged (JOGMEC program, not JBIC/NEXI). They are excluded from the
  observed-use rows here.
- Same ledger: JBIC loans for copper and lithium projects (e.g. JPN-257 to JPN-261, JPN-289, JPN-301, JPN-308) carry
  JOGMEC policy ids (JPN-JOGMEC-MINERALS, JPN-ECONSEC-MINERALS) although the agency is JBIC; reviewers of those programs
  should decide whether these belong to JPN-JBIC-NEXI-ENERGY-EXPORTS or a JBIC minerals program.
- IPS record JPN-JBIC-NEXI-ENERGY-EXPORTS: the Geothermal|Components mapping (reach indirect, confidence low) is
  supported by JBIC and NEXI releases (Menengai, 2024) at reach direct; the Gas|Assembly mapping is not separately
  evidenced (turbine exports recorded at Components).
- GX Organization support criteria cite the pre-2025 article numbers (arts 23, 57, 65); current numbers after Act No. 52
  of 2025 are arts 80, 118 and later. Any Atlas authority record citing art. 57 should be updated.

## Verification

Adversarial verification, 2026-12-22 (verifier re-fetched the primary sources listed below in this session).

Re-checked and confirmed (about 30 claims):
- e-Gov API v2 metadata and text: GX Promotion Act No. 32 of 2023 promulgated 2023-05-19, current revision Act No. 52 of
  2025 in force 2026-04-01; art. 7(1) (FY2023-FY2032, notwithstanding Public Finance Act art. 4(1), within Diet-approved
  budget amounts, borne by the Energy Measures Special Account, incl. STMA 42-12-6(6)-(7) revenue loss); art. 8 (redemption
  by FY2050 from fossil fuel levy and specified operator burden charge); art. 9 (Energy Supply and Demand, Power Development
  Promotion, Advanced Semiconductor and AI-related Technology Accounts); original suppl. art. 2 (1,103,446,350,000 yen deemed
  GX bonds); arts 77, 80, 111(1)(viii), 118(2), 119(2).
- JBIC Act No. 39 of 2011 (promulgated 2011-05-02), current revision Act No. 38 of 2026 (promulgated 2026-06-17, in force
  2026-09-18); arts 1(2), 11, 13-2, 13-4, 13-5, 43-2 (competent minister = Finance Minister). Suppl. provisions of Act No. 41
  of 2016 dated 2016-05-18.
- Trade and Investment Insurance Act No. 67 of 1950; revision by Act No. 29 of 2026 (promulgated 2026-06-05, in force
  2026-07-31); art. 16-2 (specified underwriting guideline; definition of specified underwriting), art. 38-2 (special account),
  art. 39 (eleven classes of trade insurance).
- DBJ Act suppl. arts 2-12 to 2-20 (2-14: government equity to 2031-03-31; 2-20: disposal by 2041-03-31; 2-13: half of shares);
  Act No. 23 of 2015 dated 2015-05-20 and in force on promulgation; Act No. 36 of 2025 dated 2025-05-16.
- ICE Act arts 80, 82 (two-thirds), 84, 101, 107, 110(2) (2050-03-31), art. 2(13); current revision Act No. 29 of 2026 in force 2026-11-20.
- STMA art. 42-12-6(1)-(2) (Act No. 70 of 2021 start; 2028-03-31; 30 per cent depreciation; 3/8 and 5/10 per cent credits;
  20 per cent cap; 50 billion yen cap) and art. 10-5-5; revision Act No. 12 of 2026 (promulgated 2026-03-31).
- NEDO Act No. 145 of 2002 art. 15(1) items 1-5 (nuclear excluded; item 4 overseas demonstration).
- Shugiin bill-progress pages: 211-12 (Economy, Trade and Industry both Houses; amended in both; promulgated 2023-05-19, No. 32);
  217-24 (HR 財務金融 / HC 財政金融; 2025-05-16, No. 36); 221-3 (HR 財務金融 / HC 財政金融; 2026-03-31, No. 12); 221-15
  (Economy, Trade and Industry; 2026-06-05, No. 29); 221-30 (Cabinet Committees; 2026-06-17, No. 38).
- MOF: FILP Overview 2026 (FY2026 FILP plan industrial investment JBIC 1,650, DBJ 650, JIC 600 hundred million yen); DBJ
  material 2025-12-22 (June 2015 start; 270 decisions / 1 trillion 500.7 billion yen to end September 2025; FY2025 government
  equity 70.0 billion yen; FY2025 H1 12 / 123.3 billion yen; fund totals); JGB issuance plan FY2026 after supplementary
  (GX bonds 10,484 hundred million yen, initial and revised); UoP FY2025 note *1 (1.2 trillion) and FY2026 note *1 (1.0
  trillion) and legend; FY2023 allocation report (issue dates 2024-02-15/28; 799.5/799.8 billion yen; 1,594.7; 1,608.9;
  908.7; 756.4); FY2024 report (1,392.0; unallocated 156.2 as of end November 2025).
- GX Promotion Organization overview (operations from 2024-07-01; capital 2,766.6 hundred million yen; authorized corporation)
  and financial-support news list (eight decisions, dates as recorded).
- NEXI releases (Menengai 2024-10-15: USD 14.4m co-financing, USD 5.76m insured, Fuji Electric turbine/generator; CFE Mexico
  2024-03-29; Japan-US SII 2026-05-01: approx. USD 16m, 209m, 1.255bn; 2026-08-14: approx. USD 1.596bn, 1.474bn); JBIC
  Menengai release (USD 8.64m JBIC portion, signed October 8 [2024]).
- NEDO overview (established 2003-10-01; renamed April 2015; budget excl. funds 505.2 billion yen as of April 2026).
- JFC pages (72 million yen limits; 720 / 120 million yen direct / agency; base rate minus 0.65 per cent; solar 10 kW+ self-consumption).
- NEIS ledger: 22 rows carry JPN-JBIC-NEXI-ENERGY-EXPORTS (20 JBIC rows incl. the split JPN-304 row; 2 JOGMEC rows JPN-250/251); counts by tech match.

Corrections made:
- programs.yml: 2021-01-01 snapshots of JPN-GX-BONDS, JPN-GX-ORG-FINANCE and JPN-CN-INVESTMENT-TAX changed from
  status proposed / change not_applicable to not_yet_in_force / not_yet_in_force (Australian convention; no proposal was
  sourced at that date for the GX items).
- programs.yml JPN-GX-ORG-FINANCE funding: blank-amount row replaced by two budget_estimate rows (FY2025 supplementary
  45,000,000,000 yen; FY2026 initial 20,000,000,000 yen) identified from the UoP legend; not added to program_appropriations
  because the budget lines were not read.
- programs.yml JPN-DBJ-SPECIFIED-INVESTMENT: Green Investment Promotion Fund totals attributed (22 / 107.7 billion yen);
  effective_date and valid_from set to 2015-05-20 (Act No. 23 of 2015 promulgated and in force); history entry corrected
  (the date is the Act's promulgation date, not an ordinance date); non-standard fiscal_year 'cumulative to 2025-09-30'
  replaced by fiscal_year '2025' with period.
- programs.yml JPN-CN-INVESTMENT-TAX eligibility: higher credit tiers are different Cabinet-Order categories (SMEs 10 per cent
  for 'significantly' reducing equipment; others 8 per cent for 'particularly significantly' reducing equipment); text fixed.
- program_authority.csv: deleted row JPN-JBIC-NEXI-ENERGY-EXPORTS / jp_ice_act / amends (the ICE Act does not amend the
  program; the amending Act No. 29 of 2026 is a different instrument; it is covered by the NEXI Act row and history).
- institution_program_role.csv: committee ids renamed to the parliament batch ids (jp_hr_economy_industry ->
  jp_hr_economy_trade_industry; jp_hc_fiscal_finance -> jp_hc_financial_affairs); added jp_mof regulator row for JBIC
  (JBIC Act art. 43-2).
- program_appropriations.csv: limitations now state that enactment of the FY2025/FY2026 special account budgets without
  change to the FILP lines was not checked.

Residual concerns:
- FILP plan lines recorded as fiscal_measure appropriated (as the brief allows) although vocab.yml's comment on 'authorized'
  mentions 'FILP plan limits'; the merge step should apply one convention across batches.
- The JBIC FY2026 FILP line (165.0 billion yen) is described in the FILP Overview as for the Japan-US Strategic Investment
  Initiative and overseas expansion; attaching it to an energy-export program depends on the P1 scope decision.
- JP-SA-ENERGY-SUPPLY-DEMAND is also minted in staging batch prog_renewables_grid; reconcile at merge. Budget legislation
  ids jp-fy2025-special-account-budget / jp-fy2026-special-account-budget do not exist in any staging batch yet.
- Not re-checked: GX support criteria content, Kyoto Fusioneering/JEPLAN/SUN METALON release bodies, JIC news list, NEXI
  art. 16-2 designations, STMA suppl. art. 56 of Act No. 12 of 2026, FY2024 auction sizes (approx. 350 billion yen).
