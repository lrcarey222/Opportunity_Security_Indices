# Federal spending tracker: methodology (draft, 2026-11-28)

Tracks US federal support for energy industrial policy directly from government spending data, by technology,
supply-chain stage and instrument, so that the GTA NIPO view of the United States (award-by-award announcements) can be
set beside what Congress authorized, what was appropriated, what agencies obligated and paid out, and what the tax
code is estimated to cost. Technologies and stages are NIPO's six-stage cells (11 headline technologies x Extraction,
Refining, Components, Assembly, Deployment, Recovery); instruments are the archetypes of
`config/industrial_policy/instruments.csv`, each with its GTA intervention type, so every federal dollar lines up with a
NIPO entry and with the Industrial Policy Strength records (`data/reference/industrial_policy/us_pilot/records.yml`).

## 1. What earlier trackers did

**RMI, "Congress's Climate Triple Whammy" (August 2022) and its workbook** ("Federal Spending on Climate 1990-2029").
Average annual federal climate spending = GAO-18-223 agency series (FY1993-2017) + JCT tax expenditure estimates +
129 hand-coded provisions of IIJA, CHIPS and IRA, each with an amount, authorization vs appropriation, a funding category
(Science / Technology), an S-curve innovation stage (Research, Applied Innovation, Early Adopters, System Integration,
Market Expansion), supply push vs demand pull and an instrument. Headline: CHIPS USD 54bn (authorizations), IIJA USD 98bn,
IRA USD 362bn (appropriations and tax credits together). Three points carried into this tracker:
- the provisions list is reused as the statute layer (`config/federal_spending/legislation_provisions.csv`), with NIPO
  cells and archetypes added;
- row 65 (Office of Clean Energy Demonstrations, USD 21.5bn) is an umbrella over rows 47, 49, 52, 59, 60, 61, 63 and 64,
  so the IIJA total double counts about USD 20bn; it is kept but not counted (IIJA in-scope total USD 76.4bn);
- the IRA figure mixes USD 91.6bn of appropriations with USD 270.6bn of 2022 JCT tax-credit scores; here they are separate
  ledgers. 45X is a production credit (coded as an investment credit in the workbook).

**GAO-18-223, Climate Change: Analysis of Reported Federal Funding (April 2018).** OMB's climate change funding reports to
the appropriations committees, FY1993-2017, in four categories (Clean Energy Technology, Science, International
Assistance, Natural Resources Adaptation). "Funding" is budget authority (proposed, not enacted, in FY2011 and FY2017);
ARRA and tax expenditures are excluded from the series; a small adjustment removes programmes counted in two categories.
94% of reported funding sat in multi-purpose programmes. OMB has issued no report since, so the series ends in FY2017
and must not be spliced onto account data without a break.

**Later GAO work** uses agency accounting data checked against Treasury (CARS), not USAspending: GAO-26-109087 (DOE and
USDA IIJA/IRA budget authority, rescissions, obligations and disbursements to 30 September 2025), GAO-26-108434 and
GAO-26-108084 (EPA), GAO-25-107704 (the 21 IRA energy tax expenditures; IRS data exist for few of them), GAO-25-106748 and
GAO-26-107997 (OCED). GAO-24-106214 documents USAspending gaps (missing agencies, unreported OTAs, inconsistent DEFC use).

**Other trackers.** The Rhodium / MIT Clean Investment Monitor models tax credits bottom-up from activity and takes
grant and loan outlays from SF-133 by Treasury account, applying in-scope shares to mixed accounts and booking LPO loans at
subsidy cost. EIA's subsidy reports (FY2016-2022) key direct spending on assistance listings in USAspending and tax
expenditures on Treasury estimates. Brookings, Atlas Public Policy and the White House Invest.gov dataset track announced
awards (not obligations); the Invest.gov Program Inventory (497 IIJA/IRA/CHIPS programmes with amount, period of
availability, statute section, assistance listing and, for most, TAS) is the best programme list. CBO/JCT scores are
projections and were revised up sharply (2022 energy credits about USD 271bn to 2031; JCT 2023 re-estimate about
USD 660bn), and OBBBA (P.L. 119-21, 2025) repealed or phased down many credits and rescinded unobligated IRA balances.

## 2. Design: five ledgers that are never added together

| Ledger | Source | Unit | Notes |
|---|---|---|---|
| Authorized / enacted | Statute: `legislation_provisions.csv` (RMI 2022 provisions, mapped) | Amount in law | CHIPS amounts are authorizations; IIJA and IRA are appropriations; tax credits are 2022 scores |
| Appropriated | USAspending File A `budget_authority_appropriated_amount` by TAS and fiscal year | Budget authority | File A has no DEFC: IIJA budgetary resources come from the DEFC endpoint by agency (split across accounts by IIJA obligations); CHIPS is its own account (013-0520) |
| Obligated | USAspending File B `obligations_incurred` by TAS x program activity x object class x DEFC | Obligations, fiscal year to date at period 12 | Direct funding only (reimbursable work for other agencies dropped) |
| Outlaid | File B `gross_outlay_amount_FYB_to_period_end` | Gross outlays | Plus Treasury Table 5 outlays for refundable and elective-pay credits |
| Tax expenditure | Treasury OTA tables (FY2023-FY2027 editions), Table 1 revenue loss and Table 5 outlays | Estimated revenue loss | Each edition's first year is the nearest-to-actual estimate; later years are projections; not additive |

**Data.** `scripts/47_pull_federal_spending.R` requests USAspending account downloads (File A account balances and
File B object class x program activity) for the agencies in `config/federal_spending/agencies.csv` (DOE, EPA, Commerce,
DOT, Interior, USDA, Treasury, GSA, HUD, Ex-Im, and DoD's Defense Production Act accounts), FY2018-2025; IIJA (DEFC Z
and 1) totals by agency (the federal-account breakdown times out at the API gateway and is saved only when it answers);
and the Treasury tax expenditure workbooks.

**Legislation** (`legislation_rules.csv`, first match):
- DEFC Z or 1 = IIJA.
- CHIPS = the CHIPS for America Fund (013-0520), NIST program activities labelled CHIPS, and 48D elective payments
  (020-0962). CHIPS lines carry DEFC Q; DEFC 8 belongs to an unrelated Justice account.
- IRA = program activities labelled Inflation Reduction Act; Treasury's elective-payment and point-of-sale clean-vehicle
  accounts (020-0963/0964/0965); HUD's Green and Resilient Retrofit Program (086-0482); DOE, EPA and USDA accounts first
  available in FY2022 for three to ten years; and DOT, Interior, Commerce, Treasury and GSA accounts first available in
  FY2022 for five years or more. The five-year floor keeps out normal FAA, NOAA and IRS multi-year money (2022/2024).
  HUD's normal accounts run for several years too, and DoD's DPA Fund is not IRA money (the IRA's DPA funds sit in DOE's
  089-0360), so both are left to base.
- Everything else = base (annual and permanent) appropriations.

**Technology, stage and instrument** (`program_map.csv`): one row per federal account and program-activity regex (the
most specific row wins; agency defaults such as `012-*` mark the rest out of scope) gives the NIPO cells with shares,
the archetype, the RMI innovation stage, the scope (in = the 11 technologies; adjacent = buildings efficiency, CCUS,
industrial decarbonisation, bioenergy, hydropower, fusion, cross-cutting energy RD&D, basic energy science; out = defence,
cleanup, other science, regulators, power-marketing operations paid by ratepayers) and the US policy records the line
funds. The object class (`object_class_map.csv`, OMB A-11) separates support (grants, R&D contracts, laboratory
operations, procurement, federal investment, loans) from overhead (personnel, travel, rent), and a map row can switch the
archetype by object class (an R&D office's grants vs its contracts). An optional `defc_regex` limits a row to one law's
money: FHWA's "Highway Infrastructure Programs" line mixes IIJA Division J (which includes NEVI) with annual and COVID
relief appropriations (which do not). Archetypes map to GTA intervention types (`archetype_gta_map.csv`). The map is
generated by `scripts/utils/fs_config/gen_program_map.py` from its DOE rows, `pm_epa_usda.py` and
`pm_other_agencies.py`; edit those and regenerate rather than editing the CSV.

**Budget authority** by TAS is split across cells in proportion to the TAS's direct support obligations (all years
pooled), falling back to the federal account's mix; each row records its basis.

**Tax expenditures** (`tax_expenditure_map.csv`) map each Treasury line to cells (45X to components and assembly, 48C to
assembly, 45/45Y and 48/48E to deployment, 45V, 45U, 30D/25E/45W, 25D...). Splits of technology-neutral credits are
assumptions until IRS or Treasury publish credit claims by technology.

### 2b. Award level: loans, EPA and DOT

`scripts/49_pull_federal_awards.R` pulls USAspending prime award summaries for the rows of `award_pulls.csv`: DOE loans
and loan guarantees (LPO Title 17 and ATVM, assistance listing 81.126, since FY2010), USDA energy listings (REAP,
New ERA, PACE, rural electric loans, Rural Energy Savings, high energy cost grants, biorefinery), Ex-Im, EPA
assistance since IIJA, and the awards funded from two DOT accounts (`tas_codes`: FHWA 069-0548, FTA 069-2812). Loan pulls also keep transactions. Each award carries recipient, assistance listing, description,
obligations and outlays, loan face value and subsidy cost, the Treasury accounts and program activities funding it, and
DEFCs.

- **Technology** comes from `award_rules.csv` (first match by priority): recipient rules for DOE loans, because all of
  them share one assistance listing (Vogtle's owners to nuclear, BlueOval SK, StarPlus and Ultium to battery cells,
  Redwood to recycling, utility 1706 loans to each utility's programme mix); assistance-listing titles for EPA and USDA
  (Solar for All, GGRF lending funds, clean school bus, heavy-duty vehicles, ports, REAP, New ERA, PACE). Uncertain
  borrowers (ANDP Holdco's 2026 commitments) stay Unclassified rather than guessed.
- **Programme and law** come from `award_programs.csv` (loan-number prefixes: A = ATVM, EIR = section 1706, TE = tribal),
  the award's DEFC (Z or 1 = IIJA), or its funding Treasury account through the legislation rules.
- **Loans** add two ledgers, `loan_face_value` (credit volume) and `loan_subsidy_cost`, by commitment year. Face value is
  not spending and is never added to the obligation ledgers. USAspending restates the full face value on every
  modification and the award summary adds them up (DOE's loans summed to USD 241bn), so face value and subsidy cost come
  from each award's latest non-zero transaction (the transactions endpoint; `loan_face_peak` keeps the largest), and
  where a conditional commitment and its closing are two awards for the same borrower and loan number (BlueOval SK, loan
  A1031) only the latest counts. DOE's portfolio then totals USD 157.5bn of face value and USD 6.0bn of subsidy cost
  (FY2010-2026, including 2025-26 conditional commitments).
- **Gaps found.** New ERA (USD 9.7bn) and PACE (USD 1bn), listed under 10.859 in the Invest.gov inventory, had no awards
  in USAspending's award data on 2026-11-28; their money shows only in USDA account data. ANDP Holdco's five 2026
  conditional commitments (USD 17.5bn) are not identified by technology. Ex-Im's Project Vault appears as two awards on 2 February 2026 (USD 10.0bn and 8.2bn, subsidy cost moved between them in the first modification) against a USD 10bn announced facility: possibly one loan recorded twice; both are kept and flagged. USDA rural electric loans (10.850) total USD 51bn of face value FY2018-2026.
- **EPA accounts** report program activity as "UNKNOWN", so their account lines carry `AWARD_MIX`: each line is split by
  the cell mix of the awards funded from the same Treasury account (then federal account). One account (STAG) holds IIJA
  water money and the IRA's GGRF (068-2022/2024-0103), which is why the TAS comes first. Lines with no awards behind them
  (operations) stay unclassified.
- **File C for the DOT accounts.** An award summary gives an award's total across every account that funds it (FTA
  formula awards carry USD 54bn, mostly from other accounts), so for account-filtered pulls scripts/49 also downloads
  File C (award financial: award x Treasury account x DEFC x program activity, with listing and description) for FY2022-26
  into `usaspending_award_financial/`. Its IIJA sums match File B within 4% a year. Each File C row is classified by the
  award rules (`rules_dot.py`) and AWARD_MIX lines take, first hit: the same fiscal year's IIJA-only mix of their TAS,
  the pooled IIJA mix, the same year's all-money mix, then the pooled TAS and federal-account mixes. Year keys matter:
  FHWA gave NEVI its own listing (20.277) only in FY2026, when most NEVI obligations were made; before that NEVI
  projects sit under 20.205 and are found by description (NEVI, electric vehicle, charger).

### 2c. The other agencies (DOT, Interior, Commerce, Treasury, GSA, HUD, DoD)

Rows in `scripts/utils/fs_config/pm_other_agencies.py`. Rules: follow NIPO where it has a record; regulators and safety
enforcers (BSEE, PHMSA, FAA, NHTSA) are out, as FERC and NRC are; where one line bundles an energy programme with
others, split it by the awards it funds (File C, sec. 2b) where they are pulled, otherwise use the statutory share of the
line's appropriation (low or medium confidence: a budget-authority share misstates obligations when one programme
obligates faster than the rest); agency defaults (`069-*` ...) mark the rest out.

| Line | Treatment | FY2022-25 obligations in scope |
|---|---|---|
| FHWA highway infrastructure programmes, IIJA money only (069-0548, DEFC Z/1) | Split by File C awards: NEVI (20.277, and NEVI / charging projects under 20.205) and Joint Office awards via DOE listings to EV deployment; bridges and the rest out | NEVI and Joint Office USD 1.30bn obligated, 0.39bn outlaid (the 10.6% statutory share gave 2.16 / 0.93); with CFI USD 1.49bn (NIPO USD 7.5bn) |
| FHWA charging and fueling infrastructure grants (069-8083) | EV 90%, hydrogen 10% | in the line above |
| FTA IIJA transit infrastructure grants (069-2812) | Split by File C awards: bus awards (20.526) by fleet type in their descriptions: battery-electric and zero-emission to EV deployment, hydrogen fuel-cell half EV half hydrogen, CNG / hybrid / diesel to Transport (non-EV) (adjacent), Low-No awards naming no fleet 75% EV; ordinary buses, State of Good Repair and other transit out | Zero-emission USD 2.30bn obligated, 1.19bn outlaid (the 51% statutory share gave 3.12 / 1.62); CNG and hybrid USD 0.69bn adjacent |
| PHMSA natural gas distribution grants (069-1402) | Gas deployment (leak-prone main replacement) | USD 0.8bn |
| OSMRE AML reclamation (014-5015) and orphaned wells (014-2641) | Coal / oil and gas recovery, as NIPO's AML record | USD 3.4bn AML (NIPO 11.3bn); USD 1.8bn wells |
| BLM energy and minerals, BOEM, USGS energy and minerals | Fossil extraction and offshore wind under permitting_reform; USGS as public data | about USD 1bn |
| CHIPS for America Fund and NIST CHIPS lines, 48D elective payments | Semiconductors (adjacent) | USD 31.9bn; 48D USD 2.3bn |
| EDA coal and nuclear closure communities | Coal / Nuclear recovery, as NIPO's ARC POWER record | USD 0.2bn |
| Treasury elective payments (6417) and point-of-sale clean vehicle credits | Credit cells as in the tax-expenditure map; also in the TE outlay ledger, never added | EV USD 5.8bn; 45X USD 2.3bn; 48 USD 0.7bn |
| GSA Federal Buildings Fund IRA | Low-embodied-carbon materials 64% (industrial decarbonisation), green buildings 36% | USD 1.8bn |
| HUD Green and Resilient Retrofit Program (086-0482) | Buildings efficiency | USD 0.9bn |
| DoD DPA Fund (097-0360) | 3% battery, aluminium and magnet materials (share of the 97 largest awards), rest defence | USD 0.08bn (NIPO 0.23bn) |
| USDA IRA 22004 New ERA (012-1230) | New ERA mix (absent from award data, present here) | USD 7.5bn |

The USDA rural electric programme account's subsidy and re-estimate lines take the rural electric award mix with 15% out
for telecom, since the loans themselves sit in financing accounts that award mixes do not reach.

**IIJA budget authority** (`iija_budget_authority.csv`, `iija_reconciliation.csv`): File A has no DEFC, so each agency's
cumulative IIJA budgetary resources from the DEFC endpoint are split across cells by its IIJA support-obligation mix. The
reconciliation sets them beside File A and File B: DOE USD 63.8bn of budgetary resources (File A by obligation mix USD
47.0bn; GAO USD 56.0bn through FY2025), DOT USD 563bn (USD 10.3bn in or adjacent), Interior USD 30.1bn (USD 10.6bn).
Corps of Engineers, FCC, DHS and HHS IIJA money (USD 41bn) is outside the pull and stays unmapped.

**Link to NIPO and the policy records** (`ips_record_links.csv`): for each US policy record funded by a mapped line, the
obligations and outlays of the line's in-scope cells beside the NIPO award value the record carries. A line that funds
several records is shown in each (flagged), so these are not added.

## 3. Validation (DOE, through 30 September 2025)

| | This tracker (File A/B) | GAO-26-109087 |
|---|---|---|
| IIJA obligations | USD 30.6bn | USD 30.2bn |
| IIJA outlays | USD 4.3bn | USD 4.3bn disbursed |
| IRA obligations | USD 21.7bn | USD 20.8bn |
| IRA outlays | USD 2.4bn | USD 2.3bn disbursed |
| IRA budget authority (after OBBBA rescission) | USD 22.9bn | USD 35.5bn less 13.5bn rescinded = 22.0bn |
| IIJA budget authority | USD 47.0bn (File A by obligation mix); USD 63.8bn cumulative budgetary resources (DEFC, to date) | USD 56.0bn |

## 4. What NIPO and the accounts each see

NIPO records announcements and awards; the accounts record obligations and payments. The link table makes the gap
visible: DOE battery loans carry USD 27.9bn of loan face value in NIPO but USD 2.9bn of credit subsidy cost in the
accounts (the budget scores the expected loss, not the loan); Regional Clean Hydrogen Hubs carry USD 7bn of selections
in NIPO against USD 0.2bn obligated; GRIP USD 10.5bn selected, USD 9.3bn obligated, USD 0.25bn paid out. NIPO has no
entries for most RD&D programmes (solar, wind, geothermal, vehicle and grid R&D), the Strategic Petroleum Reserve or
the uncapped tax credits, which the accounts and Treasury tables supply.

## 5. Limitations and next steps

- **Mixed program activities.** Some lines are catch-alls (EERE "Infrastructure Investment and Jobs Act", OE IIJA, EPA's
  program activities are mostly "UNKNOWN"). Their shares are assumptions marked low confidence; the fix is award-level
  data (File C and D1/D2 by assistance listing), which also gives recipients and places.
- **Loans.** Account data hold subsidy cost and re-estimates, not face value; take face value from award data (D2
  `face_value_of_loan`) or the LPO portfolio, as a separate credit-volume measure.
- **Rescissions and terminations.** OBBBA rescissions appear as budget authority adjustments; EPA's terminated GGRF and
  other grants show as deobligations. A rescission column is still to add.
- **Tax credits** are estimates by provision and edition, with assumed technology splits.
- **Statutory shares.** The DPA Fund's materials share and GSA's IRA split are shares of appropriations, not of
  obligations. NEVI and Low-No used statutory shares (10.6%, 51%) until 2026-11-29; File C award data replaced them and
  cut both (NEVI USD 2.16bn to 1.30bn obligated in FY2022-25, zero-emission buses USD 3.12bn to 2.30bn). FTA formula
  awards that mention zero-emission buses stay out, because their IIJA money cannot be told apart from the rest; and
  the File C pull covers only the two DOT accounts (CFI in 069-8083 keeps its program-activity row).
- **Scope.** Agencies outside the list (NSF, NASA, DHS, Corps of Engineers, TVA, DFC, ARC) are not pulled; DoD only for DPA.
- **Units.** Nominal dollars, federal fiscal years.

## 6. Run

```
Rscript scripts/47_pull_federal_spending.R --years 2018:2025      # raw files in data/raw/federal_spending (one request stream)
Rscript scripts/49_pull_federal_awards.R                           # award summaries, loan transactions, File C for tas_codes pulls (after 47, never alongside)
Rscript scripts/48_build_federal_spending.R                        # outputs in data/processed/federal_spending
python -I scripts/utils/fs_config/gen_program_map.py config/federal_spending/program_map.csv \
  scripts/utils/fs_config/pm_epa_usda.py scripts/utils/fs_config/pm_other_agencies.py            # after editing map rows
python -I scripts/utils/fs_config/gen_award_rules.py config/federal_spending \
  scripts/utils/fs_config/rules_exim.py scripts/utils/fs_config/rules_dot.py \
  scripts/utils/fs_config/rules_epa_usda.py                                    # after editing award rules (DOT before EPA/USDA)
```

The statute table was generated from the RMI workbook (`scripts/utils/fs_import_rmi_provisions.py`); edit
`legislation_provisions.csv` directly from now on. Tests: `tests/testthat/test-federal-spending.R`.
