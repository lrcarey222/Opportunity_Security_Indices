# Staging batch accounts_budget: accounts, appropriations and tax expenditures (Japan)

As of 2026-12-21. Sources read on 2026-12-21 and 2026-12-22. Descriptive only.

## What this batch contains

- `appropriations_accounts.yml`: 23 accounts.
  - The Energy Measures Special Account (JP-SA-ENERGY) and its four accounts under Special Accounts Act art. 87:
    - JP-SA-ENERGY-SUPPLY-DEMAND
    - JP-SA-ENERGY-POWER-DEVELOPMENT
    - JP-SA-ENERGY-NUCLEAR-DAMAGE
    - JP-SA-ENERGY-AISEMI
  - The GX budget item of the Energy Supply and Demand Account, JP-SA-ENERGY-SUPPLY-DEMAND-GX (脱炭素成長型経済構造移行推進対策費).
    - GX is not a separate account in law.
    - GX-bond-financed items sit inside three accounts: Supply and Demand, Power Development Promotion, and Advanced Semiconductor and AI.
    - The record therefore covers the item, not an account.
  - The FILP Special Account Investment Account (JP-SA-FILP-INVESTMENT).
  - Nine FILP lines, one per agency and component:
    - industrial investment: JBIC, JOGMEC, DBJ, JIC
    - fiscal loans: JBIC, JFC, OCCTO
    - government guarantees: JBIC, JIC
  - Five multi-year funds:
    - NEDO Green Innovation Fund
    - NEDO Post-5G fund
    - NEDO Specified Semiconductor Fund
    - NEDO ESPA Supply Assurance Support Fund
    - JOGMEC ESPA Supply Assurance Support Fund
  - Two general account lines taken from MOF supplementary-budget outlines:
    - CEV support
    - critical minerals
- `program_appropriations.csv`: 102 rows (3 tax-credit rows moved to these notes by the verifier).
  - Enacted lines only, from initial and supplementary budgets FY2023-FY2026, plus FILP plan lines.
  - Fiscal measures used:
    - `appropriated`: budget items, fund-creation grants, FILP industrial investment.
    - `loan_authority`: FILP fiscal loans and FILP government guarantees. A guarantee limit is exposure, not spending.
  - Supplementary rows hold the addition in that supplementary budget, not the revised total.
- `program_budget_account.csv`: 42 links.
- `sources.csv`: 44 sources (38 cited in records).
  - MOF budget documents, FILP plans, MOF budget books (bb.mof.go.jp), the MOF report on special tax measures (租税特別措置の適用実態調査), e-Gov law texts and NEDO.
  - Six sources are cited only in these notes: jp_mof_stm_report_fy2025_xlsx, jp_egov_nexi_act_text, jp_mof_budget_fy2023_supp1_ga_pdf, jp_mof_fy2026_supp1_outline_pdf, jp_mof_stm_report_fy2024_xlsx and jp_mof_stm_report_fy2025_summary_pdf.
- Legislation ids for budgets are those minted by the `leg_other_budgets` batch, for example:
  - jp-fy2023-sa-budget-2023
  - jp-fy2024-ga-supp1-2024
  - jp-fy2025-sa-supp1-2025
  - jp-fy2026-ga-budget-2026

  FILP lines carry the special account budget id, because FILP industrial investment is spent from the FILP Special Account.
  - FILP plan for FY2023 initial: read from the FY2024 plan table, 5年度 columns.
  - FILP plan for FY2025 initial: read from the FY2026 plan table.
  - Supplementary additions: read from the FILP 補正 tables.

## Method and reading rules

- Unit conversions to yen, without rounding beyond the source:
  - 億円 x 100,000,000
  - 百万円 x 1,000,000
  - 千円 x 1,000

  MOF fund lists and FILP tables round to 100 million yen. The MOF points documents give one decimal.
- MOF special-account explanations print the previous year in two columns:
  - previous-year initial, in parentheses;
  - previous year after the supplementary budget, outside the parentheses.

  This was confirmed by matching: FY2024 initial 476,089 plus the supplementary 196,961 equals the 673,050 shown in the FY2025 document.
- Budget items (項) that finance several projects are recorded with a limitation note: "program share not established". Examples are NEDO and JOGMEC operating grants, the GX item and the supply-demand structure advancement item.
- Project-level amounts from the MOF points documents are recorded when MOF names the project, for example geothermal surveys, offshore wind surveys, perovskite supply chain and CEV.
- Fund appropriations are recorded in the year the money was appropriated into the fund, never again when the fund spends.
- Agency-wide FILP amounts are recorded once:
  - JOGMEC industrial investment is under JPN-JOGMEC-MINERALS. It is shared with JPN-JOGMEC-UPSTREAM, which has a link row only.
  - JBIC and JFC amounts are whole-agency.
- Tax expenditure figures (now in the program funding table below) come from the MOF report on the application of special tax measures, submitted to the 221st Diet in February 2026.
  - The figures are 適用総額, which for a tax credit is the credit amount claimed. The report's notes say so.
  - Single corporations, group-tax-sharing corporations and legacy consolidated groups are summed within the same measure. The components are in the note.
  - The summary table has one numeric block per measure, labelled ⑴⑵⑶ in the report's own column F. In the FY2025 report these labels do not line up with the article text paragraphs. Block ⑶ is the carbon neutrality (CN) investment measure: its FY2022 and FY2023 numbers are identical in the February 2025 and February 2026 reports, and it has FY2021 data, when the strategic production credit did not exist yet.

## Could not fetch or not read

- meti.go.jp and enecho.meti.go.jp returned 403 (WebFetch, including the METI fund page 2023fykikin.html). METI budget PR documents (事業別 PR資料) were not read, so:
  - The FY2023 supplementary GX item of 1,039,598,407 thousand yen is not split by project. The budget book names CEV, home insulation, and NEDO funds for semiconductor supply chain, post-5G and battery supply chain.
  - The FY2023 supplementary amounts for the Specified Semiconductor Fund, the Post-5G fund and the ESPA funds are not recorded.
    - Exception: the battery line of 2,658.0 hundred million yen, cited in the FY2024 MOF points document.
- MOF FY2023 budget pages are archived (fy2023.html redirects; WARP is a JavaScript app; Wayback returned 429).
  - FY2023 initial figures come from the FY2023 MOF points PDF, whose text layer is garbled: page 5 was read from a rendered image.
  - Some FY2023 figures come from the previous-year columns of the FY2024 explanation.
  - FY2023 supplementary figures come from the budget book PDFs on bb.mof.go.jp.
- The FY2026 FILP explanation (zt001) has a garbled text layer. The verifier read the OCCTO page from a rendered image (see Verification).
- No hydrogen CfD line (JPN-H2-CFD) was found in the MOF budget documents read. The price-gap support is reported elsewhere as multi-year contract authority (国庫債務負担行為). The FY2025 supplementary special account budget adds 国庫債務負担行為 for the Energy Special Account (limit 555,674 million yen, per the explanation p. 67), but its purpose was not itemised in the pages read.
- Tax expenditures:
  - Strategic sectors domestic production credit (JPN-STRATEGIC-PRODUCTION-TAX): the February 2026 report has a block ⑷ for art. 42-12-7 (semiconductors and specified competitiveness-strengthening products together). It shows 0 applications and no amount for business years ending in FY2024. Later use would appear in the February 2027 report.
  - Eco-car measures (vehicle weight tax and environmental performance levy): not covered by this corporate-tax report. No MOF revenue-loss estimate was found. Not recorded.
- The GX 20 trillion yen envelope and the AI and semiconductor framework envelope were not fetched from a primary source and are not recorded.

## Program funding entries for program batches (not appropriations)

| program_id | measure | amount | period | source |
|---|---|---|---|---|
| JPN-GX-BONDS | authorized (GX bond issuance limit in the FY2023 special account budget general provisions, under GX Promotion Act art. 7(1)) | 506,149,310 thousand yen, raised to 1,547,783,267 thousand yen by the FY2023 supplementary budget | FY2023 | jp_mof_budget_fy2023_supp1_sa_pdf, general provisions amendment art. 9 (book p. 3) |
| JPN-GX-BONDS | budget_estimate (GX bond revenue, 脱炭素成長型経済構造移行公債金, Energy Supply and Demand Account) | 663,281 / 725,803 / 1,048,419 million yen initial; supplementary +737,888 (FY2024) and +628,325 (FY2025) | FY2024 / FY2025 / FY2026 | jp_mof_fy2024_supp1_explanation_pdf p. 51; jp_mof_fy2025_supp1_explanation_pdf p. 53; jp_mof_budget_explanation_fy2026_sa p. 72 |
| JPN-GX-BONDS | budget_estimate (GX refunding bond revenue in the Debt Consolidation Fund Special Account) | 1,103,446,350 thousand yen | FY2023 | jp_mof_budget_fy2023_supp1_sa_pdf p. 45 |
| JPN-SEMICONDUCTOR-FUNDS / JPN-RAPIDUS | budget_estimate (advanced semiconductor and AI technology bond revenue, AISEMI account) | 25,627 million yen (FY2025 supplementary); 787,213 million yen (FY2026) | FY2025-FY2026 | jp_mof_fy2025_supp1_explanation_pdf p. 56; jp_mof_budget_explanation_fy2026_sa p. 74 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS (or a NEXI program) | authorized (FY2026 budget general provisions: limit on government bonds delivered to NEXI for the Japan-US strategic investment initiative; a bill capping the total at 3 trillion yen was planned at the time of the document) | 1,780,000 million yen | FY2026 | jp_mof_budget_points_fy2026_meti p. 7 |

Tax credit amounts for JPN-CN-INVESTMENT-TAX (measure tax_expenditure_revenue_loss; not budget lines):

| business years ending in | total (yen) | components (thousand yen) | source |
|---|---|---|---|
| FY2022 | 5,046,333,000 | single 3,925,747; group-tax-sharing 557,357; consolidated 563,229 | jp_mof_stm_report_fy2025_xlsx, art. 42-12-7 block ⑶② |
| FY2023 | 11,701,139,000 | single 10,207,483; group-tax-sharing 1,493,656 | same |
| FY2024 | 2,589,133,000 | single 1,504,708; group-tax-sharing 1,084,425 | same |

These are credit amounts claimed in corporation tax returns (適用総額), not a revenue-forgone estimate against a benchmark. The 50% special depreciation option is not included. Totals are summed by the agent; MOF prints the components only.

NEXI bond row: the legal basis is enacted. Trade and Investment Insurance Act supplementary provisions art. 3 (in the text in force from 2026-07-31, after Act No. 29 of 2026) allows bonds up to 3 trillion yen to be delivered to NEXI until 2029-03-31, within the amount set in each budget (jp_egov_nexi_act_text). Whether any bonds have been delivered or cashed was not checked.

Enacted lines found but not attributed to a master program (for program batches to decide):

- FY2025 supplementary: general account "日米戦略的投資イニシアティブ（JBIC・NEXI財務基盤強化）", 3,700 hundred million yen. Source: jp_mof_fy2025_supp1_outline_pdf p. 2, III.2.
- FY2025 supplementary Post-5G fund line for quantum computers: 772 hundred million yen.
- FY2025 supplementary ESPA fund (electronic components): 12 hundred million yen.
- FY2025 initial JST fund 革新的GX技術創出事業基金 (Energy Special Account): 295 hundred million yen. Source: jp_mof_fy2025_funds_list_pdf.
- Steel and chemicals process conversion, GX: 327 (FY2024), 256 (FY2025), 417 (FY2026) hundred million yen.
- Next-generation aircraft, GX: 81.0 hundred million yen (FY2025).
- AI robotics multimodal foundation model development: 3,873.0 hundred million yen (FY2026; AISEMI account NEDO GX operating grant 387,300 million yen).
- FY2026 critical-mineral general account lines:
  - supply-chain resilience project: 49.7 hundred million yen
  - JOGMEC grant: 44 hundred million yen
  - rare-metal development base: 15 hundred million yen
- Power-source siting grants: 744.6 / 760.4 / 777.4 / 793.8 hundred million yen for FY2023-FY2026.

## Open questions

- P1: Split of the FY2023 supplementary GX item (1.04 trillion yen) by project and fund. It needs the METI PR documents or the bb.mof.go.jp 各目明細 CSVs at sub-item (目) level.
- P1: Account id reconciliation at merge. See the next section.
- P1: The prog_trade_security_semis batch attributes the whole AISEMI item 先端半導体・人工知能関連技術対策費 to JPN-SEMICONDUCTOR-FUNDS: 11,500 million yen in FY2025 and 674,804 million yen in FY2026. This batch records the Post-5G fund grants:
  - FY2026: 673,820 million yen. This sits within the FY2026 item, so the two rows are not additive.
  - FY2025: 161,700 million yen. This is larger than the 11,500 item, so in FY2025 the fund grant was probably carried mainly by the GX transfer item of the AISEMI account (179,700). Keep one basis.
- P2: Share of the FY2026 OCCTO FILP loan for grid as opposed to generation, and its relation to the grid master plan.
- P2: Channel of the FY2024 and FY2025 supplementary critical-mineral lines (922 and 937 hundred million yen): JOGMEC equity, grants or funds?
- P2: Next-generation reactor line for FY2024. It is recorded as the Power Development Promotion Account GX item total (56,310 million yen), ai_extracted.
- P3: Effect of the House of Representatives amendment of the FY2024 general account supplementary budget, and of the Diet amendments of the FY2025 budget, on the lines recorded. The leg_other_budgets batch reports the METI and Energy Special Account lines as unchanged for FY2025.
- P3: Legal basis inside the NEDO Act of the Green Innovation and Post-5G funds. Possibly art. 16-3 (特定公募型研究開発業務基金); not confirmed.
- P3: Revenue-loss estimates for eco-car measures, and application data for the strategic production credit after FY2024.

## Corrections for existing records

Account id reconciliation:

| id used elsewhere | batch | canonical id |
|---|---|---|
| JP-FUND-GREEN-INNOVATION | another batch | JP-FUND-NEDO-GI |
| JP-FILP-INDUSTRIAL-INVESTMENT | prog_fossil_h2_carbon | JP-SA-FILP-INVESTMENT (the Investment Account) or JP-FILP-INVESTMENT-JOGMEC (the JOGMEC line) |

Other ids are adopted unchanged:

| id | batch |
|---|---|
| JP-SA-ENERGY-SUPPLY-DEMAND | prog_finance, prog_renewables_grid, prog_fossil_h2_carbon |
| JP-SA-ENERGY-POWER-DEVELOPMENT | prog_nuclear |
| JP-SA-ENERGY-AISEMI | prog_trade_security_semis |
| JP-FUND-NEDO-POST5G | prog_trade_security_semis |
| JP-FUND-NEDO-SPECIFIED-SEMICONDUCTOR | prog_trade_security_semis |
| JP-FUND-NEDO-ESPA | prog_minerals_batteries_ev |
| JP-FILP-INVESTMENT-JBIC, JP-FILP-INVESTMENT-DBJ, JP-FILP-INVESTMENT-JIC | prog_finance |

JP-SA-ENERGY-SUPPLY-DEMAND has a duplicate record in prog_finance. Its content is consistent with this batch's record: GX Promotion Act arts 7 and 9.

Legislation id normalisation, to the leg_other_budgets ids:

| ids used elsewhere | normalise to |
|---|---|
| jp-budget-fy2023 | jp-fy2023-sa-budget-2023, for special-account lines |
| jp-budget-fy2024, jp-budget-fy2025, jp-budget-fy2026 | the matching jp-fy{Y}-sa-budget-{Y} |
| jp-fy2026-special-account-budget, jp-fy2025-special-account-budget | jp-fy2026-sa-budget-2026, jp-fy2025-sa-budget-2025 |
| jp-initial-budget-fy2024-2024 and the like | jp-fy2024-sa-budget-2024 and the like |
| jp-supplementary-budget-fy2025-2025, jp-budget-fy2025-supp1 | jp-fy2025-sa-supp1-2025, or ga-supp1 for general account lines |
| jp-fy2024-supplementary-budget-2024, jp-fy2025-supplementary-budget-2025 | jp-fy2024-ga-supp1-2024, jp-fy2025-ga-supp1-2025, or sa-supp1 |

prog_fossil_h2_carbon, JPN-GI-HYDROGEN FY2023 456.4 billion yen:
- `funding_type` unknown should become special_account. The MOF FY2023 points document (p. 5) lists the Green Innovation Fund 4,564.0 hundred million yen under GX measures financed by GX Climate Transition Bonds.
- The row duplicates this batch's row. Keep one.

prog_minerals_batteries_ev, JPN-CEV-SUBSIDY FY2024 supplementary 110 billion yen:
- The MOF outline gives 360 hundred million yen in the general account and 1,860 hundred million yen including the special account. This conflict is flagged in this batch's row.
- That batch's rows have blank account_id. Suggested accounts: JP-GA-METI-CEV for the general account part, and JP-SA-ENERGY-SUPPLY-DEMAND or JP-SA-ENERGY-SUPPLY-DEMAND-GX for the special account part.

prog_renewables_grid, JPN-GX-RE-SUPPLY-CHAIN:
- That batch records 61.0 billion yen (FY2025) and 49.7 billion yen (FY2026).
- The MOF points documents give 66.0 and 56.7 billion yen including the MOE deployment part.
- Both are kept, with conflict noted in this batch's rows.

prog_nuclear, JPN-NEXTGEN-REACTOR-RDD:
- That batch's sub-project rows and this batch's Power Development Promotion Account GX item totals are different granularities. Never add them.
- The item totals for FY2023, FY2025 and FY2026 (123.45, 889.06 and 1,220.05) closely match the MOF next-generation reactor line: 123.4, 889.0 and 1,219.9 hundred million yen.

## Verification

Adversarial check on 2026-12-22. All cited MOF, bb.mof.go.jp, e-Gov and NEDO sources were downloaded again.

What was checked:

- Every remaining appropriation row (102) was compared with its cited document. Text extraction was used where it worked; the FY2026 FILP tables and the FY2023 points page were read as images. No amount was wrong.
- Enactment dates for FY2024, FY2025 and FY2026 budgets match the MOF budget pages. FY2023 dates (2023-03-28 and 2023-11-29) were compared with the leg_other_budgets batch only.
- Statute articles match the e-Gov text: Special Accounts Act arts 50-52 and 85-87, NEDO Act arts 16-3 to 16-6, JOGMEC Act art. 19-2, ESPA art. 43.
- All budget legislation ids exist in leg_other_budgets. All vocabulary values and ids resolve.

What was changed:

- Three tax-credit rows (JPN-CN-INVESTMENT-TAX) were moved from program_appropriations.csv to the funding tables above, because they are not budget lines. The figures themselves were correct.
- FILP limitation text: the plan note lets only fiscal loans and government guarantees be increased, not industrial investment.
- JP-SA-ENERGY-POWER-DEVELOPMENT: the FY2024 supplementary change is a net +34,043 million yen. The earlier +45,189 and -11,145 are revenue-side figures.
- JP-GA-METI-CRITICAL-MINERALS: the 175 hundred million yen is 125.0 plus 49.7. The JOGMEC grant (44) and the 15 are on top of it.
- Next-generation reactor lines: "equals" was changed to "within about 15 million yen of".
- JP-FUND-NEDO-SPECIFIED-SEMICONDUCTOR: the 5G Promotion Act reference is to items (i) and (iii) of art. 29, not paragraphs.
- OCCTO loan: the purpose was read and the row and link raised to source_checked. The loan covers generation as well as grid.
- Rapidus: IPA press releases confirm investments of 100 billion yen (2026-02-27) and 150 billion yen (2026-06-05).
- Strategic production credit: the MOF report shows 0 applications for FY2024. The earlier note said no block existed.
- NEXI delivered bonds: the legal basis was found to be enacted.
- Four offshore wind survey rows were lowered to ai_extracted, because the link to the program is an inference. The amounts match the MOF documents.
- GX item rows now warn that they overlap with project and fund rows of other programs.
- Special Accounts Act publication date corrected to the promulgation date (2007-03-31).

What remains:

- Points documents, fund lists and outlines are government-draft documents. FY2024 supplementary lines rest on the draft; the general account part was amended in the House of Representatives and the effect on these lines was not traced.
- Several rows give whole-agency, whole-fund or whole-item amounts to one program (JBIC, JFC, JOGMEC, NEDO, Green Innovation Fund). Program totals must not be read as program spending.
