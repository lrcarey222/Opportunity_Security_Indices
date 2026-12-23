# Staging batch leg_other_budgets: other legislation, lapsed and failed bills, and budgets

As of 2026-12-21. Descriptive records only.

## What this batch contains

- `legislation.yml`: 64 legislation records and 67 provisions after verification (71 and 73 as drafted; 7 records duplicating leg_major were removed, see ## Verification).
  - 16 enacted amending Acts (cabinet bills): FEFTA 2019, 2022 and 2026; Trade and Investment Insurance Act 2022 (NEXI); JBIC Act 2023; ESPA and JBIC Act 2026; JOGMEC Act 2026; Energy Use Rationalisation Act etc. 2022 (Act No. 46 of 2022, non-fossil transition); 5G Promotion Act and NEDO Act 2021 (specified semiconductors); Electricity Business Act 2026; IPA Act and Special Accounts Act 2025; DBJ Act 2025; Special Accounts Act 2025 (FILP investment account); Industrial Competitiveness Enhancement Act etc. 2026 (also amends the Trade and Investment Insurance Act); Offshore Wind (Sea Area Utilization) Act 2025; ESPA 2024. Each has one `:main` provision (effect `amends`), with a summary translated from the bill's reason for submission.
  - 27 bills that were not enacted. 23 lapsed (未了), 2 failed and 2 are still pending. The two failed bills are the HR member bill on economic security, rejected 2022-04-07, and the HR gasoline-tax bill, withdrawn 2025-06-19. The two pending bills are the 2026 automobile decarbonisation bill (HR) and the marine mineral resources bill (HC). The lapsed bills include the Cabinet's 2024 offshore wind EEZ bill and member bills on nuclear phase-out, distributed energy, automobile decarbonisation, the FIT surcharge, power trading, nuclear responsibility, comprehensive economic security, gasoline tax rates, renewable heat, public-facility retrofits and energy cooperatives. Member bills are included where they lapsed or failed in or after 2021 (sessions 204 to 222).
  - 28 budget records (`bill_type: budget`, `public_law` blank, `legislative_status: passed_both_chambers`). They cover general account, special account and government-affiliated agency budgets as follows:
    - Initial budgets for FY2023, FY2024, FY2025 and FY2026.
    - Supplementary budgets: FY2022 No. 1 and No. 2, FY2023 No. 1, FY2024 No. 1, FY2025 No. 1 and FY2026 No. 1.
    - The FY2026 provisional budget (暫定予算).

    `enactment_date` is the date passage was completed. For FY2025, the House of Representatives agreed to the House of Councillors amendments on 2025-03-31.
  - Budget provisions record only headline energy and industry lines, with `amount_jpy` and `fiscal_measure: appropriated`. They come from the MOF budget database CSVs, read at item (項) or sub-item (目) level. The lines covered are:
    - GX (脱炭素成長型経済構造移行推進) lines of the Energy Special Account.
    - Lines of the advanced semiconductor and AI account.
    - Equity contributions to the GX Promotion Organization, JOGMEC, IPA and NEXI.
    - NEDO and AIST operating lines.
    - METI general-account supplementary lines, including the important-goods supply assurance subsidy and the semiconductor and AI base-strengthening item.
    - Energy price mitigation subsidies.
    - The FY2026 Middle East contingency reserve.

    Supplementary provisions hold the net change (補正差引額), not the full-year total.
- `legislation_committee.csv`: 185 rows after verification (212 as drafted), "referred to" and "reported by" for each referral shown on the House of Representatives bill progress pages. Budgets are referred to jp_hr_budget and jp_hc_budget. Committee ids are the 222nd-session ids from the parliament batch (jp_hr_economy_trade_industry, jp_hc_economy_industry, jp_hr_financial_affairs, jp_hc_financial_affairs, jp_hr_cabinet, jp_hc_cabinet, jp_hr_environment, jp_hr_budget, jp_hc_budget), applied to earlier sessions of the same standing committee.
- `provision_authority.csv`: 85 rows after verification (95 as drafted). For amending Acts, each authority amended comes from the e-Gov law_revisions history of the amended Act (`source_checked`). For budget lines, mappings to authorities are the agent's reading of the account and item names (`ai_extracted`).
- `sources.csv`: 148 sources after verification (168 as drafted):
  - House of Representatives bill progress (keika) pages, bill texts and session bill lists.
  - House of Councillors bill pages.
  - e-Gov law_revisions API pages.
  - MOF budget database CSVs and archive pages.

  Ids follow the pattern already used by other batches (jp_shugiin_keika_<session>_<number>_page, with the same URLs). Where a bill was carried over and the page of a later session was read, the id adds `_s<session>`. Budget pages use jp_shugiin_keika_budget_<session>_<number>_page.

## Method

- Bill lists for sessions 200-222 were parsed from shugiin.go.jp (kaiji<session>.htm), with each bill's keika page for the Diet fields: receipt, referral committee and dates, committee and plenary results, promulgation date and Act number. Each Act number and promulgation date was cross-checked against the e-Gov law_revisions API.
- Bill summaries are faithful translations of the reason for submission (理由) printed at the end of the bill text as submitted (honbun/houan). They were not read article by article. Four bills were amended in passage; those amendments were not read:
  - ESPA and JBIC Act 2026: amended in the House of Representatives.
  - FY2024 general account supplementary budget: amended in the House of Representatives.
  - FY2025 general account budget: amended in both Houses.
  - FY2025 special account budget: amended in the House of Representatives.
- Budget amounts come from www.bb.mof.go.jp CSV files. The column read is the current-year amount, or 補正…差引額 for supplementary budgets. Thousand yen were converted to yen. General-account totals match published totals (for example FY2023 ¥114.38 trillion, FY2022 supplementary No. 2 ¥28.92 trillion net).
  - Trap: some CSV headers omit "(千円)" on the current-year column (FY2024 and the FY2025 submitted files). A naive "first column with 千円" rule then reads the prior-year column, which includes supplementary amounts.
  - The METI and Energy Special Account lines are identical in the FY2025 budget as submitted and as amended.

## Could not fetch or not done

- meti.go.jp and enecho.meti.go.jp were not used. The amounts are those of the budget books, not METI's policy-level summaries, so the programs behind several METI sub-items are not identified. Examples: 産業技術実用化開発事業費補助金 (FY2022 supplementary No. 2) and 産業技術・環境・産業標準政策推進研究開発等事業費補助金 (FY2023 supplementary No. 1), possibly semiconductor funds.
- The text of the budget general provisions (予算総則) in the special account PDFs could not be extracted with pypdf (garbled font mapping). The yearly issuance ceilings for GX Climate Transition Bonds were therefore not recorded.
- House of Councillors pages were used only for HC member bills. HC referral data for cabinet bills comes from the HR progress pages.
- Committee votes and plenary vote tallies by group were read but not recorded.

## Open questions

- P1: How do the GX special-account lines map to Atlas programs (JPN-GX-BONDS, JPN-GI-*, JPN-H2-CFD, JPN-GX-ORG-FINANCE, JPN-RAPIDUS and others)? The program batches should decide whether to add program_appropriations rows from these provisions. Amounts are by item, not by program.
- P1: What did the FY2022 supplementary No. 2 and FY2023 supplementary No. 1 METI sub-items finance? See the two sub-items above. Possible answers include post-5G or semiconductor funds, Rapidus and ESPA supply-assurance funds. Answering this needs METI budget summaries or administrative review sheets. The link between 重要物資安定供給確保事業費補助金 and ESPA is inferred from the name only.
- P2: Which article of the Special Accounts Act establishes the 先端半導体・人工知能関連技術勘定? It first appears in the FY2025 budget. Act No. 30 of 2025 amended the Special Accounts Act, but the article was not read.
- P2: Was the FY2026 Middle East contingency reserve (¥2.5 trillion, supplementary No. 1, passed 2026-06-05) used for energy measures? The use decisions were not read.
- P2: Does the FY2025 general account file in the "enacted" folder reflect the House of Councillors amendment?
- P3: What was the exact lapse date of each lapsed bill? Only the session is recorded.

## Corrections for existing records and the task list

- "5G Promotion Act amendments 2022 for semiconductors": the amending Act is Act No. 87 of 2021. It was passed in the 207th session and promulgated 2021-12-24, and came into force 2022-03-01. It is recorded as jp-5g-promotion-nedo-act-amendment-2021.
- "Electricity Business Act amendments 2024-2025": no Act titled as an Electricity Business Act amendment was passed in 2024 or 2025. In those years the Act was changed by phases of Act No. 44 of 2023 (GX Power Supply Act, in force 2024-04-01 and 2025-06-06) and by Act No. 68 of 2022 from 2025-06-01. The next own-title amendment is Act No. 68 of 2026 (221st session), which is recorded here.
- JOGMEC Act amendments in 2022 were excluded as instructed. They are Act No. 46 of 2022, recorded here because it is the energy-use rationalisation Act, and Act No. 80 of 2022 (Gas Business Act and JOGMEC Act, 210th session), which is not recorded here. e-Gov also lists the JOGMEC Act as amended by the Hydrogen Society Promotion Act (Act No. 37 of 2024), the CCS Business Act (Act No. 38 of 2024) and Act No. 92 of 2026 (designated waterways for crude oil transport).
- The NEXI Act (Trade and Investment Insurance Act) was also amended by Act No. 29 of 2026 (the ICE Act etc. amendment), which is recorded here.
- Possible overlap with other batches: the offshore wind 2025, IPA 2025, ESPA 2024 and ESPA/JBIC 2026 amendments may also be recorded by a core-legislation batch. Keep one record per Act when merging. Source ids reuse the same keika URLs, so they merge cleanly.
- The 221st session was a special session (特別会), per the MOF FY2026 supplementary budget PDF. The FY2026 budget passed on 2026-04-07, after a provisional budget passed on 2026-03-30.

## Verification

Adversarial verifier, 2026-12-22. Verdict: the batch is accurate on the facts checked. The main defect was duplication of seven records with the leg_major batch, now removed. Smaller fixes were made in place.

### Primary sources fetched again this session

- 30 House of Representatives bill progress (keika) pages, covering:
  - Cabinet bills 200-13, 207-2, 208-28, 208-60, 211-14, 217-24, 217-25, 221-15, 221-27, 221-36 and 222-13.
  - Member bills 196-7, 208-10, 211-9, 216-3, 217-54 and 221-37.
  - Budgets 208-4, 210-1, 211-1, 212-1, 213-1, 216-1, 217-1 (including the returned-bill page), 219-1, 221-1, 221-4, 221-7 and 221-8.
- The HR session bill lists for the 208th, 210th, 213th and 222nd sessions, and the HC bill pages for 208-5, 213-5 and 222-14.
- e-Gov law_revisions for nine Acts: FEFTA, Trade Insurance, Electricity Business, Special Accounts, DBJ, ICE, 5G Promotion, JBIC and JOGMEC.
- The reason for submission in the bill texts of 217-25, 221-15, 221-27 and 221-36.
- 14 MOF budget database CSV files.

### Confirmed

- Diet fields for every bill progress page above match `status_note`, `enactment_date`, the Act number and the committee rows: receipt, referral, committee and plenary results and dates, and the promulgation date.
- The FY2025 budget was amended in both Houses, and the HR agreed to the HC amendments on 2025-03-31. The FY2024 supplementary budget was amended in the HR.
- 216-3 was withdrawn (撤回許可) on 2025-06-19. 208-10 was rejected on 2022-04-06/07.
- The lapsed (未了) status of HC 208-5, 210-2, 210-3, 213-3 and 213-5 is confirmed.
- 221-37 is under examination in the HR (衆議院で審議中), and 222-14 in the HC (参議院で審議中).
- Enforcement dates from e-Gov were checked for FEFTA (Acts No. 60 of 2019, No. 28 of 2022 and No. 30 of 2026, the last in force 2027-01-04), NEXI, JBIC, DBJ, ICE, Electricity Business 2026, Special Accounts 2025 (2026-04-01) and 5G/NEDO.
- The four bill-reason translations checked are faithful.
- All 57 budget amounts were re-computed from the MOF CSVs (thousand yen × 1000; item or sub-item; supplementary net change) and match exactly.
- The semiconductor-account GX line is financed by a transfer from the energy supply-demand account. This was confirmed in the FY2025 special-account revenue CSV (受入 ¥179.7 billion). The account also receives ¥143.3 billion from the FILP special account investment account.

### Changes made

1. Removed 7 records that duplicate leg_major records (same bill number and Act number). Their provisions (6), committee rows (27) and provision_authority rows (12) were removed, and so were 20 sources used only by them. leg_major holds article-level provisions for each. Mapping from this batch to leg_major:
   - jp-espa-jbic-act-amendment-2026 -> jp-economic-security-jbic-amendment-act-2026
   - jp-jogmec-act-amendment-2026 -> jp-jogmec-amendment-act-2026
   - jp-energy-use-rationalisation-amendment-2022 -> jp-stable-energy-supply-act-2022
   - jp-ipa-special-accounts-amendment-2025 -> jp-information-processing-promotion-amendment-act-2025
   - jp-offshore-wind-act-amendment-2025 -> jp-offshore-wind-eez-amendment-act-2025
   - jp-espa-amendment-2024 -> jp-economic-security-promotion-amendment-act-2024
   - jp-offshore-wind-eez-bill-2024 -> jp-offshore-wind-eez-amendment-bill-2024

   The committee rows were identical in both batches.
2. Ordinals: "221th" and "222th" were corrected to "221st" and "222nd" (26 occurrences across the YAML and CSVs).
3. institutions_affected: removed jp_meti_commerce_info, jp_meti_mib and jp_mof_budget from budget provisions. The budget data does not name the bureau, so these were inferences, and a limitation note was added. For Energy Special Account lines, a note was added that the account is under the joint jurisdiction of CAO, MEXT, METI and MOE, so jp_meti_anre or jp_meti is the agent's reading.
4. Added two provision_authority rows (source_checked). Act No. 68 of 2026 (Electricity Business Act amendment) also amends the Special Accounts Act (supplementary provisions art. 11) and the Renewable Energy Special Measures Act (supplementary provisions art. 12). This is shown in the bill text and in the e-Gov revision histories.
5. jp-economic-security-measures-bill-2022: the limitations note was replaced. It wrongly referred to a lapse for a bill that was rejected.

### For other batches (not edited here)

- leg_major: e-Gov lists Act No. 94 of 2026 (JOGMEC) as also amending the Act on Rationalisation of Energy Use (Act No. 49 of 1979), from 2027-03-15, and the Special Accounts Act, from 2027-03-15. Add these provision_authority rows (authority ids jp_energy_conservation_act and jp_special_accounts_act) if they are missing.
- Program batches: none of the budget lines here is a program_appropriations row. Any row added from them must use these provisions' amounts with fiscal_measure appropriated and the fiscal year of the budget. Inter-account transfers (anre-gx-transfer, anre-semiconductor-transfer, and receipts between the special-account sub-accounts) must not be added to the spending lines.

### Not verified

- The FY2025 HC amendment content (P2 stays open).
- Use of the FY2026 Middle East reserve.
- The article of the Special Accounts Act that establishes the semiconductor account.
- The 196th and 198th session member bills and the HC 211-4 and 212-1/6 pages were not re-fetched; they follow the same pattern as the confirmed pages.
- All budget provision → authority mappings remain ai_extracted, as drafted.
