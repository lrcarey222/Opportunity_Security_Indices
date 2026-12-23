# Staging batch r2_budget_lines: budget reconciliation

As of 2026-12-21. Descriptive records only.

## Files

- `legislation.yml`: 5 budget records (FY2020 general account supplementary No. 1 and No. 3, FY2020 special accounts No. 3, FY2021 general account No. 1, FY2021 special accounts No. 1) and 7 provisions. `legislative_status: budget_approved`, `public_law` null.
- `legislation_committee.csv`: 20 rows (Budget Committee of each House, referral and report).
- `appropriation_actions.csv`: 35 replacements and 2 deletions. The key is `program_id`, `fiscal_year`, `old_legislation_id`, `old_amount_jpy`. The replacement row's own program id and year are in `new_program_id` and `new_fiscal_year` (always equal to the key), because a CSV cannot repeat a column name.
- `sources.csv`: 33 sources, 17 of them new.
- No `appropriations_accounts.yml`: every replacement uses an account that exists.

## Method

MOF budget database CSVs were read at 目 (sub-item) level for FY2020 to FY2026, with the MOF explanations of the supplementary budgets (補正予算等の説明), the MOF fund lists and the government lists of projects for GX bond allocation. The explanations for FY2020, FY2021 and FY2022 no longer exist on mof.go.jp (HTTP 404); Internet Archive copies of the MOF files were read. Diet dates come from shugiin.go.jp.

## What was settled

- CEV subsidy: 110.0 billion yen in FY2024 supplementary and 110.0 billion yen in FY2025 supplementary are two separate appropriations.
- The 36.0 billion yen "general account part" of the 186.0 billion yen line is the charging infrastructure project, so it moves to JPN-EV-CHARGING and replaces the whole-item 163.963 billion yen. The other 150.0 billion yen is CEV 110.0 and commercial vehicles 40.0.
- Post-5G fund: the 11.5 billion yen is inside the 161.7 billion yen (150.2 GX + 11.5).
- Green Innovation Fund: 2 trillion yen (FY2020 No. 3) and 300 billion yen (FY2022 No. 2) are general account money; 456.4 billion yen (FY2023) is Energy Special Account GX money. The FY2022 row pointed to the special account budget and is corrected.
- Batteries: 331.6 (FY2022 No. 2, general account), 265.8, 230.0 and 177.8 billion yen sum to the 1,005.2 billion yen NEDO reports. The former 182.9 was the fund total for three materials.
- Battery production base FY2021: 100.0 billion yen, spent through the Energy Special Account.
- K Program: 250 billion yen in each of the two budgets, general account; the MEXT (JST) half is a separate sub-item.
- JETRO rows: FY2020 No. 1 (23.5 billion yen) and No. 3 (11.666 billion yen), general account.
- Advanced CCS: project amounts (31.998 and 33.939 billion yen) replace whole JOGMEC grant additions.
- Check: the FY2024 supplementary entries of the GX list sum to 771.1 billion yen, equal to the GX item addition (771,091 million yen). The FY2025 entries of the Energy Supply and Demand Account sum to 524.7 (524,687).

## Candidate rows not in program_appropriations.csv

Seen in the documents read; not written because this batch may only replace or delete.

| Program | Year and budget | Million yen | Source and place |
|---|---|---|---|
| JPN-CEV-SUBSIDY | FY2021 supp. 1 | 37,500 (vehicles and infrastructure together) | jp_mof_fy2021_supp1_explanation_ga_pdf, p. 9 |
| JPN-CEV-SUBSIDY | FY2022 supp. 2, general account | 69,999 | jp_mof_fy2022_supp2_explanation_ga_pdf, p. 12 |
| JPN-EV-CHARGING | FY2022 supp. 2 | 20,000 | same, p. 12 |
| JPN-CEV-SUBSIDY | FY2023 supp. 1, GX | 129,100 | jp_mof_ctb_uop_fy2024, PDF p. 22 |
| JPN-SEMICONDUCTOR-FUNDS (Post-5G) | FY2020 supp. 3, general account | 90,000 | jp_mof_fy2020_supp3_explanation_ga_pdf, p. 9 |
| JPN-SEMICONDUCTOR-FUNDS | FY2021 supp. 1, general account | 617,000 | jp_mof_fy2021_supp1_explanation_ga_pdf, p. 17 |
| JPN-SEMICONDUCTOR-FUNDS (Post-5G) | FY2023 supp. 1 | 677,300 (GX 28,100) | jp_mof_ctb_uop_fy2024, PDF p. 8 |
| JPN-ECONSEC-MINERALS (magnets) | FY2024 supp. 1 | 4,140 | jp_mof_fy2024_supp1_explanation_pdf, p. 17 |
| JPN-JOGMEC-MINERALS (JOGMEC equity) | FY2022 supp. 2, general account | 110,000 | jp_mof_fy2022_supp2_explanation_ga_pdf, p. 8 |
| JPN-ECONSEC-MINERALS (critical mineral supply-chain support) | FY2022 supp. 2, general account | 105,800 | same, p. 8 |

The FY2023 supplementary semiconductor supply-chain line (437.6 billion yen, GX 280.6, PDF p. 16) is conventional-semiconductor supply assurance through NEDO; the program it belongs to needs a decision. A Post-5G line in FY2022 supp. 2 GX (75,009) is only the GX-listed part.

## Could not fetch

- meti.go.jp (HTTP 403), so the 51.0 billion yen charging figure for FY2025 supplementary was not checked.
- National Diet Library web archive (HTTP 403).

## Open questions

- P1: EV charging FY2025 supplementary: 50 billion yen (government GX list, used, row marked ai_extracted because the conflict is open) or 51.0 billion yen (METI page, search summary). Is the other 1.0 billion yen from a non-GX item?
- P1: Add the candidate rows above?
- P2: Which METI sub-item carried the NEDO half of the K Program (125 billion yen in each budget)?
- P2: How much of the FY2024 and FY2025 supplementary mineral line (92.166 and 93.672 billion yen) is JOGMEC equity, and how much is national stockpile (JPN-RARE-METAL-STOCKPILE)?
- P3: The FY2025 GX list shows 70.0 billion yen for GX Promotion Organization capital; the enacted FY2025 budget shows 80,000 million yen (JPN-GX-ORG-FINANCE row, unchanged). The reason was not found.

## Corrections for existing records

- `appropriations_accounts.yml` JP-GA-METI-CEV: the note reads the 36.0 billion yen as CEV purchase subsidy money. It is the charging infrastructure project. After this batch no appropriation row uses the account; keep it only if the FY2022 supp. 2 CEV row (69,999 million yen, general account) is added.
- JP-FUND-NEDO-GI: add that the FY2020 and FY2022 money came from the general account.
- JP-GA-METI-CRITICAL-MINERALS: the lines are 鉱物サプライチェーン多角化・安定化事業費 (92,166 and 93,672 million yen); the FY2025 line excludes permanent magnets.
- JP-GA-METI-SC-DIVERSIFICATION: the sub-item is 日アセアン経済産業協力拠出金 (項 国際交渉・連携推進費); FY2020 supp. 3 is 11,666 million yen.
- `program_budget_account.csv`: JPN-BATTERY-PRODUCTION-BASE-FY2021 should map to JP-SA-ENERGY-SUPPLY-DEMAND; JPN-CEV-SUBSIDY and JPN-EV-CHARGING also to JP-SA-ENERGY-SUPPLY-DEMAND-GX.

## Verification

Adversarial check, 2026-12-22. All 33 sources were fetched again (HTTP 200) and read independently.

- Diet records: session, number, referral, committee and plenary dates of the 5 budgets match the five shugiin.go.jp pages. The three stated general account totals equal the CSV column sums. The 7 provision amounts match the CSVs (the two item totals were summed again).
- Actions: all 37 keys match exactly one existing row. Every action amount was found in the cited MOF document or list. Both deletions are supported: the MOF explanation lists charging infrastructure at 36,000 million yen, equal to the general account part of the outline line; the guidebook describes the 11.5 billion yen item as the subsidy to build the Post-5G fund.
- GX list sums re-computed: FY2024 supplementary 771.1 billion yen; FY2025 supplementary 524.7 billion yen after moving next-generation reactors (6.0), GX organization capital (45) and Post-5G (80.2) to the other two accounts.
- Ids, accounts, passage dates, source URLs and file parsing: no errors.

Changed:

- JPN-EV-CHARGING FY2025 supplementary: downgraded to ai_extracted. The amount stays at 50 billion yen (GX-listed part); the METI page still returns HTTP 403 and a second search summary again gives 51.0 billion yen.
- JPN-SEMICONDUCTOR-FUNDS FY2024 supplementary: overlap of its 157.6 billion yen GX part with the JPN-GX-BONDS row stated.
- JPN-JOGMEC-MINERALS FY2024: stockpile-account grant written as 22,912.5 million yen (was cut to 22,912).

Nothing was removed as unsupported.

Further points for existing records:

- JPN-NEXTGEN-REACTOR-RDD FY2025 supplementary (6,020 million yen, ai_extracted, purpose "not stated"): the FY2026 GX list (jp_mof_ctb_uop_fy2026, PDF p. 2) gives 6.0 billion yen for next-generation advanced reactor technology and supply chains in the same budget, which supports the attribution.
- A charging line in the FY2025 initial budget may be missing: a search summary of a METI page gives 46.0 billion yen for FY2024 supplementary and FY2025 initial together, against 36.0 for the supplementary alone. Not checked in an official document.
