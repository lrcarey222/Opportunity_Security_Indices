# Notes: programs, round 2

Coverage: four programs, one new account, two international arrangements, and their links. None of the four programs has a record in the policy database, so the mapping review file holds a header only.

## Amounts to confirm
- **Distributed energy support, 2026: KRW 37.2 billion, confirmed.** The open fiscal data show the line under the ministry of climate and energy, in the Special Account for Energy and Resources, with a new name (미래 지역에너지산업 생태계 활성화). The first supplementary budget of 2026 did not change it. The 2025 amount on the same line is KRW 8.9 billion. The two round 1 rows for the distributed energy zones can take the account KR-SA-ENERGY-RESOURCES, funding type special_account and status source_checked. No new rows were written here, to avoid duplicates.
- **Investment grant, 2026: KRW 100.0 billion for the grant itself.** KRW 135.036 billion is the whole budget line: import diversification 5.184, consulting 0.300, information 0.436, high-risk items 29.116 and the grant 100.000 (KRW billion). Source: National Assembly Budget Office, analysis of the 2025 settlement, printed pp. 70-71 and 85-89 (same document as kr_nabo_settlement_2025_trade_text). The supplementary budget did not change the grant.
- The row of KRW 135.036 billion for the investment grant in the accounts batch should be dropped. The KRW 100.0 billion row in the minerals batch should stay, with account KR-GA-MOTIR-INDUSTRY. The grant share of the 2027 line (KRW 73.519 billion) was not found.

## Ids needed from other batches
- Institution **kr_pps** (Public Procurement Service, 조달청) comes from the round 2 institutions batch, so that batch must be merged first. It is used in the account and in two role rows.
- The stockpile authority record names the finance ministry as implementer only; kr_pps can be added.
- Budget ids follow the legislation batch (for example kr-budget-2026). The accounts batch uses other forms (kr-budget-2026-main, kr-budget-2025-supp1).

## Choices to check
- The grid record groups several budget lines; it is not one official program. The shared offshore wind connection stays with the offshore wind Act. Discounts on power bills (KRW 350.0 billion in 2027) and research lines are left out. The five 2027 grid lines that round 1 removed from the Power Grid Act program are placed here.
- The 2027 equity contribution to Korea Electric Power Corporation (KRW 500.0 billion) also serves to reduce past losses.
- The stockpile amount is a transfer to a revolving fund, not total purchases. Storage and management costs are left out for 2027 because only the proposal was found.
- The metal stockpile links to single technologies are inferred from the metals named in the notice.

## Open questions
- P1: Reshoring. How much of the 2026 line (KRW 383.981 billion) and the 2027 line (KRW 369.970 billion) is for returning companies? The rest supports foreign investors. No amount is recorded.
- P1: Pax Silica. On what date did Korea sign the first declaration? 12 December 2025 comes from a press report (Korea Times, 13 December 2025); no official page with the date could be opened.
- P2: Energy-saving loans. What are the current interest rates, periods and caps, and how much was lent?
- P2: Stockpile. Did the nine rare metals all move to the mineral resources corporation, as planned in 2019? What are purchases by metal?
- P2: Which grid lines ran in 2021 to 2024, apart from undergrounding?
- P3: The text of the memorandum on small modular reactors was not read. Is it published?
- P3: The 2021 position of the grid, loan and stockpile programs was not checked and is marked unknown.

## Verification

Second reader, 2026-12-23.

Checked and confirmed:
- Grid storage, energy-saving loan and stockpile amounts for 2023 to 2027, against the official fiscal data: proposal and confirmed figures, units, accounts, and loans apart from grants.
- The 2026 supplementary budget amount for storage, the reshoring budget, spending, carry-over, selections and caps, and the stockpile days of supply.
- Korea's part in Pax Silica (June and November 2026) and the memorandum on small modular reactors of 7 July 2026.

Corrected:
- Pax Silica: the date of 12 December 2025 now rests on a press report that was opened. The row stays below source-checked because no official page with the date could be opened.
- Stockpile goods: raw materials for defence goods added to the list.

Still open:
- Instrument and sector rows were only skimmed. Loan guideline terms were not read again.
- The Public Procurement Service id comes from the second-round institutions batch, so the two must be merged together.
