# prog_finance_security: notes for the merge

## Ids to align
- Committee ids follow the assembly batch, except `kr_na_special_kus_investment` (대미투자특별법 처리를 위한 특별위원회, bill 2217405), which has no record yet.
- Accounts used here: `KR-GA-FSC-INDUSTRIAL-FINANCE`, `KR-GA-MOFE-ECONOMIC-COOPERATION`, `KR-GA-MOTIR-INDUSTRY`, `KR-FUND-CLIMATE-RESPONSE`, `KR-PBF-ADVANCED-STRATEGIC-INDUSTRY-FUND`, `KR-PBF-SUPPLY-CHAIN-STABILIZATION-FUND`, `KR-PBF-KUS-STRATEGIC-INVESTMENT-FUND`, `KR-FUND-FUTURE-RESPONSE`, `KR-FUND-TRADE-INSURANCE`, `KR-SA-SEMICONDUCTOR`. No account records are written here.
- Budget acts used here: `kr-budget-2026`, `kr-supplementary-budget-1-2026`, `kr-budget-2027`.
- `kr_kibo_act` (기술보증기금법, lsiSeq 285277) is needed as an authority.

## Stage choices
- Cathode, graphite and sulfide electrolyte materials are at Refining; the IPS records have cathode at Components.
- LS Cable is at Electric Grid Components, as the Japanese HVDC cable case; the IPS record has it at Assembly.

## Open questions
- P2: Is the 2027 Green Transition Guarantee (KRW 171.4 billion) part of the climate fund line for carbon reduction finance (탄소감축 녹색금융 지원, KRW 227.9 billion)?
- P1: How much of the US investment support programme (KRW 1,100 billion in 2026, 900.1 billion in 2027) is capital of the Korea-US Strategic Investment Corporation (legal capital KRW 2 trillion)?
- P1: The current national core technology notice was not read; the July 2024 change list was used.
- P2: KEXIM 2026 lending plan, K-SURE 2026 contract ceiling, and any KEXIM or K-SURE commitment for Dukovany.
- P2: 2027 guarantee ceilings for Advanced Strategic Industry Fund and supply chain fund bonds.
- P2: Supply Chain Stabilization Fund recipients by mineral and stage; ledger stage shares are assumptions.
- P2: Finance ministry orders for Chinese plate, hot-rolled steel, optical fibre and robots (only Commission recommendations found), and the final ordinance for Thai copper tube.
- P3: Start date of the supply chain win-win programme (March or May 2026 in two releases).
- P3: What the 3 December 2026 foreign investment decree changed; first meeting of the semiconductor special committee.
- P3: Original law and date for strategic item controls before the 2007 revision.

## Not read
- The official records behind the ledger entries KOR-026 to KOR-028, KOR-031, KOR-034, KOR-040, KOR-041 and KOR-052.

## Verification
Adversarial check, 2026-12-22/23. About 45 material claims were compared again with official sources (law texts, ministry releases, bill records, Open Fiscal Data).

Corrected
- Trade Insurance Fund contributions are paid from the general account of the industry ministry; they had been recorded under the receiving fund. The first 2026 supplementary budget adds KRW 100 billion.
- Enacted 2026 lines for the National Growth Fund, the supply chain programme and the Green Transition Guarantee now have accounts and are in the appropriations file.
- The US investment support programme of the finance ministry (KRW 1,100 billion in 2026, KRW 900.1 billion in 2027) was missing and is added.
- The Thai copper tube duty is shown as announced: the ordinance was still open for comment on 21 August 2026 and the final text was not found.
- The National Growth Fund loan to Sinan Ui is KRW 750 billion, not 0.7 trillion.
- Budget act ids now match the legislation batch; lines in the Future Response Fund use the public fund type.

For the merge
- The accounts batch records 11 of the 13 appropriation rows here with the same account, year and amount. Keep one copy. Only the semiconductor account total and the industry ministry US investment line (KRW 6.8 billion) are unique to this batch.
- The accounts batch spells the budget acts with other ids (for example `kr-budget-2026-main`); align before removing duplicates.
- The semiconductor total must not be added to the single semiconductor projects in the accounts batch.
