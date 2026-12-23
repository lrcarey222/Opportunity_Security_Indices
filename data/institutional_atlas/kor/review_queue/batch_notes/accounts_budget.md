# Accounts and budget: notes for the merge

## Ids to align
- Budget acts here follow the brief: `kr-budget-<year>-main`, `kr-budget-<year>-supp<n>`. The legislation batch uses `kr-budget-<year>` and `kr-supplementary-budget-<n>-<year>`; two program batches use `kr-fy<year>-budget-<year-1>`. One form is needed.
- `KR-FUND-RADIOACTIVE-WASTE` here is `KR-FUND-RADWASTE` in the power batch. `KR-FUND-ELECTRIC-POWER-INDUSTRY` is defined in both.
- `kr_openfiscal_*` sources are new. `kr_pr_156754133_page` is shared with the power batch.

## Rows that repeat in other batches
The power, finance and fossil batches already hold rounded rows for some of the same lines: renewable energy loans and installation support, oil stockpiling, hydrogen cities, National Growth Fund, supply chain programme, KEXIM capital, K-SURE contribution. Amounts here are exact to KRW 1,000. Keep one row per line.
- K-SURE: the finance batch puts the contribution under `KR-FUND-TRADE-INSURANCE`; the data show it as a general account line of the trade ministry.
- Whole-account totals in other batches (Climate Response Fund, semiconductor special account KRW 2.6 trillion) contain lines recorded here. Do not add them together.
- Hydrogen cities 2026: KRW 46.422 billion here, 46.020 billion in the fossil batch.
- One program, account and year can have several rows, one for each budget line. The note names the line.

## Funding entries for programs (not appropriations)
Government proposals that differ from the confirmed amount, KRW billion:

| Program | Line | Year | Proposed | Confirmed |
|---|---|---|---|---|
| KOR-EV-PURCHASE-SUBSIDY | Zero-emission vehicle purchase subsidy (무공해차 보급사업) | 2023 | 2,740.224 | 2,565.224 |
| KOR-EV-PURCHASE-SUBSIDY | Zero-emission vehicle purchase subsidy (무공해차 보급사업) | 2024 | 2,398.754 | 2,319.254 |
| KOR-EV-PURCHASE-SUBSIDY | Zero-emission vehicle purchase subsidy (무공해차 보급사업) | 2026 | 2,282.513 | 2,284.513 |
| KOR-EV-PURCHASE-SUBSIDY | Zero-emission vehicle purchase subsidy (무공해차 보급사업) | 2027 | 3,008.973 | 3,018.973 |
| KOR-EV-CHARGING | Zero-emission vehicle charging infrastructure (무공해차 충전 인프라 구축 사업) | 2027 | 664.063 | 659.063 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy loans (신재생에너지금융지원(융자)) | 2023 | 417.300 | 467.300 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy loans (신재생에너지금융지원(융자)) | 2024 | 338.925 | 369.280 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy loans (신재생에너지금융지원(융자)) | 2027 | 1,510.805 | 1,110.805 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy installation subsidies (신재생에너지보급지원) | 2024 | 159.455 | 167.489 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy installation subsidies (신재생에너지보급지원) | 2026 | 202.085 | 214.332 |
| KOR-RE-FINANCE-SUPPORT | Renewable energy installation subsidies (신재생에너지보급지원) | 2027 | 296.682 | 259.302 |
| KOR-NUCLEAR-ECOSYSTEM | Capital contribution to the Korea Development Bank for the Nuclear Industry Growth Fund | 2025 | 40.000 | 35.000 |
| KOR-HLW-ACT | Underground research laboratory for high-level radioactive waste | 2026 | 0.000 | 2.000 |
| KOR-HLW-ACT | Underground research laboratory for high-level radioactive waste | 2027 | 17.298 | 19.298 |
| KOR-HLW-ACT | High-level Radioactive Waste Management Committee: staff, running costs and support | 2026 | 0.000 | 6.965 |
| KOR-MINERALS-SUPPLY | Capital contribution to KOMIR (한국광해광업공단출자) | 2024 | 233.062 | 251.762 |
| KOR-MINERALS-SUPPLY | Capital contribution to KOMIR (한국광해광업공단출자) | 2025 | 213.206 | 200.727 |
| KOR-MINERALS-SUPPLY | Capital contribution to KOMIR (한국광해광업공단출자) | 2026 | 146.000 | 76.929 |
| KOR-MINERALS-SUPPLY | Special loans for overseas resource development (해외자원개발특별융자) | 2026 | 71.017 | 67.517 |
| KOR-OIL-STOCKPILE | Capital contribution to KNOC for oil stockpiling (석유비축사업출자) | 2027 | 328.709 | 277.842 |
| KOR-KNOC-UPSTREAM | Capital contribution to KNOC for oil field development (유전개발사업출자) | 2025 | 50.557 | 0.837 |
| KOR-MINE-REHAB | Mine damage prevention works (광해방지사업) | 2026 | 88.000 | 92.000 |
| KOR-MINE-REHAB | Contribution to KOMIR for mine damage prevention (광해광업공단출연) | 2023 | 91.957 | 103.422 |
| KOR-MINE-REHAB | Mine closure measures (폐광대책비) | 2023 | 122.515 | 125.015 |
| KOR-MINE-REHAB | Mine closure measures (폐광대책비) | 2024 | 223.286 | 223.589 |
| KOR-MINE-REHAB | Mine closure measures (폐광대책비) | 2026 | 57.606 | 59.606 |
| KOR-STRATEGIC-INDUSTRY-ACT | Infrastructure for advanced strategic industry complexes | 2026 | 20.099 | 70.099 |
| KOR-STRATEGIC-INDUSTRY-ACT | Support for the Pohang, Ulsan and Gumi strategic industry complexes | 2024 | 15.406 | 39.156 |
| KOR-STRATEGIC-INDUSTRY-ACT | Special support for infrastructure at the Yongin and Pyeongtaek semiconductor complexes | 2023 | 0.000 | 100.000 |
| KOR-STRATEGIC-INDUSTRY-ACT | Joint research among companies in strategic industry complexes | 2026 | 9.792 | 12.122 |
| KOR-STRATEGIC-INDUSTRY-ACT | Technology innovation loans for advanced strategic industries (국가첨단전략산업기술혁신 융자) | 2024 | 100.000 | 90.000 |
| KOR-US-STRATEGIC-INVESTMENT | US investment support programme (대미 투자 지원 프로그램) | 2026 | 0.000 | 1,100.000 |
| KOR-US-STRATEGIC-INVESTMENT | US investment support programme (대미 투자 지원 프로그램) | 2027 | 900.000 | 900.104 |
| KOR-EXPORT-FINANCE | Contribution to the Trade Insurance Fund managed by K-SURE (무역보험기금출연) | 2024 | 95.000 | 45.000 |
| KOR-EXPORT-FINANCE | Contribution to the Trade Insurance Fund managed by K-SURE (무역보험기금출연) | 2026 | 600.500 | 70.500 |
| KOR-EXPORT-FINANCE | Contribution to the Trade Insurance Fund managed by K-SURE (무역보험기금출연) | 2027 | 90.000 | 140.000 |
| KOR-CLIMATE-RESPONSE-FUND | Loans for leading carbon-neutral transition projects | 2024 | 258.600 | 223.600 |
| KOR-CLIMATE-RESPONSE-FUND | Support for carbon-neutral equipment investment | 2027 | 164.138 | 165.138 |
| KOR-MPE-RDD | Infrastructure for materials and components technology | 2024 | 184.400 | 191.400 |
| KOR-MPE-RDD | Infrastructure for materials and components technology | 2026 | 196.457 | 200.457 |
| KOR-MPE-RDD | Infrastructure for materials and components technology | 2027 | 176.631 | 178.131 |
| KOR-H2-HUBS | Hydrogen distribution infrastructure (수소유통 기반구축사업) | 2023 | 11.063 | 11.363 |
| KOR-H2-HUBS | Hydrogen distribution infrastructure (수소유통 기반구축사업) | 2027 | 4.152 | 4.880 |
| KOR-H2-HUBS | Hydrogen industry promotion infrastructure (수소산업진흥 기반구축사업) | 2023 | 5.679 | 8.229 |
| KOR-H2-HUBS | Hydrogen industry promotion infrastructure (수소산업진흥 기반구축사업) | 2024 | 6.821 | 7.571 |
| KOR-H2-HUBS | Hydrogen industry promotion infrastructure (수소산업진흥 기반구축사업) | 2026 | 26.458 | 26.708 |
| KOR-H2-HUBS | Hydrogen industry promotion infrastructure (수소산업진흥 기반구축사업) | 2027 | 4.241 | 8.541 |
| KOR-H2-HUBS | Infrastructure for hydrogen mobility using clean hydrogen | 2024 | 16.235 | 16.664 |
| KOR-H2-HUBS | Infrastructure for hydrogen mobility using clean hydrogen | 2026 | 21.839 | 24.435 |
| KOR-OFFSHORE-WIND-ACT | Support for publicly led large offshore wind sites | 2027 | 21.270 | 31.230 |
| KOR-DISTRIBUTED-ENERGY-ZONES | Support for distributed energy (분산에너지 활성화 지원) | 2026 | 37.200 | 0.000 |
| KOR-CCUS-ACT | Carbon capture and utilisation demonstration support centre | 2026 | 9.785 | 11.785 |
| KOR-STRATEGIC-ITEMS-EXPORT-CONTROL | Export and import control of strategic items (전략물자수출입통제기반구축) | 2027 | 13.028 | 13.228 |

In 2026 several energy lines moved from the trade ministry to the climate ministry while the budget was in the Assembly. A proposal of zero can reflect that move.

Other amounts:
- KOR-STRATEGIC-INVESTMENT-GRANT: government proposal for 2026 KRW 100 billion. The whole budget line is KRW 135.036 billion (2026 main), 813.345 billion after the 2026 supplementary budget (mostly naphtha import support, KRW 674.4 billion) and 73.519 billion (2027). The supplementary rise and the 2027 line are not in the appropriations file because the grant share is not known.
- KOR-CREDIT-GUARANTEE-GREEN: the climate ministry reports KRW 171.4 billion for green finance guarantees in 2027.
- KOR-STRATEGIC-TECH-TAX-CREDIT: art. 24 loss in 2023 by beneficiary, KRW billion: SMEs 556.9, mid-size companies 157.7, large business groups 1,180.9, other 184.3. For credit filed in 2023, the National Assembly Budget Office applies a 42 percent share for new growth and national strategic technologies combined. R&D credit (art. 10), all technologies: 2,957.5 (2024), 4,147.6 (2025), 6,938.5 (2026 provisional), 10,511.4 (2027 forecast).
- KOR-EV-TAX: the reduction per car is capped at KRW 3 million to 2026, 2 million in 2027 and 1 million in 2028, as described in October 2026 before the tax bills passed.

## Budget lines with no program in the list
- Capital for KEPCO from the Future Response Fund, 2027: KRW 500 billion.
- Distributed power grid with storage: KRW 217.1 billion (2026), 596.9 billion (2027); 2026 supplementary +58.8 billion.
- Storage at the end of transmission lines, 2027: KRW 572.4 billion.
- Sovereign fund, 2027: KRW 500 billion.

## Not fetched
- Supplementary changes for funds are not in the government data service. Only the renewable energy lines were found, in ministry releases. Missing rows for other fund lines do not mean there was no change.
- The 2026 tax expenditure analysis of the National Assembly Budget Office was not opened; its provisional 2024 and 2025 figures for art. 24 are reported to differ from those recorded.
- Hydrogen car tax reduction, actual 2024.

## Open questions
- P1: Art. 24 credit for national strategic technologies alone. No published split was found.
- P1: Enacted investment grant amount inside the 2026 and 2027 budget lines.
- P1: Who receives the US investment support money (KRW 1,100 billion in 2026, 900.104 billion in 2027), and how much has been paid. Only press reports name the Korea-US Strategic Investment Corporation.
- P2: Acquisition tax reduction for electric vehicles, a local tax. No amount was found.
- P2: Supplementary changes in 2025 and 2026 for the nuclear, power, climate and industrial technology fund lines.
- P2: Hydrogen and electric shares of the vehicle subsidy and charging lines before 2026.
- P3: Whether the KEPCO capital, distributed grid and storage lines belong to a program.
- P3: Loan principal and other costs inside lines recorded as lending.

## Verification
An independent check on 22 December 2026 tried to disprove the records.

Checked and correct:
- All 240 rows built from the government budget data were queried again. Amount and account match in every row. The amounts are the figures confirmed by the National Assembly, not proposals.
- The 14 tax expenditure rows match the National Assembly Budget Office reports.
- The 4 rows for renewable energy supplementary budgets match the ministry attachments. The 2025 investment grant of KRW 70 billion matches the ministry release.
- The Acts behind the special accounts, government funds and policy funds were read again for the manager, the articles and the end dates.
- No row records a proposal or a bill as enacted money.

Changed:
- Effective dates of the Korea-US Strategic Investment Fund (18 June 2026), Nuclear Fund (11 September 2026), Industrial Technology Fund (18 September 2026) and Advanced Strategic Industry Fund (10 December 2025). The promulgation date, or an earlier date, had been used.
- Special Account for Regional Balanced Development: Act and managing minister added; now checked against the source.
- Resource Security Fund: now says it is not yet in operation. Climate Response Fund: earlier manager added.
- Electric and hydrogen car tax rows for 2026: the same report gives lower figures elsewhere (KRW 348.9 billion against 582.0 billion, and 4.3 billion against 20.3 billion). The table figure is kept and the difference is stated.
- Accounts without lending now say "none" for the credit account type, as in the other countries. It had been left empty.

No rows were removed.
