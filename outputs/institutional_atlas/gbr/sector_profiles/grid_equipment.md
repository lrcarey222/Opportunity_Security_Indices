# Sector profile: Grid equipment and electrical infrastructure
Sector ids: grid_equipment. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: no mapped programs
- **Refining**: no mapped programs
- **Components**: uk_dbt (2), uk_desnz (2), uk_gbe (1), uk_ukef (1)
- **Assembly**: uk_desnz (1), uk_ofgem (1)
- **Deployment**: uk_desnz (5), uk_ofgem (4), uk_neso (2), uk_hmt (1), uk_lccc (1), uk_mhclg (1), uk_nwf (1), uk_planning_inspectorate (1)
- **Recovery**: no mapped programs
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | UK-GREAT-BRITISH-ENERGY; UK-WIND-GRID-MFG |
| concessional_loan | UK-GREAT-BRITISH-ENERGY; UK-NATIONAL-WEALTH-FUND |
| enabling_infrastructure | UK-RIIO-NETWORKS |
| export_finance_promotion | UK-UKEF-ENERGY-EXPORTS |
| import_tariff_or_restriction | UK-WIND-GRID-MFG |
| interconnection_access_rules | UK-GRID-CONNECTIONS-REFORM |
| loan_guarantee | UK-NATIONAL-WEALTH-FUND; UK-UKEF-ENERGY-EXPORTS |
| market_design_reform | UK-CAPACITY-MARKET; UK-RIIO-NETWORKS |
| permitting_reform | UK-PLANNING-REFORM |
| price_floor_cfd | UK-LDES |
| public_equity | UK-GREAT-BRITISH-ENERGY; UK-NATIONAL-WEALTH-FUND |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| uk_electricity_act_1989 | Electricity Act 1989 (c. 29) ss 3A, 4, 6, 6C, 9, 10P, 11A, 25, 32-32A, 36, 37 | in_force_amended | UK-GRID-CONNECTIONS-REFORM; UK-RIIO-NETWORKS |
| uk_gas_act_1986 | Gas Act 1986 (c. 44) ss 4AA, 5, 7, 7A, 7B, 8, 23 | in_force_amended | UK-RIIO-NETWORKS |
| uk_gbe_act_2025 | Great British Energy Act 2025 (c. 16) ss 1-9 | in_force | UK-GREAT-BRITISH-ENERGY |
| uk_planning_infrastructure_act_2025 | Planning and Infrastructure Act 2025 (c. 34) ss 1-30, 49-50, 54, 58 | in_force | UK-GRID-CONNECTIONS-REFORM |
| uk_supply_appropriation_acts | Supply and Appropriation (Main Estimates) Act 2026 (c. 25) ss 1-6 and schedules; Supply and Appropriation (Anticipation and Adjustments) Act 2026 (c. 10) | in_force | UK-WIND-GRID-MFG |
| uk_trade_act_2021_remedies | Taxation (Cross-border Trade) Act 2018 (c. 22) ss 8, 9, 11, 13-15 and schs 4-5A; Trade Act 2021 (c. 10) ss 2, 5-6 | in_force_amended | UK-WIND-GRID-MFG |

## UK programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| UK-CAPACITY-MARKET | Capacity Market | active | capacity_contract | observed_use |
| UK-GREAT-BRITISH-ENERGY | Great British Energy investment | active | equity; grant; direct_loan | explicit_targeting |
| UK-GRID-CONNECTIONS-REFORM | Grid connections reform | active | regulatory | explicit_targeting |
| UK-LDES | Long duration electricity storage cap and floor scheme | active | regulatory | observed_use |
| UK-NATIONAL-WEALTH-FUND | National Wealth Fund | active | direct_loan; loan_guarantee; equity | observed_use |
| UK-PLANNING-REFORM | Planning reform for energy projects | active | regulatory | observed_use |
| UK-RIIO-NETWORKS | Network price controls (RIIO) | active | regulatory | explicit_targeting; indirect_enabling |
| UK-UKEF-ENERGY-EXPORTS | UK Export Finance support for energy exports | active | loan_guarantee; insurance; direct_loan | observed_use |
| UK-WIND-GRID-MFG | Support for offshore wind and grid manufacturing | active_legacy_only | grant; trade_measure | formal_eligibility |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| UK-NATIONAL-WEALTH-FUND | Electric Grid | Deployment | guarantee_exposure | £800.0m |
| UK-NATIONAL-WEALTH-FUND | Electric Grid | Deployment | loan_principal | £750.0m |
| UK-NATIONAL-WEALTH-FUND | Electric Grid | Deployment | equity_exposure | £200.0m |

## Committees of Parliament
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| uk_hc_business_trade | Business, Innovation, Science and Trade Committee | 1 | inferred |
| uk_hc_energy_security | Energy Security and Net Zero Committee | 3 | inferred |
| uk_hc_housing | Housing, Communities and Local Government Committee | 1 | inferred |
| uk_hc_public_accounts | Public Accounts Committee | 1 | inferred |
| uk_hc_treasury | Treasury Committee | 1 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| EU-ARR-JETP | Just Energy Transition Partnerships with South Africa, Indonesia, Viet Nam and Senegal | ZAF; IDN; VNM; SEN | operating |
| FRA-ARR-GBR-ENERGY | UK-France energy partnership and civil nuclear cooperation | FRA | operating |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| program_implementation | associational_research | lewis2007fostering-f1 | lewis2007fostering: Energy Policy (2007) | [cross-country finding] The leading turbine manufacturers in 2004 were based in the five largest wind markets, which together supplied 94 percent of turbines installed worldwide; Germany, Spain and Denmark combined large markets with stable feed-in tariffs. |
| program_implementation | descriptive_audit | nao-2026-transmission-f1 | Upgrading the electricity transmission network (summary) | National Audit Office, Upgrading the electricity transmission network (2026): the auditors report that costs of managing grid constraints rose from £0.6 billion in 2018-19 to £1.9 billion in 2025-26 (2024 prices). |
| program_implementation | descriptive_audit | nao-2026-transmission-f2 | Upgrading the electricity transmission network (summary) | National Audit Office, Upgrading the electricity transmission network (2026): the auditors report that the share of projects offered a connection at the time they wanted fell from 64% in 2019-20 to 16% in 2023-24. |
| public_finance_performance | associational_research | deleidi2020neither-f1 | deleidi2020neither: Energy Policy 140, 111195 (2020) | [cross-country finding] Higher public direct investment is associated with higher private renewable investment in every model, about 19-28 percent per standard deviation. No sign of crowding out. |

## Coverage bases and data limitations
- Programs by basis: 4 formal eligibility or explicit targeting, 5 observed use, 1 indirect enabling or potential applicability (independently sourced). For comparison, 4 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS UK subsidy ledger that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Programs of the devolved governments are recorded at a general level only.
- Verification: 0 AI-extracted, 9 source-checked, 0 researcher-verified.

