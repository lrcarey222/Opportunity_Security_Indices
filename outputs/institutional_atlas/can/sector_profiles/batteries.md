# Sector profile: Batteries and energy storage
Sector ids: batteries. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: ca_cabinet (1), ca_cgf (1), ca_finance (1), ca_pco (1)
- **Refining**: ca_ised (2), ca_qc_government (2), ca_cgf (1), ca_finance (1), ca_gsc_canmet (1), ca_isc_cirnac (1), ca_nrc (1), ca_nrcan (1), ca_on_government (1), ca_qc_investissement_quebec (1)
- **Components**: ca_ised (2), ca_on_government (2), ca_qc_government (2), ca_cra (1), ca_finance (1), ca_nrcan (1), ca_qc_investissement_quebec (1)
- **Assembly**: ca_qc_government (3), ca_cra (2), ca_finance (2), ca_ised (2), ca_on_government (2), ca_qc_investissement_quebec (2)
- **Deployment**: ca_finance (5), ca_cra (3), ca_cgf (1), ca_cib (1), ca_hicc (1), ca_ised (1), ca_nrcan (1), ca_on_government (1), ca_on_ieso (1), ca_on_oeb (1)
- **Recovery**: ca_qc_government (1), ca_qc_investissement_quebec (1)
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | CAN-BATTERY-PRODUCTION-SUBSIDIES; CAN-ONTARIO-AUTO-INVESTMENT; CAN-QUEBEC-BATTERY-MINERALS; CAN-SIF-EV-SUPPLY-CHAIN; CAN-SREPS |
| concessional_loan | CAN-QUEBEC-BATTERY-MINERALS; CAN-QUEBEC-ECONOMIC-DEVELOPMENT-FUND; CAN-SIF-EV-SUPPLY-CHAIN |
| demonstration_funding | CAN-NRCAN-RDD |
| enabling_infrastructure | CAN-ONTARIO-AUTO-INVESTMENT |
| investment_tax_credit | CAN-CCA-CLEAN-ENERGY; CAN-CLEAN-ELECTRICITY-ITC; CAN-CLEAN-TECH-ITC; CAN-CTM-ITC |
| loan_guarantee | CAN-QUEBEC-BATTERY-MINERALS; CAN-QUEBEC-ECONOMIC-DEVELOPMENT-FUND |
| long_term_offtake | CAN-ONTARIO-ELECTRICITY-PROCUREMENT |
| market_design_reform | CAN-ONTARIO-ELECTRICITY-PROCUREMENT |
| permitting_reform | CAN-BUILDING-CANADA-ACT |
| production_incentive | CAN-BATTERY-PRODUCTION-SUBSIDIES; CAN-ONTARIO-AUTO-INVESTMENT; CAN-ZET-RATE-REDUCTION |
| public_equity | CAN-CANADA-GROWTH-FUND; CAN-QUEBEC-BATTERY-MINERALS; CAN-QUEBEC-ECONOMIC-DEVELOPMENT-FUND |
| rd_grant_mission | CAN-NRCAN-RDD |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| ca_ita_cca | Income Tax Act, R.S.C. 1985, c. 1 (5th Supp.), s 20(1)(a) and Income Tax Regulations ss 1100, 1104 and Schedule II | in_force_amended | CAN-CCA-CLEAN-ENERGY |
| ca_ita_clean_electricity_itc | Income Tax Act, R.S.C. 1985, c. 1 (5th Supp.), s 127.491 | in_force_amended | CAN-CLEAN-ELECTRICITY-ITC |
| ca_ita_clean_technology_itc | Income Tax Act, R.S.C. 1985, c. 1 (5th Supp.), s 127.45 | in_force_amended | CAN-CLEAN-TECH-ITC |
| ca_ita_ctm_itc | Income Tax Act, R.S.C. 1985, c. 1 (5th Supp.), s 127.49 | in_force_amended | CAN-CTM-ITC |
| ca_ita_zet_rate_reduction | Income Tax Act, R.S.C. 1985, c. 1 (5th Supp.), s 125.2 | in_force_amended | CAN-ZET-RATE-REDUCTION |

## Canadian programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| CAN-BATTERY-PRODUCTION-SUBSIDIES | Production support for electric vehicle battery plants | active | grant | observed_use |
| CAN-BUILDING-CANADA-ACT | Building Canada Act and Major Projects Office | active | regulatory; coordination | indirect_enabling |
| CAN-CANADA-GROWTH-FUND | Canada Growth Fund | active | equity | observed_use |
| CAN-CCA-CLEAN-ENERGY | Accelerated capital cost allowance for clean energy equipment | active | tax_other | formal_eligibility |
| CAN-CLEAN-ELECTRICITY-ITC | Clean Electricity Investment Tax Credit | active | tax_credit | formal_eligibility |
| CAN-CLEAN-TECH-ITC | Clean Technology Investment Tax Credit | active | tax_credit | formal_eligibility |
| CAN-CTM-ITC | Clean Technology Manufacturing investment tax credit | active | tax_credit | formal_eligibility |
| CAN-NRCAN-RDD | Energy Innovation Program | active | grant | observed_use |
| CAN-ONTARIO-AUTO-INVESTMENT | Ontario support for vehicle and battery plants | active | grant | observed_use |
| CAN-ONTARIO-ELECTRICITY-PROCUREMENT | Ontario long-term electricity purchases | active | capacity_contract | observed_use |
| CAN-QUEBEC-BATTERY-MINERALS | Quebec investments in battery minerals and battery plants | active | equity; direct_loan; loan_guarantee; grant | observed_use |
| CAN-QUEBEC-ECONOMIC-DEVELOPMENT-FUND | Quebec economic development fund outside battery minerals | active | direct_loan; equity; loan_guarantee; grant | observed_use |
| CAN-SIF-EV-SUPPLY-CHAIN | Strategic Response Fund support for electric vehicle and battery supply chain projects | active | grant; direct_loan | observed_use |
| CAN-SREPS | Smart Renewables and Electrification Pathways Program | active | grant | observed_use |
| CAN-ZET-RATE-REDUCTION | Reduced tax rates for zero-emission technology manufacturers | active | tax_other | formal_eligibility |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| CAN-SIF-EV-SUPPLY-CHAIN | Batteries | Assembly | obligated | C$1.27bn |
| CAN-ONTARIO-AUTO-INVESTMENT | Batteries | Assembly | obligated | C$1.00bn |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Refining | equity_exposure | C$891.3m |
| CAN-CIB | Batteries | Deployment | loan_principal | C$656.2m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Assembly | loan_principal | C$557.7m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Refining | loan_principal | C$321.0m |
| CAN-CANADA-GROWTH-FUND | Batteries | Deployment | loan_principal | C$234.7m |
| CAN-BATTERY-PRODUCTION-SUBSIDIES | Batteries | Assembly | outlaid | C$208.7m |
| CAN-CANADA-GROWTH-FUND | Batteries | Refining | equity_exposure | C$201.6m |
| CAN-SIF-EV-SUPPLY-CHAIN | Batteries | Refining | obligated | C$170.3m |
| CAN-CANADA-GROWTH-FUND | Batteries | Extraction | equity_exposure | C$145.0m |
| CAN-ALUMINIUM-SUPPORT | Batteries | Refining | obligated | C$100.0m |
| CAN-ALUMINIUM-SUPPORT | Batteries | Refining | loan_principal | C$80.0m |
| CAN-SIF-EV-SUPPLY-CHAIN | Batteries | Components | obligated | C$70.0m |
| CAN-SREPS | Batteries | Deployment | obligated | C$50.0m |
| CAN-CRITICAL-MINERALS-PROGRAMS | Batteries | Refining | obligated | C$36.5m |
| CAN-SIF-EV-SUPPLY-CHAIN | Batteries | Deployment | loan_principal | C$27.0m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Recovery | equity_exposure | C$7.5m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Recovery | loan_principal | C$2.1m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Recovery | obligated | C$1.0m |
| CAN-QUEBEC-BATTERY-MINERALS | Batteries | Refining | obligated | C$1.0m |

## Committees of Parliament
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| ca_hc_fina | Standing Committee on Finance | 5 | inferred; rule_interpretation |
| ca_sen_nffn | Standing Senate Committee on National Finance | 1 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| CAN-ARR-CHN-ECONOMIC-TRADE | Canada-China preliminary agreement-in-principle on economic and trade issues (January 2026) | CHN | operating |
| CAN-ARR-JPN-ENERGY-RESOURCES | Canada-Japan joint statement on cooperation in the energy resources sector | JPN | signed |
| CCRM-M4 | G7 Critical Minerals Action Plan (endorsed by Australia) | FRA; DEU; ITA; JPN; GBR; USA; EUU; AUS | operating |
| JPN-ARR-CAN-BATTERY-MOC | Canada-Japan Memorandum of Cooperation concerning Battery Supply Chains | JPN | signed |
| KOR-ARR-CAN-INDUSTRY | Korea-Canada memorandum of understanding on industrial cooperation | KOR | signed |
| USAU-M7 | Joint Ministerial Statement on Addressing Structural Excess Capacity (sectoral platforms) | ARG; AUS; EUU; FRA; DEU; IND; ITA; JPN; KOR; MEX; POL; TUR; GBR; USA | signed |
| USCA-M1 | United States-Mexico-Canada Agreement (USMCA) and its joint review | USA; MEX | in_force |
| USCA-M3 | Canada-US Joint Action Plan on Critical Minerals Collaboration | USA | unknown |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| monitoring_evaluation | descriptive_audit | Auditor General of Québec, report of June 2026, chapter 2 | Aide financière relative à la filière batterie, rapport de juin 2026, chapitre 2 | The auditor reviewed 29 files in 11 battery sector companies with about CAD 2.2 billion approved. It reports that goals and timelines were not set and that the follow-up of risks was not documented. |
| public_finance_performance | modelled_result | pbo-2023-battery-break-even-f1 | Break-even Analysis of Production Subsidies for Stellantis-LGES and Volkswagen | Parliamentary Budget Officer, Break-even Analysis (2023): the office estimates that government revenues from the Volkswagen and Stellantis-LGES plants equal the announced production subsidies of C$28.2 billion after twenty years. |
| public_finance_performance | modelled_result | pbo-2023-battery-costing-f1 | Costing Support for EV Battery Manufacturing | Parliamentary Budget Officer, Costing Support for EV Battery Manufacturing (2023): the office estimates the total cost of support for Northvolt, Volkswagen and Stellantis-LGES at C$43.6 billion over 2022-23 to 2032-33, compared with announced costs of C$37.7 billion. |
| public_finance_performance | modelled_result | pbo-2024-investment-tax-credits-f1 | Long-Term Fiscal Cost of Major Economic Investment Tax Credits | Parliamentary Budget Officer, Long-Term Fiscal Cost of Major Economic Investment Tax Credits (2024): the office projects a total cost of C$103 billion over 2022-23 to 2034-35 for six investment tax credits, compared with C$93 billion in Budget 2024. |

## Coverage bases and data limitations
- Programs by basis: 5 formal eligibility or explicit targeting, 9 observed use, 1 indirect enabling or potential applicability (independently sourced). For comparison, 19 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS Canadian subsidy ledgers that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Provincial programs are recorded only where a NEIS record or the ledger covers them.
- Verification: 0 AI-extracted, 15 source-checked, 0 researcher-verified.

