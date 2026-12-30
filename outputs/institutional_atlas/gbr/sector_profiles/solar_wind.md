# Sector profile: Solar / Wind
Sector ids: solar, wind. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: no mapped programs
- **Refining**: uk_apc (1), uk_dbt (1), uk_ukri (1)
- **Components**: uk_dbt (3), uk_desnz (3), uk_gbe (1), uk_hmrc (1), uk_lccc (1), uk_neso (1), uk_ukef (1)
- **Assembly**: uk_desnz (1), uk_gbe (1)
- **Deployment**: uk_desnz (8), uk_dbt (2), uk_hmt (2), uk_neso (2), uk_ofgem (2), uk_crown_estate (1), uk_crown_estate_scotland (1), uk_gbe (1), uk_hmrc (1), uk_lccc (1), uk_mhclg (1), uk_nwf (1), uk_planning_inspectorate (1), uk_sub_local (1), uk_ukef (1)
- **Recovery**: no mapped programs
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | UK-CFD; UK-GREAT-BRITISH-ENERGY; UK-STEEL-SUPPORT; UK-WARM-HOMES; UK-WIND-GRID-MFG |
| concessional_loan | UK-GREAT-BRITISH-ENERGY; UK-NATIONAL-WEALTH-FUND; UK-WARM-HOMES |
| demand_mandate | UK-RENEWABLES-OBLIGATION |
| demonstration_funding | UK-NZIP |
| enabling_infrastructure | UK-CROWN-ESTATE-LEASING |
| export_finance_promotion | UK-UKEF-ENERGY-EXPORTS |
| import_tariff_or_restriction | UK-STEEL-SUPPORT; UK-WIND-GRID-MFG |
| interconnection_access_rules | UK-GRID-CONNECTIONS-REFORM |
| investment_tax_credit | UK-VAT-RELIEF |
| loan_guarantee | UK-NATIONAL-WEALTH-FUND; UK-STEEL-SUPPORT; UK-UKEF-ENERGY-EXPORTS |
| permitting_reform | UK-PLANNING-REFORM |
| price_floor_cfd | UK-CFD; UK-RENEWABLES-OBLIGATION |
| public_equity | UK-GREAT-BRITISH-ENERGY; UK-NATIONAL-WEALTH-FUND; UK-STEEL-SUPPORT |
| rd_grant_mission | UK-NZIP |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| uk_electricity_act_1989 | Electricity Act 1989 (c. 29) ss 3A, 4, 6, 6C, 9, 10P, 11A, 25, 32-32A, 36, 37 | in_force_amended | UK-GRID-CONNECTIONS-REFORM; UK-RENEWABLES-OBLIGATION |
| uk_energy_act_2008 | Energy Act 2008 (c. 32) ss 2-4, 17-18, 41, 45-46, 88, 100 | in_force_amended | UK-RENEWABLES-OBLIGATION |
| uk_energy_act_2013 | Energy Act 2013 (c. 32) ss 1, 6-23, 27-33, 57, 77-78, 131 | in_force_amended | UK-CFD |
| uk_energy_prices_act_2022 | Energy Prices Act 2022 (c. 44) ss 1-13, 16, 18; schs 5, 6 | in_force_phasing_out | UK-RENEWABLES-OBLIGATION |
| uk_environment_act_grants | Environmental Protection Act 1990 (c. 43) s 153; Energy Act 2023 (c. 52) ss 129, 320 | in_force_amended | UK-WARM-HOMES |
| uk_gbe_act_2025 | Great British Energy Act 2025 (c. 16) ss 1-9 | in_force | UK-GREAT-BRITISH-ENERGY |
| uk_planning_act_2008 | Planning Act 2008 (c. 29) ss 14, 15, 31, 35, 103-105, 114 | in_force_amended | UK-PLANNING-REFORM |
| uk_planning_infrastructure_act_2025 | Planning and Infrastructure Act 2025 (c. 34) ss 1-30, 49-50, 54, 58 | in_force | UK-GRID-CONNECTIONS-REFORM; UK-PLANNING-REFORM |
| uk_subsidy_control_act_2022 | Subsidy Control Act 2022 (c. 23) ss 9-70 and schs 1-2; SI 2022/1246 | in_force_amended | UK-CFD |
| uk_town_country_planning | Town and Country Planning Act 1990 (c. 8) ss 57, 59, 62A, 70, 77, 106 | in_force_amended | UK-PLANNING-REFORM |
| uk_vat_energy_saving_relief | Value Added Tax Act 1994 (c. 23) sch 8 group 23; sch 7A group 2 | in_force_amended | UK-VAT-RELIEF |

## UK programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| UK-CFD | Contracts for Difference | active | regulatory; grant | explicit_targeting; observed_use |
| UK-CROWN-ESTATE-LEASING | Seabed leasing for offshore wind | active | regulatory | observed_use |
| UK-GREAT-BRITISH-ENERGY | Great British Energy investment | active | equity; grant; direct_loan | explicit_targeting; observed_use |
| UK-GRID-CONNECTIONS-REFORM | Grid connections reform | active | regulatory | formal_eligibility |
| UK-NATIONAL-WEALTH-FUND | National Wealth Fund | active | direct_loan; loan_guarantee; equity | observed_use |
| UK-NZIP | Net Zero Innovation Portfolio | closed_to_new_awards | grant; procurement | observed_use |
| UK-PLANNING-REFORM | Planning reform for energy projects | active | regulatory | explicit_targeting |
| UK-RENEWABLES-OBLIGATION | Renewables Obligation and Feed-in Tariffs | active_legacy_only | regulatory | formal_eligibility |
| UK-STEEL-SUPPORT | Support for the steel industry | active | grant; loan_guarantee; equity; trade_measure | potential_applicability |
| UK-UKEF-ENERGY-EXPORTS | UK Export Finance support for energy exports | active | loan_guarantee; insurance; direct_loan | observed_use |
| UK-VAT-RELIEF | VAT relief on energy-saving materials | active | tax_other | formal_eligibility |
| UK-WARM-HOMES | Warm Homes Plan | active | grant; direct_loan | explicit_targeting |
| UK-WIND-GRID-MFG | Support for offshore wind and grid manufacturing | active_legacy_only | grant; trade_measure | observed_use |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| UK-NATIONAL-WEALTH-FUND | Wind | Deployment | loan_principal | £1.22bn |
| UK-GREAT-BRITISH-ENERGY | Solar | Deployment | obligated | £265.6m |
| UK-UKEF-ENERGY-EXPORTS | Solar | Deployment | guarantee_exposure | £210.9m |
| UK-WIND-GRID-MFG | Wind | Deployment | obligated | £157.9m |
| UK-UKEF-ENERGY-EXPORTS | Wind | Deployment | guarantee_exposure | £125.1m |
| UK-NZIP | Wind | Deployment | obligated | £31.7m |
| UK-WIND-GRID-MFG | Wind | Components | obligated | £20.0m |
| UK-GREAT-BRITISH-ENERGY | Wind | Deployment | obligated | £10.6m |
| UK-GREAT-BRITISH-ENERGY | Wind | Deployment | equity_exposure | £5.8m |
| UK-GREAT-BRITISH-ENERGY | Solar | Assembly | equity_exposure | £3.8m |
| UK-GREAT-BRITISH-ENERGY | Solar | Components | equity_exposure | £3.8m |
| UK-DRIVE35-ATF | Wind | Refining | obligated | £2.0m |

## Committees of Parliament
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| uk_hc_business_trade | Business, Innovation, Science and Trade Committee | 1 | inferred |
| uk_hc_efra | Environment, Food and Rural Affairs Committee | 1 | inferred |
| uk_hc_energy_security | Energy Security and Net Zero Committee | 6 | inferred |
| uk_hc_housing | Housing, Communities and Local Government Committee | 2 | inferred |
| uk_hc_treasury | Treasury Committee | 1 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| DEU-ARR-NORTH-SEAS | Hamburg Declaration of the North Sea Summit | BEL; DNK; FRA; DEU; IRL; LUX; NLD; NOR | signed |
| EU-ARR-JETP | Just Energy Transition Partnerships with South Africa, Indonesia, Viet Nam and Senegal | ZAF; IDN; VNM; SEN | operating |
| FRA-ARR-GBR-ENERGY | UK-France energy partnership and civil nuclear cooperation | FRA | operating |
| GBR-ARR-DEU-KENSINGTON | UK-Germany Treaty on Friendship and Bilateral Cooperation (Kensington Treaty) | DEU | in_force |
| GBR-ARR-NOR-GREEN-INDUSTRIAL | UK-Norway Green Industrial Partnership | NOR | signed |
| JPN-ARR-GBR-HIROSHIMA-ACCORD | Hiroshima Accord: an enhanced UK-Japan global strategic partnership (energy, critical minerals and semiconductor items) | JPN | signed |
| KOR-ARR-GBR-CLEAN-ENERGY | Korea-UK Clean Energy Partnership and nuclear cooperation memorandum | KOR | signed |
| USAU-M7 | Joint statement on structural excess capacity (OECD, Paris, October 2026) | USA; ARG; AUS; CAN; EUU; FRA; DEU; IND; ITA; JPN; KOR; MEX; POL; TUR | signed |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| interagency_coordination | descriptive_audit | nao-2023-net-zero-innovation-f1 | Support for innovation to deliver net zero | National Audit Office, Support for innovation to deliver net zero (2023): the auditors state that there is a lack of clarity over who is responsible for overseeing end-to-end progress across the innovation system in the priority areas. |
| monitoring_evaluation | descriptive_audit | nao2017hinkley-f5 | nao2017hinkley: UK National Audit Office, Report by the Comptroller and Auditor General, HC 40, Session 2017-18 (2017) | Hinkley Point C: the department had no plan for realising the wider benefits and could not oblige the developer to use UK suppliers. |
| procurement | qualitative_institutional | fleck2023achieving-f1 | fleck2023achieving: Energy Policy 173: 113357 (2023) | [cross-country finding] Only six of the countries studied stated coherent objective sets; the rest combine at least one conflicting pair, such as support cost efficiency with actor diversity or security of supply, which cannot all be maximised by one auction design. |
| procurement | qualitative_institutional | fleck2023achieving-f2 | fleck2023achieving: Energy Policy 173: 113357 (2023) | [cross-country finding] Across auctions, necessary conditions mostly fit theory, but sufficiency results show design choices are mostly not congruent with stated objective combinations; at country level most designs are congruent or prioritise an objective, with three of 23 schemes (Germany, Lithuania, Netherlands) judged in need of change. |
| procurement | qualitative_institutional | INST-022 | Curated institutional case | Curated institutional case on the negotiation of the Hinkley Point C contract with a single developer. |
| procurement | associational_research | jansen2020offshore-f1 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | [cross-country finding] Harmonised revenue requirements fell about 5.8% a year across all auctions and about 11.9% a year for auctions from 2015, converging towards 50-70 EUR/MWh for farms due after 2020. |
| procurement | associational_research | jansen2020offshore-f3 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | [cross-country finding] After harmonisation, expected lifetime revenues are similar across countries with very different auction designs, with no outliers attributable to design; the authors infer design is not particularly influential on the outcome. |
| procurement | descriptive_audit | nao-2018-cfd-auction-f1 | The 2017 auction for low-carbon electricity generation contracts | National Audit Office, The 2017 auction for low-carbon electricity generation contracts (2018): the auditors state that the 2017 auction resulted in lower costs for new offshore wind farms than the government expected. |
| procurement | descriptive_audit | nao2017hinkley-f3 | nao2017hinkley: UK National Audit Office, Report by the Comptroller and Auditor General, HC 40, Session 2017-18 (2017) | Hinkley Point C: the government negotiated with one developer and did not wait for competing nuclear developers. |
| program_implementation | associational_research | lewis2007fostering-f1 | lewis2007fostering: Energy Policy (2007) | [cross-country finding] The leading turbine manufacturers in 2004 were based in the five largest wind markets, which together supplied 94 percent of turbines installed worldwide; Germany, Spain and Denmark combined large markets with stable feed-in tariffs. |
| program_implementation | descriptive_audit | nao-2021-green-homes-grant-f1 | Green Homes Grant Voucher Scheme | National Audit Office, Green Homes Grant Voucher Scheme (2021): the auditors expected the scheme to upgrade 47,500 homes at a cost of about £314 million, including £50.5 million for programme management and administration, and state that rushed delivery significantly reduced the benefits. |
| program_implementation | descriptive_audit | nao-2026-transmission-f2 | Upgrading the electricity transmission network (summary) | National Audit Office, Upgrading the electricity transmission network (2026): the auditors report that the share of projects offered a connection at the time they wanted fell from 64% in 2019-20 to 16% in 2023-24. |
| program_implementation | descriptive_audit | nao2017hinkley-f4 | nao2017hinkley: UK National Audit Office, Report by the Comptroller and Auditor General, HC 40, Session 2017-18 (2017) | Hinkley Point C: the auditors saw a risk that the developer would seek more support and that construction risk could shift back to consumers or taxpayers. |
| public_finance_performance | associational_research | deleidi2020neither-f1 | deleidi2020neither: Energy Policy 140, 111195 (2020) | [cross-country finding] Higher public direct investment is associated with higher private renewable investment in every model, about 19-28 percent per standard deviation. No sign of crowding out. |
| public_finance_performance | associational_research | deleidi2020neither-f2 | deleidi2020neither: Energy Policy 140, 111195 (2020) | [cross-country finding] Feed-in tariffs are positively associated with private investment but less so than public investment, and turn insignificant in the first-differenced GMM model. The diesel-tax carbon proxy is positive in three models and insignificant in three. |
| public_finance_performance | modelled_result | jansen2020offshore-f2 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | [cross-country finding] Implied effective subsidy per MWh has been falling about 10 EUR/MWh per year over the last five years of auctions; the cheapest projects are subsidy-free if real wholesale prices grow above about 0.28% a year, and the 2019 UK round may be negative-subsidy. |
| public_finance_performance | descriptive_audit | nao-2026-british-steel-f1 | Investigation into the government's intervention in British Steel's Scunthorpe site (summary) | National Audit Office, Investigation into the government's intervention in British Steel's Scunthorpe site (2026): the auditors report that the department had spent £377 million by 31 January 2026, has no specific budget or limit for the cash it can provide, and has no repayment schedule in place. |
| public_finance_performance | descriptive_audit | nao2017hinkley-f1 | nao2017hinkley: UK National Audit Office, Report by the Comptroller and Auditor General, HC 40, Session 2017-18 (2017) | Hinkley Point C: the present value of expected top-up payments rose from about GBP 6 billion in October 2013 to GBP 30 billion in March 2016, because projected wholesale prices fell. |
| public_finance_performance | modelled_result | nao2017hinkley-f2 | nao2017hinkley: UK National Audit Office, Report by the Comptroller and Auditor General, HC 40, Session 2017-18 (2017) | Hinkley Point C: the sensitivity analysis of the auditors shows that the strike price rises steeply with the return that investors require. |

## Coverage bases and data limitations
- Programs by basis: 7 formal eligibility or explicit targeting, 7 observed use, 1 indirect enabling or potential applicability (independently sourced). For comparison, 10 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS UK subsidy ledger that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Programs of the devolved governments are recorded at a general level only.
- Verification: 0 AI-extracted, 13 source-checked, 0 researcher-verified.

