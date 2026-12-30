# Sector profile: Batteries and energy storage
Sector ids: batteries. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: uk_hmt (1), uk_nwf (1)
- **Refining**: uk_ukri (3), uk_dbt (2), uk_apc (1), uk_faraday_institution (1), uk_hmt (1), uk_national_labs (1), uk_nwf (1)
- **Components**: uk_dbt (3), uk_ukri (2), uk_apc (1), uk_faraday_institution (1), uk_hmrc (1), uk_hmt (1), uk_national_labs (1), uk_nwf (1), uk_ukef (1)
- **Assembly**: uk_dbt (3), uk_ukri (2), uk_apc (1), uk_faraday_institution (1), uk_hmrc (1), uk_hmt (1), uk_national_labs (1), uk_nwf (1), uk_ukef (1)
- **Deployment**: uk_desnz (5), uk_ofgem (3), uk_ukri (3), uk_dbt (2), uk_hmt (2), uk_neso (2), uk_apc (1), uk_faraday_institution (1), uk_hmrc (1), uk_lccc (1), uk_national_labs (1), uk_nwf (1), uk_sub_local (1)
- **Recovery**: uk_ukri (3), uk_dbt (2), uk_apc (1), uk_defra (1), uk_environment_agency (1), uk_faraday_institution (1), uk_national_labs (1)
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | UK-DRIVE35-ATF; UK-WARM-HOMES |
| circularity_mandate | UK-BATTERY-RECYCLING |
| concessional_loan | UK-NATIONAL-WEALTH-FUND; UK-WARM-HOMES |
| demonstration_funding | UK-DRIVE35-ATF; UK-FARADAY; UK-NZIP |
| domestic_content_rule | UK-EU-EV-ROO |
| export_finance_promotion | UK-UKEF-AUTO |
| import_tariff_or_restriction | UK-EU-EV-ROO |
| interconnection_access_rules | UK-GRID-CONNECTIONS-REFORM |
| investment_tax_credit | UK-VAT-RELIEF |
| loan_guarantee | UK-NATIONAL-WEALTH-FUND; UK-UKEF-AUTO |
| market_design_reform | UK-CAPACITY-MARKET |
| price_floor_cfd | UK-LDES |
| public_equity | UK-NATIONAL-WEALTH-FUND |
| rd_grant_mission | UK-DRIVE35-ATF; UK-FARADAY; UK-NZIP |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| uk_battery_waste_regs | Waste Batteries and Accumulators Regulations 2009 (SI 2009/890) regs 7, 9, 19; Batteries and Accumulators (Placing on the Market) Regulations 2008 (SI 2008/2164) regs 4-8 | in_force_amended | UK-BATTERY-RECYCLING |
| uk_electricity_act_1989 | Electricity Act 1989 (c. 29) ss 3A, 4, 6, 6C, 9, 10P, 11A, 25, 32-32A, 36, 37 | in_force_amended | UK-GRID-CONNECTIONS-REFORM |
| uk_environment_act_grants | Environmental Protection Act 1990 (c. 43) s 153; Energy Act 2023 (c. 52) ss 129, 320 | in_force_amended | UK-WARM-HOMES |
| uk_higher_education_research_act_2017 | Higher Education and Research Act 2017 (c. 29) Part 3 (ss 91-103) | in_force_amended | UK-DRIVE35-ATF; UK-FARADAY |
| uk_industrial_development_act_1982 | Industrial Development Act 1982 (c. 52) ss 7, 8, 10, 15 | in_force_amended | UK-DRIVE35-ATF |
| uk_planning_infrastructure_act_2025 | Planning and Infrastructure Act 2025 (c. 34) ss 1-30, 49-50, 54, 58 | in_force | UK-GRID-CONNECTIONS-REFORM |
| uk_science_technology_act_1965 | Science and Technology Act 1965 (c. 4) s 5 | in_force_amended | UK-DRIVE35-ATF |
| uk_supply_appropriation_acts | Supply and Appropriation (Main Estimates) Act 2026 (c. 25) ss 1-6 and schedules; Supply and Appropriation (Anticipation and Adjustments) Act 2026 (c. 10) | in_force | UK-DRIVE35-ATF; UK-FARADAY |
| uk_trade_act_2021_remedies | Taxation (Cross-border Trade) Act 2018 (c. 22) ss 8, 9, 11, 13-15 and schs 4-5A; Trade Act 2021 (c. 10) ss 2, 5-6 | in_force_amended | UK-EU-EV-ROO |
| uk_vat_energy_saving_relief | Value Added Tax Act 1994 (c. 23) sch 8 group 23; sch 7A group 2 | in_force_amended | UK-VAT-RELIEF |

## UK programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| UK-BATTERY-RECYCLING | Producer responsibility and recycling rules for batteries | active | regulatory | formal_eligibility |
| UK-CAPACITY-MARKET | Capacity Market | active | capacity_contract | observed_use |
| UK-DRIVE35-ATF | DRIVE35 and Automotive Transformation Fund | active | grant | formal_eligibility; observed_use |
| UK-EU-EV-ROO | Rules of origin for electric vehicles in trade with the European Union | active | trade_measure; domestic_preference | explicit_targeting |
| UK-FARADAY | Faraday Battery Challenge | closed_to_new_awards | grant | explicit_targeting; observed_use |
| UK-GRID-CONNECTIONS-REFORM | Grid connections reform | active | regulatory | formal_eligibility |
| UK-LDES | Long duration electricity storage cap and floor scheme | active | regulatory | observed_use |
| UK-NATIONAL-WEALTH-FUND | National Wealth Fund | active | direct_loan; loan_guarantee; equity | observed_use |
| UK-NZIP | Net Zero Innovation Portfolio | closed_to_new_awards | grant; procurement | observed_use |
| UK-UKEF-AUTO | Export Development Guarantees for car makers | active | loan_guarantee | observed_use |
| UK-VAT-RELIEF | VAT relief on energy-saving materials | active | tax_other | formal_eligibility |
| UK-WARM-HOMES | Warm Homes Plan | active | grant; direct_loan | explicit_targeting |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| UK-DRIVE35-ATF | Batteries | Assembly | obligated | £678.5m |
| UK-FARADAY | Batteries | Deployment | obligated | £564.0m |
| UK-NATIONAL-WEALTH-FUND | Batteries | Assembly | guarantee_exposure | £272.0m |
| UK-UKEF-AUTO | Batteries | Assembly | guarantee_exposure | £272.0m |
| UK-NATIONAL-WEALTH-FUND | Batteries | Deployment | loan_principal | £165.0m |
| UK-NATIONAL-WEALTH-FUND | Batteries | Extraction | equity_exposure | £55.0m |
| UK-NATIONAL-WEALTH-FUND | Batteries | Refining | equity_exposure | £52.6m |
| UK-NATIONAL-WEALTH-FUND | Batteries | Assembly | equity_exposure | £37.2m |
| UK-DRIVE35-ATF | Batteries | Recovery | obligated | £12.9m |
| UK-DRIVE35-ATF | Batteries | Refining | obligated | £12.9m |
| UK-DRIVE35-ATF | Batteries | Deployment | obligated | £9.4m |
| UK-CRITICAL-MINERALS | Batteries | Deployment | obligated | £2.0m |
| UK-CRITICAL-MINERALS | Batteries | Recovery | obligated | £501,042 |
| UK-CRITICAL-MINERALS | Batteries | Refining | obligated | £501,042 |

## Committees of Parliament
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| uk_hc_business_trade | Business, Innovation, Science and Trade Committee | 3 | inferred |
| uk_hc_efra | Environment, Food and Rural Affairs Committee | 2 | inferred |
| uk_hc_energy_security | Energy Security and Net Zero Committee | 3 | inferred |
| uk_hc_housing | Housing, Communities and Local Government Committee | 1 | inferred |
| uk_hc_public_accounts | Public Accounts Committee | 2 | inferred |
| uk_hc_science_innovation | Science and Technology Committee (Commons) | 2 | inferred |
| uk_hc_treasury | Treasury Committee | 3 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| EU-ARR-GBR-TCA | EU-UK Trade and Cooperation Agreement | EUU | in_force |
| USAU-M7 | Joint statement on structural excess capacity (OECD, Paris, October 2026) | USA; ARG; AUS; CAN; EUU; FRA; DEU; IND; ITA; JPN; KOR; MEX; POL; TUR | signed |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| conditionality_enforcement | modelled_result | head2024laffer-f1 | head2024laffer: Journal of International Economics 150: 103911 (2024) | [comparable instrument abroad: United States, Mexico and Canada] When firms can opt out by paying the tariff, raising a content requirement first increases regional parts sourcing by constrained compliers but, above a threshold where compliance costs exceed the tariff penalty, firms stop complying and cut regional sourcing to unconstrained levels, giving an inverted-U relationship. |
| conditionality_enforcement | associational_research | head2024laffer-f2 | head2024laffer: Journal of International Economics 150: 103911 (2024) | [comparable instrument abroad: United States, Mexico and Canada] Use of USMCA preferences for cars fell as the requirement phased up from 62.5 to 69 percent between 2019 and 2021, most sharply for Mexican cars into the US and Canada, while truck preference use (25 percent US penalty) stayed near 99 percent. |
| interagency_coordination | descriptive_audit | nao-2023-net-zero-innovation-f1 | Support for innovation to deliver net zero | National Audit Office, Support for innovation to deliver net zero (2023): the auditors state that there is a lack of clarity over who is responsible for overseeing end-to-end progress across the innovation system in the priority areas. |
| program_implementation | descriptive_audit | nao-2021-green-homes-grant-f1 | Green Homes Grant Voucher Scheme | National Audit Office, Green Homes Grant Voucher Scheme (2021): the auditors expected the scheme to upgrade 47,500 homes at a cost of about £314 million, including £50.5 million for programme management and administration, and state that rushed delivery significantly reduced the benefits. |
| program_implementation | descriptive_audit | nao-2026-transmission-f2 | Upgrading the electricity transmission network (summary) | National Audit Office, Upgrading the electricity transmission network (2026): the auditors report that the share of projects offered a connection at the time they wanted fell from 64% in 2019-20 to 16% in 2023-24. |
| public_finance_performance | associational_research | deleidi2020neither-f1 | deleidi2020neither: Energy Policy 140, 111195 (2020) | [cross-country finding] Higher public direct investment is associated with higher private renewable investment in every model, about 19-28 percent per standard deviation. No sign of crowding out. |

## Coverage bases and data limitations
- Programs by basis: 7 formal eligibility or explicit targeting, 7 observed use, 0 indirect enabling or potential applicability (independently sourced). For comparison, 10 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS UK subsidy ledger that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Programs of the devolved governments are recorded at a general level only.
- Verification: 1 AI-extracted, 11 source-checked, 0 researcher-verified.

