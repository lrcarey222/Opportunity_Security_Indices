# Sector profile: Electric vehicles
Sector ids: evs. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: de_bmwe (1), de_kfw (1)
- **Refining**: no mapped programs
- **Components**: de_bmftr (1), de_bmv (1), de_bmwe (1), de_project_agencies (1)
- **Assembly**: no mapped programs
- **Deployment**: de_bmv (3), de_project_agencies (2), de_sub_laender (2), de_bafa (1), de_bmf (1), de_bmftr (1), de_bmukn (1), de_bmwe (1), de_now_gmbh (1), de_sub_municipalities (1), de_zoll (1)
- **Recovery**: no mapped programs
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | DEU-EV-PROCUREMENT; DEU-EV-PURCHASE-2026; DEU-NIP-HYDROGEN |
| demand_mandate | DEU-EV-PROCUREMENT |
| demonstration_funding | DEU-NIP-HYDROGEN |
| enabling_infrastructure | DEU-EV-CHARGING |
| government_procurement | DEU-EV-CHARGING |
| investment_tax_credit | DEU-EV-COMPANY-CAR-TAX |
| rd_grant_mission | DEU-EMOBILITY-BATTERY-RD |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| de_bho_funding_guidelines | Federal Budget Code (BHO) §§ 7, 23, 38, 39, 44, 55, 65, 91 | in_force_amended | DEU-EMOBILITY-BATTERY-RD; DEU-EV-CHARGING; DEU-EV-PROCUREMENT; DEU-NIP-HYDROGEN |
| de_charging_rules | Fast Charging Act (SchnellLG) §§ 3, 6, 8, 9; Buildings Electric Mobility Infrastructure Act (GEIG) §§ 6, 8, 10, 14 | in_force_amended | DEU-EV-CHARGING |
| de_ev_tax_provisions | Motor Vehicle Tax Act (KraftStG) § 3d; Income Tax Act (EStG) §§ 3 no 46, 6(1) no 4, 7(2a) | in_force_amended | DEU-EV-COMPANY-CAR-TAX |
| de_investment_booster_2025 | Investment Booster Act arts 1-3; Income Tax Act (EStG) §§ 6, 7; Corporation Tax Act (KStG) § 23 | in_force | DEU-EV-COMPANY-CAR-TAX |
| de_ktfg | Climate and Transformation Fund Act (KTFG) §§ 2-4, 6, 8 | in_force_amended | DEU-EMOBILITY-BATTERY-RD; DEU-EV-CHARGING; DEU-EV-PROCUREMENT; DEU-NIP-HYDROGEN |
| de_saubfahrzeugbeschg | Clean Vehicles Procurement Act (SaubFahrzeugBeschG) §§ 3, 5, 6, 9 | in_force_amended | DEU-EV-PROCUREMENT |

## German programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| DEU-EMOBILITY-BATTERY-RD | Research and development for electric mobility and batteries | active | grant | explicit_targeting |
| DEU-EV-CHARGING | Support for charging infrastructure | active | grant; procurement | explicit_targeting |
| DEU-EV-COMPANY-CAR-TAX | Tax advantages for electric vehicles | active | tax_other | explicit_targeting |
| DEU-EV-PROCUREMENT | Purchase support for electric buses and trucks | active | grant; regulatory | explicit_targeting |
| DEU-EV-PURCHASE-2026 | Electric car support for households | active | grant | observed_use |
| DEU-NIP-HYDROGEN | National Innovation Programme Hydrogen and Fuel Cell Technology | active | grant | formal_eligibility |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| DEU-EV-PROCUREMENT | Electric Vehicles | Deployment | outlaid | €1.90bn |
| DEU-EV-CHARGING | Electric Vehicles | Deployment | outlaid | €1.47bn |
| DEU-EMOBILITY-BATTERY-RD | Electric Vehicles | Deployment | outlaid | €1.25bn |
| DEU-RAW-MATERIALS-FUND | Electric Vehicles | Extraction | equity_exposure | €25.0m |

## Committees of the Bundestag and the Bundesrat
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| de_br_finanzen | Finance Committee (Bundesrat) | 5 | inferred |
| de_br_verkehr | Transport Committee (Bundesrat) | 2 | inferred |
| de_bt_finanzen | Finance Committee | 1 | inferred |
| de_bt_haushalt | Budget Committee | 4 | formal_rule |
| de_bt_rechnungspruefung | Public Accounts Committee | 4 | inferred |
| de_bt_verkehr | Transport Committee | 2 | inferred |
| de_bt_wirtschaft_energie | Committee on Economic Affairs and Energy | 4 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| USAU-M7 | Joint Ministerial Statement on Addressing Structural Excess Capacity (sectoral platforms) | ARG; AUS; CAN; EUU; FRA; IND; ITA; JPN; KOR; MEX; POL; TUR; GBR; USA | signed |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| program_implementation | causal_research | li2017market-f2 | li2017market: Journal of the Association of Environmental and Resource Economists 4(1): 89-133 (2017) | [comparable instrument abroad: United States] The abstract attributes about 40 percent of 2011-13 EV sales to the federal credit, with feedback loops explaining about 40 percent of that increase. |
| program_implementation | causal_research | li2017market-f3 | li2017market: Journal of the Association of Environmental and Resource Economists 4(1): 89-133 (2017) | [comparable instrument abroad: United States] The abstract reports that an equal-cost charging-station subsidy could have been more than twice as effective in raising EV adoption as the purchase credit. |

## Coverage bases and data limitations
- Programs by basis: 5 formal eligibility or explicit targeting, 1 observed use, 0 indirect enabling or potential applicability (independently sourced). For comparison, 6 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS German subsidy ledger that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Länder programs are recorded at a general level only.
- Verification: 0 AI-extracted, 6 source-checked, 0 researcher-verified.

