# Sector profile: Solar / Wind
Sector ids: solar, wind. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).

## Supply chain and institutions
Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).

- **Extraction**: de_bmwe (1), de_kfw (1)
- **Refining**: no mapped programs
- **Components**: de_bmwe (1), de_project_agencies (1), eu_commission (1)
- **Assembly**: de_bmwe (4), de_bmf (2), eu_commission (2), de_bnetza (1), de_export_mandatary (1), de_project_agencies (1), de_tso_stakes (1)
- **Deployment**: de_bmwe (6), de_bnetza (3), de_sub_laender (2), de_tso_stakes (2), de_bafa (1), de_bmf (1), de_bsh (1), de_export_mandatary (1), de_sub_municipalities (1), eu_commission (1)
- **Recovery**: no mapped programs
- **All**: no mapped programs

## Policy instruments
| Instrument | Programs |
|---|---|
| capital_grant | DEU-HEAT-NETWORKS; DEU-TCTF-NET-ZERO-SCHEME |
| concessional_loan | DEU-TCTF-NET-ZERO-SCHEME |
| enabling_infrastructure | DEU-GRID-EXPANSION |
| export_finance_promotion | DEU-EXPORT-CREDIT-ENERGY |
| loan_guarantee | DEU-SIEMENS-ENERGY-GUARANTEE; DEU-TCTF-NET-ZERO-SCHEME |
| market_design_reform | DEU-EEG; DEU-WINDSEEG |
| permitting_reform | DEU-GRID-EXPANSION; DEU-ONSHORE-WIND-LAND; DEU-WINDSEEG |
| price_floor_cfd | DEU-EEG |

## Applicable statutory authorities
| Authority | Citation | Legal status | Via programs |
|---|---|---|---|
| de_bho_funding_guidelines | Federal Budget Code (BHO) §§ 7, 23, 38, 39, 44, 55, 65, 91 | in_force_amended | DEU-HEAT-NETWORKS; DEU-TCTF-NET-ZERO-SCHEME |
| de_bimschg | Federal Immission Control Act (BImSchG) §§ 4, 6, 10, 16b, 37a-37h, 48 | in_force_amended | DEU-ONSHORE-WIND-LAND |
| de_eeg | Renewable Energy Sources Act (EEG 2023) §§ 1, 2, 4, 28-28f, 85, 88-88f, 98, 99, 101 | in_force_amended | DEU-EEG |
| de_enwg | Energy Industry Act (EnWG) §§ 12a-12e, 13e, 21a, 24c, 28q-28s, 35a-35i, 54, 54a, 59, 118a | in_force_amended | DEU-EEG |
| de_ktfg | Climate and Transformation Fund Act (KTFG) §§ 2-4, 6, 8 | in_force_amended | DEU-TCTF-NET-ZERO-SCHEME |
| de_svikg | Act on the Special Fund for Infrastructure and Climate Neutrality (SVIKG) §§ 2-11; Basic Law art 143h | in_force | DEU-HEAT-NETWORKS |
| de_windbg | Wind Energy Land Requirements Act (WindBG) §§ 3, 6-6b, 7 and Annex | in_force_amended | DEU-ONSHORE-WIND-LAND |
| de_windseeg | Offshore Wind Energy Act (WindSeeG) §§ 1, 2a, 5, 14, 17, 66 | in_force_amended | DEU-WINDSEEG |
| eu_cisaf_2025 | Commission Communication C/2025/3602 sections 3-9, points 59, 77-78, 120, 126, 146-156, 160-185, 198, 201-216; Annex II; Treaty on the Functioning of the European Union art 107(3)(c) | in_force_amended | DEU-TCTF-NET-ZERO-SCHEME |
| eu_tctf_2023 | Commission Communication 2023/C 101/03 sections 2.1-2.8, points 77-86; Treaty on the Functioning of the European Union art 107(3)(b), (c) | repealed | DEU-TCTF-NET-ZERO-SCHEME |

## German programs
| Program | Name | Status | Financial form | Coverage basis |
|---|---|---|---|---|
| DEU-EEG | Renewable Energy Sources Act support (market premium and auctions) | active | regulatory; grant | explicit_targeting; observed_use |
| DEU-EXPORT-CREDIT-ENERGY | Export credit guarantees for energy equipment | active | loan_guarantee; insurance | observed_use |
| DEU-GRID-EXPANSION | Expansion of the transmission grid | active | regulatory | indirect_enabling |
| DEU-HEAT-NETWORKS | Federal Funding for Efficient Heat Networks | active | grant | formal_eligibility |
| DEU-ONSHORE-WIND-LAND | Land targets and faster permits for onshore wind | active | regulatory | explicit_targeting |
| DEU-SIEMENS-ENERGY-GUARANTEE | Federal guarantee for Siemens Energy | terminated | loan_guarantee | indirect_enabling |
| DEU-TCTF-NET-ZERO-SCHEME | Grants for battery and net-zero technology factories | active | grant; direct_loan; loan_guarantee; tax_other | formal_eligibility |
| DEU-WINDSEEG | Offshore wind site planning and auctions | active | regulatory | explicit_targeting |

## Available expenditure data (observed use)
Ledger attribution, award years 2018-2025: commitments (`obligated`), loan principal and equity at face value, and paid production or underwriting payments (`outlaid`); cell shares rest on the ledger's classification rules. Measures are not additive.

| Program | Technology | Stage | Measure | Amount |
|---|---|---|---|---|
| DEU-EEG | Solar | Deployment | outlaid | €18.31bn |
| DEU-EEG | Wind | Deployment | outlaid | €18.31bn |
| DEU-EXPORT-CREDIT-ENERGY | Solar | Deployment | guarantee_exposure | €183.0m |
| DEU-EXPORT-CREDIT-ENERGY | Wind | Deployment | guarantee_exposure | €183.0m |
| DEU-RAW-MATERIALS-FUND | Wind | Extraction | equity_exposure | €25.0m |

## Committees of the Bundestag and the Bundesrat
Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).

| Committee | Name | Programs | Basis |
|---|---|---|---|
| de_br_finanzen | Finance Committee (Bundesrat) | 2 | inferred |
| de_br_staedtebau | Committee on Urban Development, Housing and Regional Planning (Bundesrat) | 1 | inferred |
| de_br_umwelt | Committee on the Environment, Nature Conservation and Nuclear Safety (Bundesrat) | 3 | inferred |
| de_br_verkehr | Transport Committee (Bundesrat) | 1 | inferred |
| de_br_wirtschaft | Economic Affairs Committee (Bundesrat) | 2 | inferred |
| de_bt_haushalt | Budget Committee | 2 | formal_rule; inferred |
| de_bt_rechnungspruefung | Public Accounts Committee | 2 | inferred |
| de_bt_umwelt | Committee on the Environment, Climate Action, Nature Conservation and Nuclear Safety | 3 | inferred |
| de_bt_wirtschaft_energie | Committee on Economic Affairs and Energy | 4 | inferred |

## International institutional relationships
| Id | Arrangement | Partners | Status |
|---|---|---|---|
| AUS-ARR-DEU-HYDROGEN | Australia-Germany Hydrogen Accord and the German-Australian Hydrogen Innovation and Technology Incubator (HyGATE) | AUS | operating |
| DEU-ARR-CHL-ENERGY | German-Chilean Energy Partnership | CHL | operating |
| DEU-ARR-DNK-ENERGY | Germany-Denmark strategic partnership on energy | DNK | signed |
| DEU-ARR-IND-HYDROGEN | Indo-German Green Hydrogen Roadmap under the Green and Sustainable Development Partnership | IND | operating |
| DEU-ARR-NORTH-SEAS | Hamburg Declaration of the North Sea Summit | BEL; DNK; FRA; IRL; LUX; NLD; NOR; GBR | signed |
| DEU-ARR-USA-ENERGY | US-German energy partnership | USA | operating |
| EU-ARR-JETP | Just Energy Transition Partnerships with South Africa, Indonesia, Viet Nam and Senegal | ZAF; IDN; VNM; SEN | operating |
| USAU-M7 | Joint Ministerial Statement on Addressing Structural Excess Capacity (sectoral platforms) | ARG; AUS; CAN; EUU; FRA; IND; ITA; JPN; KOR; MEX; POL; TUR; GBR; USA | signed |

## Evidence Base
| Theme | Evidence class | Ref | Study | What it documents |
|---|---|---|---|---|
| disbursement_delivery | descriptive_audit | brh-2024-energy-transition-f1 | Special report: Implementation of the energy transition for electricity supply (German) | Federal Court of Audit, special report on the energy transition (2024): the auditors report that at the end of September 2023 the expansion of the transmission grid was seven years and 6,000 kilometres behind the original plan. |
| interagency_coordination | qualitative_institutional | INST-035 | Curated institutional case | Curated institutional case on deployment support for solar power without coordination for the manufacturing sector. |
| international_cooperation | causal_research | gerarden2023demanding-f3 | gerarden2023demanding: Management Science 69(12): 7799-7820 (2023) | Most of the additional adoption induced by German-subsidy innovation occurs outside Germany; the author argues these cross-border innovation spillovers may lead national governments to underinvest, strengthening the case for international coordination. |
| political_durability | associational_research | ergen2026industrial-f4 | ergen2026industrial: Politics and Governance (2026) | Installations ran two to three times above plan in 2008-2012, building an estimated EUR 100 billion in surcharge obligations; the resulting rate cuts added price pressure and import penetration while eroding the sector's legitimacy. |
| program_implementation | associational_research | bohringer2017impact-f1 | bohringer2017impact: Energy Economics 67, 545-553 (2017) | Across all seven technologies, installed capacity and overall EEG cost are positively and significantly associated with German renewable patent filings; onshore and offshore wind and hydro capacity drive this in the long panel. |
| program_implementation | associational_research | bohringer2017impact-f2 | bohringer2017impact: Energy Economics 67, 545-553 (2017) | The switch from SEG to EEG has no significant association with patenting, and the subsidy component (the cost differential paid above market value) is insignificant; the positive overall-cost result appears to come from the market-value component. |
| program_implementation | descriptive_audit | brh-2024-energy-transition-f2 | Special report: Implementation of the energy transition for electricity supply (German) | Federal Court of Audit, special report on the energy transition (2024): the auditors report that in 2023 the Federal Network Agency awarded 6.38 of the 12.84 gigawatts of onshore wind power set by law. |
| program_implementation | associational_research | ergen2026industrial-f1 | ergen2026industrial: Politics and Governance (2026) | After the EEG and KfW grants, solar manufacturing clusters emerged in eastern Germany, with an estimated EUR 6.7 billion invested in production sites in 2000-2006 and about 46,600 photovoltaics jobs by 2009; legacy equipment and materials suppliers reoriented toward solar. |
| program_implementation | associational_research | ergen2026industrial-f2 | ergen2026industrial: Politics and Governance (2026) | From 2010 German PV makers failed in successive waves (thin-film first, then major crystalline firms such as Q-Cells and Conergy); by 2012 running cell capacity was an estimated 1.5 GWp, roughly one significant Chinese producer. |
| program_implementation | associational_research | felbermayr2013export-f1 | felbermayr2013export: The World Economy 36(8): 967-999 (2013) | The abstract reports a robust positive association between guarantee cover and German sectoral exports after country-year, sector-year and country-sector fixed effects. |
| program_implementation | associational_research | fleck2023achieving-f1 | fleck2023achieving: Energy Policy 173: 113357 (2023) | [cross-country finding] Only six of the countries studied stated coherent objective sets; the rest combine at least one conflicting pair, such as support cost efficiency with actor diversity or security of supply, which cannot all be maximised by one auction design. |
| program_implementation | associational_research | frondel2010economic-f4 | frondel2010economic: Energy Policy 38(8): 4048-4056 (2010) | Gross renewable-sector jobs rose, but the authors' review concludes net employment effects are likely zero or negative in the long run; German PV demand leaked heavily to imports, with domestic module output covering about a third of 2005 installations and imports about half of demand in 2006-2007. |
| program_implementation | causal_research | gerarden2023demanding-f1 | gerarden2023demanding: Management Science 69(12): 7799-7820 (2023) | [cross-country finding] Holding production costs fixed, subsidies raised global solar panel adoption by about 49 percent over 2010-2015; German subsidies account for over a third of the increase. |
| program_implementation | causal_research | gerarden2023demanding-f2 | gerarden2023demanding: Management Science 69(12): 7799-7820 (2023) | Removing German subsidies lowers firm profits and investment in technical efficiency, raising production costs over time; 32 percent of adoption due to efficiency improvements would not have occurred without them. |
| program_implementation | associational_research | heiland2021export-f1 | heiland2021export: International Economics and Economic Policy 18(1): 25-72 (2021) | A Hermes guarantee is associated with a small rise (about 1.2 percentage points) in the probability that a firm reports above-normal foreign orders. That is much smaller once firm heterogeneity is controlled, and marginally insignificant in a linear fixed-effects model. |
| program_implementation | associational_research | heiland2021export-f2 | heiland2021export: International Economics and Economic Policy 18(1): 25-72 (2021) | The guarantee effect is larger for smaller firms and firms with low cash flow, working capital or tangible assets, and when interbank refinancing rates are high. This is consistent with a financing-constraint channel. |
| program_implementation | associational_research | hitaj2019impact-f1 | hitaj2019impact: Resource and Energy Economics 57, 18-35 (2019) | A one euro-cent/kWh higher initial tariff is associated with about 1.98 MW more wind capacity added per county per year over 1996-2010 (2.25 MW in 2000-2010), which the authors scale to about 796 MW per year nationally. |
| program_implementation | associational_research | hitaj2019impact-f3 | hitaj2019impact: Resource and Energy Economics 57, 18-35 (2019) | Grid density predicts wind additions only before 2000; after the EEG moved upgrade costs to grid operators it no longer does. The authors suggest the missing location signal may have led to siting that uses existing transmission poorly and required new transmission corridors. |
| program_implementation | associational_research | jansen2020offshore-f3 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | [cross-country finding] After harmonisation, expected lifetime revenues are similar across countries with very different auction designs, with no outliers attributable to design; the authors infer design is not particularly influential on the outcome. |
| program_implementation | associational_research | jansen2020offshore-f4 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | Some German zero bids leave more than five years between award and operation, giving developers time for costs to fall, and bids can act as options to build; the authors judge option bidding unlikely because some of the cheapest projects took FID quickly, but realisation is not measured. |
| public_finance_performance | causal_research | abrell2019carbon-f1 | abrell2019carbon: Journal of Public Economics (2019) | Solar feed-in support cost several hundred to over a thousand euros per tonne of CO2 abated in Germany and even more in Spain, many times any conventional social-cost-of-carbon estimate. |
| public_finance_performance | causal_research | abrell2019carbon-f2 | abrell2019carbon: Journal of Public Economics (2019) | Wind support abated CO2 at roughly one-fifth of the solar cost in Germany, still large in absolute terms, and at slightly negative net cost in Spain, where wind's market revenue exceeded its tariff over the period. |
| public_finance_performance | causal_research | abrell2019carbon-f3 | abrell2019carbon: Journal of Public Economics (2019) | Conventional producers lose rents under both wind and solar support, but consumers bear three to five times the producers' cost when solar is supported, while they gain under wind support because lower wholesale prices outweigh the surcharge. |
| public_finance_performance | associational_research | egli2018dynamic-f1 | egli2018dynamic: Nature Energy 3(12): 1084-1092 (2018) | After-tax cost of capital fell by 69% for PV and 58% for onshore wind between 2000-2005 and 2017, to about 1.6-1.9%, with debt cost falling more than equity, longer loan tenors and leverage above 80%. |
| public_finance_performance | modelled_result | frondel2010economic-f1 | frondel2010economic: Energy Policy 38(8): 4048-4056 (2010) | Real net cost committed for PV modules installed 2000-2008 is about EUR 35 bn (2007 prices), with a further EUR 18.3 bn for 2009-2010 installations; wind commitments are far smaller (about EUR 11-20 bn) despite wind producing nearly nine times the electricity. |
| public_finance_performance | associational_research | heiland2021export-f4 | heiland2021export: International Economics and Economic Policy 18(1): 25-72 (2021) | Over about 60 years the German scheme's premia and recoveries have exceeded its claims, so it has not been a net fiscal cost on the authors' account. |
| public_finance_performance | modelled_result | jansen2020offshore-f2 | jansen2020offshore: Nature Energy 5(8): 614-622 (2020) | [cross-country finding] Implied effective subsidy per MWh has been falling about 10 EUR/MWh per year over the last five years of auctions; the cheapest projects are subsidy-free if real wholesale prices grow above about 0.28% a year, and the 2019 UK round may be negative-subsidy. |

## Coverage bases and data limitations
- Programs by basis: 5 formal eligibility or explicit targeting, 2 observed use, 2 indirect enabling or potential applicability (independently sourced). For comparison, 6 programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).
- Broad eligibility is not evidence of active sectoral support; observed use is limited to awards in the NEIS German subsidy ledger that the Atlas links to a program (grants, loans, guarantees, equity) and to awards the research batches documented.
- Länder programs are recorded at a general level only.
- Verification: 1 AI-extracted, 7 source-checked, 0 researcher-verified.

