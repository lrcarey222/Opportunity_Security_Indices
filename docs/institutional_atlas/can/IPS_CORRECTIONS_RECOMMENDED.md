# Recommended corrections to the Canadian IPS records (partly applied)

Differences found while building the Atlas between the Canadian Industrial Policy Strength (IPS) records and the sources read. These
are leads found by AI agents and not verified by a researcher.

The points were checked against sources by AI agents, and many of the Canadian records were corrected on 28 December 2026
(`docs/industrial_policy_strength_can_corrections.md`, which also lists the points kept as they were and the questions left
for the NEIS team). The tables below show the state before that. The scoring method is unchanged.

## Record-level points

Some rows are questions, additions or analyst readings, not proven errors; the text says which.

| IPS record | Field | Recorded | Found | Source |
|---|---|---|---|---|
| CAN-CLEAN-TECH-ITC | duration_years | 9 | Property acquired from 28 March 2023 to the end of 2034; 15% rate in 2034 only | Income Tax Act, section 127.45 |
| CAN-CLEAN-TECH-ITC | mappings | No electric vehicle row | Non-road zero-emission vehicles and their chargers also qualify | Income Tax Act, section 127.45 |
| CAN-CLEAN-ELECTRICITY-ITC | mappings | Grid, nuclear, wind, batteries | Solar, geothermal and gas power with carbon capture also qualify | Income Tax Act, section 127.491 |
| CAN-CLEAN-H2-ITC | mappings | Green Hydrogen, Assembly, indirect | The credit pays for hydrogen projects and does not name electrolyser makers | Income Tax Act, section 127.48 |
| CAN-CLEAN-H2-ITC | scope | Not mentioned | Covers hydrogen from gas with carbon capture and, since 16 December 2026, methane pyrolysis | Income Tax Act, section 127.48; Bill C-31 |
| CAN-CCA-CLEAN-ENERGY | policy_name | Classes 43.1 and 43.2 | Class 43.2 covers only property acquired before 2025; a faster first-year write-off is back for property acquired after 2024 | Income Tax Regulations, Schedule II and section 1104 |
| CAN-CIB | mappings | Electric Vehicles Refining and Wind Refining | The rare earth loan of C$55 million pays for early works at the Strange Lake mine, not for refining | Canada Infrastructure Bank, Strange Lake project page |
| CAN-CIB | mappings | No solar, wind deployment or nuclear row | Loans for Wicehtowak Solar, Mersey River Wind and Darlington | Canada Infrastructure Bank project pages |
| CAN-CANADA-GROWTH-FUND | policy_name | Names Foran and dcbel | Neither name is in the current list of investments; Sayona now appears as Elevra | Canada Growth Fund, investment portfolio |
| CAN-CANADA-GROWTH-FUND | mappings | No nuclear row | Investment of up to C$2 billion in Darlington, closed 23 October 2025 | Canada Growth Fund; Budget 2026, page 142 |
| CAN-PIPELINE-SUPPORT | policy_name | Guarantees of the Trans Mountain expansion | The guarantee is no longer used; all debt is owed to the Canada Account after new borrowing approved on 13 December 2024 | Canada Development Investment Corporation, second quarter 2026 report |
| CAN-PIPELINE-SUPPORT | mappings | Oil and Gas, Assembly | Analyst reading, not a factual error: pipelines in use fit Deployment | Canada Development Investment Corporation, second quarter 2026 report |
| CAN-EDC-OIL-GAS | policy_name | Names five borrowers | Not confirmed in the reports read; sector support was C$9.3 billion in 2025 and includes insurance | Export Development Canada, 2025 climate disclosure, page 19 |
| CAN-NUCLEAR-EXPORT-FINANCE | announcement_date | 2023-12-01 | 2023-09-19 | Natural Resources Canada news release |
| CAN-NUCLEAR-EXPORT-FINANCE | status | in_force | Finance is on offer; no signed loan was found | Budget 2026, page 142 |
| CAN-BUILDING-CANADA-ACT | policy_name | Two first listings | A third listing, the Mackenzie Valley Highway, followed on 25 November 2026 | Building Canada Act, Schedule 1 |
| CAN-BUILDING-CANADA-ACT | evidence | Act of June 2025 only | The Building Canada Strong Act was passed on 16 December 2026. Its changes to this Act start on dates that the cabinet sets, and no such date was found | Bill C-39, royal assent text |
| CAN-INDIGENOUS-LOAN-GUARANTEES | mappings | Wind and Oil rows | None of the five closed guarantees is for wind or oil; one is for nuclear and one for forestry | Budget 2026, page 59; Finance Canada releases |
| CAN-SMR-SUPPORT | mappings | Nuclear, Assembly, direct | Awards read are for research, standards, supplier readiness and waste | Natural Resources Canada, 5 March 2025 |
| CAN-DARLINGTON-SMR | policy_name | Bank loan, Ontario and federal support | Also up to C$2 billion from the Canada Growth Fund and a loan guarantee of about C$715 million shared with Ontario | Budget 2026, page 142 |
| CAN-METHANE | policy_name | 75% cut by 2030 | This figure was not found in the regulations or the release read; stronger rules made in December 2025 phase in from 2028 | Methane regulations; Environment and Climate Change Canada release |
| CAN-METHANE | mappings | Gas, Recovery, direct; Oil, Extraction, indirect | Upstream oil and gas production, covered directly | Methane regulations, application |
| CAN-CARBON-PRICING | policy_name | Consumer charge removed April 2025 | The charge was set to zero on 1 April 2025 and its provisions were repealed on 12 March 2026 | Greenhouse Gas Pollution Pricing Act |
| CAN-CARBON-PRICING | evidence | No new price path | New path agreed on 15 May 2026, from C$95 in 2026 to C$140 in 2040; Saskatchewan paused its system from 1 April 2025 | Canada-Alberta implementation agreement; list of pricing systems |
| CAN-COAL-PHASEOUT | source_ids | SOR/2018-263 | This is an amending regulation; the main regulation is SOR/2012-167 and the electricity rules are SOR/2024-263 | Coal power regulations; Clean Electricity Regulations |
| CAN-COAL-PHASEOUT | evidence | No mention of a hold | Canada agreed on 15 May 2026 to hold the Clean Electricity Regulations in abeyance during a court case; Saskatchewan has its own coal terms to the end of 2026 | Canada-Alberta implementation agreement; Saskatchewan agreement |
| CAN-SUSTAINABLE-JOBS | source_ids | Sustainable Jobs Act | The training fund was planned before the Act came into force on 20 June 2024; the Act does not create the fund | Canadian Sustainable Jobs Act; fund overview |
| CAN-SUSTAINABLE-JOBS | mappings | Batteries, Assembly, indirect | The fund names electric vehicle maintenance and charging, not battery making | Fund overview |
| CAN-SREPS | financial_value_usd | 1.23 billion US dollars | The program is stated at C$4.5 billion; the recorded figure may be awards only | Natural Resources Canada, June 2026 |
| CAN-ADCVD-CABLES | Name and status | Provisional duties (2026) | Final. The border agency decided on 2026-10-27 and the tribunal made its finding on 2026-11-26. | Unarmoured Building Cables: Measures in force |
| CAN-ADCVD-CABLES | Mapping | Electric Grid, Assembly | Not supported. The goods are wiring cables for buildings. No finished grid equipment is covered. | Unarmoured Building Cables: Measures in force |
| CAN-ADCVD-SILICON-METAL | Mapping | Solar, Refining, direct | The goods are 89% to under 99.99% silicon, below solar grade, and are used for aluminium alloys and silicones. At most an indirect raw material link. | Silicon metal: Measures in force |
| CAN-ADCVD-TRANSFORMERS | Name | Korea; Chinese Taipei and others | Only South Korea (large units, 2012; small units, 2021) and Chinese Taipei (small units, 2021). No other country. | Large power transformers: Measures in force; Small power transformers: Measures in force |
| CAN-ADCVD-OCTG-PIPE | Coverage | No country or date detail | Two findings of 2026 are missing: Mexico, Philippines, Turkiye, South Korea and United States (2026-04-21), and Austria (2026-09-01). | Oil country tubular goods 5: Measures in force; Oil and gas well casing 6: Measures in force |
| CAN-ADCVD-OCTG-PIPE | Mapping | Oil and Gas, Assembly | Pipe is a component. No finished equipment is covered. | Measures in force |
| CAN-CTM-ITC | Mapping | Electric Grid, Extraction | Too broad. Copper is a listed mineral, but transformers and cables are not listed products. | Income Tax Act; Income Tax Regulations (C.R.C., c. 945) |
| CAN-CTM-ITC | Mapping | No geothermal, hydrogen, nuclear fuel or recycling cell | All four are in the law or regulations. | Income Tax Act; Income Tax Regulations (C.R.C., c. 945) |
| CAN-CTM-ITC | Conditions | Not recorded | Battery cell and module equipment is excluded where output has a federal contribution agreement. Five minerals were added in March 2026. | Income Tax Regulations (C.R.C., c. 945); Bill C-15 (45th Parliament, 1st session), as passed |
| CAN-CMETC | End date | Not recorded | Agreements up to 2027-03-31. The extension to 2032 is in Bill C-43 and is not law. | Income Tax Act; Bill C-43 (45th Parliament, 1st session), first reading |
| CAN-CMETC | Mapping | No Solar cell | Tellurium, indium, gallium and germanium are on the list. | Income Tax Act |
| CAN-BATTERY-PRODUCTION-SUBSIDIES | Mapping | Batteries, Assembly and Components | Analyst reading, not a factual error: the plants make cells and modules, so Components is the closer fit. | Costing Support for EV Battery Manufacturing |
| CAN-SIF-EV-SUPPLY-CHAIN | Name | Strategic Innovation Fund | Renamed Strategic Response Fund in September 2025. | Prime Minister Carney launches new measures to protect, build, and transform Canadian strategic industries |
| CAN-SIF-EV-SUPPLY-CHAIN | Named firms | Mangrove and Magna | Neither is in the project list of the fund. Mangrove has conditional approval for up to C$21.9 million from a Natural Resources Canada program. | Projects - Strategic Response Fund; Government of Canada supports Mangrove Lithium’s next step in building a made-in-Canada battery supply chain |
| CAN-SIF-EV-SUPPLY-CHAIN | Mapping | Electric Vehicles, Refining and Wind, Refining | No award found that fits either cell. | Projects - Strategic Response Fund |
| CAN-CRITICAL-MINERALS-PROGRAMS | Name | Critical Minerals Infrastructure Fund | Taken over by the First and Last Mile Fund (Budget 2025, opened 2026-03-03). | Budget 2025: Chapter 1: Building a stronger Canadian economy; Government of Canada invests to unlock Canada’s critical minerals advantage |
| CAN-ZEV-MANDATES | Mapping | Electric Vehicles, Assembly | Too broad. The rule concerns sales, wherever the vehicle is made. | Passenger Automobile and Light Truck Greenhouse Gas Emission Regulations (SOR/2010-201) |
| CAN-ZEV-MANDATES | Status | 2026 target waived in 2025 | The exemption was announced on 2025-09-05. No legal text of it was found. The 2026 target is still in the regulations. | Prime Minister Carney launches new measures to protect, build, and transform Canadian strategic industries; Passenger Automobile and Light Truck Greenhouse Gas Emission Regulations (SOR/2010-201) |
| CAN-IZEV | Amount | CAD 2.3bn | A further C$223.6 million was added on 2026-12-04, and incentive amounts were kept for 2027. | Federal Government maintains Electric Vehicle Affordability Program incentive amounts in 2027 |
| CAN-ZETF | Instrument | Government procurement | Grants to transit bodies. The federal government does not buy the buses. | Zero Emission Transit Fund - Housing, Infrastructure and Communities Canada |
| CAN-ZETF | Owner | Infrastructure Canada | Housing, Infrastructure and Communities Canada, through the Canada Public Transit Fund. | Zero Emission Transit Fund - Housing, Infrastructure and Communities Canada |
| CAN-ZETF | Mapping | Electric Vehicles, Assembly | Not supported by the fund rules. The export finance link was not confirmed. | Zero Emission Transit Fund - Housing, Infrastructure and Communities Canada |
| CAN-CHINA-EV-SURTAX | Name | 49,000 vehicles a year | 49,000 is the first year only. The quota grows by 6.5% a year. | Canada Gazette, Part 2, Volume 160, Number 5: Order Amending the Import Control List (2026-1) |
| CAN-CHINA-EV-SURTAX | Mapping | Batteries, Assembly | Batteries imported on their own are not covered. | China Surtax Order (2024) (SOR/2024-187) |
| CAN-AUTO-REMISSION | Status | 2025 framework | A second remission order covers 2026-04-09 to 2027-04-08. | United States Surtax Remission Order (Motor Vehicles 2026) |
| CAN-AUTO-REMISSION | Mapping | Electric Vehicles, Assembly | Too broad. The order covers all vehicles and does not name electric ones. | United States Surtax Remission Order (Motor Vehicles 2026) |
| CAN-GRID-EQUIPMENT-SUPPORT | Coverage | Varennes only | A second award of C$30 million went to a pressboard factory in London, Ontario (2026-10-16). | The Government of Canada announces significant investment to strengthen Canada’s electricity and forest products supply chains |
| CAN-ALUMINIUM-SUPPORT | Coverage | Rio Tinto | Alouette and Alcoa also have awards. Three new awards were made in 2026. | Projects - Strategic Response Fund; Government of Canada invests over $190 million to advance Canada’s critical minerals sector and strengthen aluminum processing |
| CAN-PROVINCIAL-RPS | Provinces covered | Nova Scotia, New Brunswick and Prince Edward Island | The renewable share rule of Prince Edward Island was repealed in 2015. Only Nova Scotia and New Brunswick have one. | Renewable Energy Act, Prince Edward Island, ss 3-5 |
| CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND | Owner | Ontario Ministry of Mines | Delivered by Invest Ontario under the economy ministry | Ontario release of 12 December 2025 |
| CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND | Mapping | Battery refining (direct), electric vehicle refining (indirect) | Open to all critical minerals. The first award found is for copper and palladium. | Ontario release of 18 September 2026 |
| CAN-LNG-SUPPORT | Instrument | Investment tax credit | The Cedar LNG support is a contribution of CAD 200 million. Only the 2018 framework is tax relief. | British Columbia release of 29 July 2025 |
| CAN-ONTARIO-BILL5 | Name and mapping | Special economic zones for the Ring of Fire; battery, electric vehicle and grid minerals | No named zone was found. The first proposal, of December 2026, is for a highway. The law names no technology. | S.O. 2025, c. 4, Sched. 9; Ontario release of 2 December 2026 |
| CAN-CLEANBC-INDUSTRY-FUND | Name and scope | CleanBC Industry Fund for gas producers and processors, paid from carbon tax | Now called Clean Industry Fund. Open to all sites under the output-based pricing system. | Clean Industry Fund page; British Columbia release of 21 September 2026 |
| CAN-PROVINCIAL-H2 | Mapping | Green hydrogen deployment (direct) for Ontario and Alberta | The Alberta project makes hydrogen from natural gas with carbon capture. Only the Ontario fund fits green hydrogen. | Alberta Energy and Minerals Annual Report 2025-2026, p. 41 |
| CAN-QUEBEC-BATTERY-MINERALS | Mapping | Electric vehicle extraction (direct) | Mines supply battery minerals. The support also covers copper foil and recycling, which are not mapped. | Auditor General of Québec, June 2026, chapter 2, pp. 36-38 |
| CAN-BC-MAJOR-PROJECTS | Form | Executive action | The office is an office of the ministry. The faster permits rest on a law of May 2025, [SBC 2025] c. 12. | Renewable Energy Projects (Streamlined Permitting) Act, s 2 |
| CAN-ALBERTA-TIER | Scope | Grants to oil sands and upstream projects | The fund serves all sectors. It also pays for deficit reduction. The price was frozen at CAD 95 for 2025 and 2026. | Alberta Environment and Protected Areas Annual Report 2025-2026, pp. 51-53 |

## Mapped cells

Verdicts: unsupported = no independent evidence found for the mapped cell; reclassified = supported on a different basis or stage;
too broad = the mapping covers more than the evidence supports; outdated = true earlier but overtaken; not reviewed = no
document on the cell was found. 91 of 136 mappings were confirmed before the corrections.

| IPS record | Cell | IPS reach | Verdict | Reason |
|---|---|---|---|---|
| CAN-ADCVD-CABLES | Electric Grid / Assembly | direct | unsupported | No finished grid equipment is covered. |
| CAN-ADCVD-OCTG-PIPE | Oil / Assembly | direct | reclassified | Pipe is a component. No finished oil or gas equipment is covered. |
| CAN-ADCVD-OCTG-PIPE | Gas / Assembly | direct | reclassified | Pipe is a component. No finished oil or gas equipment is covered. |
| CAN-ADCVD-SILICON-METAL | Solar / Refining | direct | reclassified | The goods are below solar grade and feed aluminium and silicones. They are at most a raw material for polysilicon. |
| CAN-AUTO-REMISSION | Electric Vehicles / Assembly | direct | too broad | The order covers all vehicles made in Canada and does not name electric ones. |
| CAN-BATTERY-PRODUCTION-SUBSIDIES | Batteries / Assembly | direct | reclassified | The plants make cells and modules, which count as components. |
| CAN-BUILDING-CANADA-ACT | Electric Vehicles / Extraction | direct | reclassified | The same mines are recorded under batteries. |
| CAN-BUILDING-CANADA-ACT | Oil / Assembly | direct | reclassified | The listed pipeline is recorded under deployment. |
| CAN-CANADA-GROWTH-FUND | Electric Vehicles / Extraction | direct | reclassified | The same mining investments are recorded under critical minerals. |
| CAN-CANADA-GROWTH-FUND | Electric Grid / Extraction | direct | reclassified | Copper and other mining investments are recorded under critical minerals. |
| CAN-CARBON-PRICING | Green Hydrogen / Deployment | indirect | reclassified | The price covers large industry in general. Nothing read names hydrogen as a target. |
| CAN-CHINA-EV-SURTAX | Batteries / Assembly | indirect | unsupported | The orders do not cover batteries that are imported on their own. |
| CAN-CIB | Electric Vehicles / Refining | direct | reclassified | The rare earth loan of C$55 million pays for early works at the Strange Lake mine. It does not pay for refining. |
| CAN-CIB | Wind / Refining | direct | reclassified | The rare earth loan of C$55 million pays for early works at the Strange Lake mine. It does not pay for refining. |
| CAN-CLEAN-H2-ITC | Green Hydrogen / Assembly | indirect | unsupported | The credit pays for hydrogen projects. It does not name makers of electrolysers. |
| CAN-CLEANBC-INDUSTRY-FUND | Gas / Extraction | direct | too broad | Gas producers can apply as regulated sites, as can all other large industry. The fund does not aim at gas extraction. |
| CAN-CTM-ITC | Electric Grid / Extraction | direct | too broad | Copper is a listed mineral, but the law does not name the grid. Transformers and cables are not listed products. |
| CAN-DARLINGTON-SMR | Nuclear / Assembly | direct | unsupported | No support for a reactor assembly plant was found. |
| CAN-EDC-OIL-GAS | Oil / Extraction | direct | reclassified | Support for the sector is documented, but the source does not split it by stage. The named borrowers were not checked. |
| CAN-EDC-OIL-GAS | Gas / Extraction | direct | reclassified | Support for the sector is documented, but the source does not split it by stage. The named borrowers were not checked. |
| CAN-INDIGENOUS-LOAN-GUARANTEES | Gas / Assembly | direct | reclassified | Gas pipelines in use are recorded under deployment. |
| CAN-INDIGENOUS-LOAN-GUARANTEES | Oil / Assembly | direct | unsupported | None of the five closed guarantees is for oil. |
| CAN-INDIGENOUS-LOAN-GUARANTEES | Wind / Deployment | direct | reclassified | A wind project could apply, but no award was found. |
| CAN-METHANE | Gas / Recovery | direct | reclassified | The rules cover upstream production, recorded under extraction. |
| CAN-NRCAN-RDD | Electric Grid / Deployment | indirect | not reviewed | No grid award was checked for this record. |
| CAN-NUCLEAR-EXPORT-FINANCE | Nuclear / Assembly | direct | reclassified | The offer names Canadian suppliers to new reactors. No loan is documented and the stage is not stated. |
| CAN-NUCLEAR-EXPORT-FINANCE | Nuclear / Components | direct | reclassified | The offer names Canadian suppliers to new reactors. No loan is documented and the stage is not stated. |
| CAN-ONTARIO-BILL5 | Batteries / Extraction | direct | too broad | The law covers all minerals and any strategic activity. No zone for battery minerals was found. |
| CAN-ONTARIO-BILL5 | Electric Vehicles / Extraction | direct | unsupported | No link to electric vehicles was found in the law. |
| CAN-ONTARIO-BILL5 | Electric Grid / Extraction | direct | unsupported | No link to grid minerals was found in the law. |
| CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND | Batteries / Refining | direct | too broad | Battery minerals can qualify, as can all other critical minerals. The first award is for copper and palladium. |
| CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND | Electric Vehicles / Refining | indirect | too broad | No award tied to electric vehicles was found. |
| CAN-PIPELINE-SUPPORT | Oil / Assembly | direct | reclassified | A pipeline in use is recorded under deployment. |
| CAN-PIPELINE-SUPPORT | Oil / Extraction | direct | reclassified | The pipeline moves oil. It does not pay for extraction. |
| CAN-PIPELINE-SUPPORT | Gas / Assembly | direct | reclassified | The federal guarantee for First Nations buying into Coastal GasLink is recorded under the Indigenous Loan Guarantee Program. |
| CAN-PIPELINE-SUPPORT | Gas / Extraction | indirect | unsupported | No gas extraction support was found in the sources read. |
| CAN-PROVINCIAL-H2 | Green Hydrogen / Deployment | direct | too broad | Fits the Ontario fund. The Alberta project makes hydrogen from natural gas and does not belong under green hydrogen. |
| CAN-QUEBEC-BATTERY-MINERALS | Electric Vehicles / Extraction | direct | reclassified | The mines supply battery minerals. The link to electric vehicles is indirect. |
| CAN-SIF-EV-SUPPLY-CHAIN | Electric Vehicles / Refining | direct | unsupported | No vehicle-specific refining award was found. Rio Tinto Fer et Titane is a critical minerals award. |
| CAN-SIF-EV-SUPPLY-CHAIN | Wind / Refining | direct | unsupported | No award for wind materials was found in the project list. |
| CAN-SMR-SUPPORT | Nuclear / Assembly | direct | unsupported | The awards read are for research, standards, supplier readiness and waste. |
| CAN-SUSTAINABLE-JOBS | Batteries / Assembly | indirect | unsupported | The fund names electric vehicle maintenance and charging, not battery making. |
| CAN-ZETF | Electric Vehicles / Assembly | direct | unsupported | The fund pays transit bodies and not bus makers. The export finance link was not confirmed. |
| CAN-ZEV-MANDATES | Electric Vehicles / Assembly | indirect | too broad | The standard concerns sales and does not depend on where a vehicle is made. |
| CAN-ZEVIP | Green Hydrogen / Deployment | indirect | not reviewed | No hydrogen award was looked for in the project lists. |
