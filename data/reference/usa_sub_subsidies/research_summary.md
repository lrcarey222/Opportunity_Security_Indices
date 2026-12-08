# US state and local energy / critical-minerals support, 2018-2025 - summary

File: `usa_sub_awards.csv` - 115 rows. Counted = status awarded/binding/conditional with award_date 2018-01-01..2025-12-31, face value (max_amount), USD.

## Rows by status (all rows, face value)

| status | rows | face value |
|---|---:|---:|
| awarded | 57 | $14,365.9m |
| binding | 47 | $19,400.2m |
| cancelled | 5 | $1,292.2m |
| conditional | 1 | $225.0m |
| consumer_levy | 5 | $1,000.0m |

## Counted totals by block

| block | rows | face value |
|---|---:|---:|
| 1_megadeals | 47 | $15,348.1m |
| 2_tax_expenditures | 43 | $11,547.0m |
| 3_local_abatements | 2 | $4,317.1m |
| 4_demand_side | 12 | $2,738.9m |
| 5_green_banks_loans | 1 | $40.0m |
| **total** | **105** | **$33,991.1m** |

Of which fossil producer support (oil/gas severance and production incentives): 29 rows, $10,453.4m. Loans counted at face value: $255.0m (grant-equivalent is lower - see usa_sub_ratios.md).

Rows flagged 'verify' in notes: 81 of 115. The Texas Ch. 313 wind row ($1,908.9m) includes agreements executed before 2018 (vintage not split); without it the counted total is $32,082.2m.

## Counted totals by state

| state | rows | face value |
|---|---:|---:|
| TX | 20 | $11,201.0m |
| GA | 6 | $4,574.0m |
| CA | 15 | $3,141.0m |
| MI | 7 | $2,681.1m |
| AK | 4 | $2,037.0m |
| SC | 6 | $1,726.0m |
| NC | 5 | $1,558.4m |
| LA | 9 | $1,416.9m |
| IL | 2 | $1,363.0m |
| KS | 2 | $1,046.2m |
| TN | 3 | $924.0m |
| NV | 2 | $435.9m |
| NY | 7 | $427.9m |
| OH | 4 | $407.1m |
| ND | 2 | $400.0m |
| IN | 2 | $236.0m |
| KY | 2 | $125.8m |
| WA | 2 | $82.9m |
| AZ | 1 | $72.0m |
| AL | 1 | $50.0m |
| VA | 1 | $40.0m |
| CO | 1 | $40.0m |
| PA | 1 | $5.0m |

## Counted totals by instrument

| instrument | rows | face value |
|---|---:|---:|
| tax_credit | 59 | $18,054.6m |
| other | 18 | $8,933.1m |
| grant | 25 | $6,748.4m |
| loan | 3 | $255.0m |

## Counting rules applied

- **Megadeals** are counted once, at the package value the state (or the standard press tally of the state offer) gave when the deal became binding, dated at the binding approval/agreement date (or announcement where no later date was found - flagged "verify"). Where a state published components, packages are split into component rows (grant / tax credit / loan / infrastructure) that sum to the headline; otherwise one row with instrument `other` and the components in notes. Paid/realised amounts and clawbacks are in `disbursed_amount` and notes.
- **Statutory performance credits** inside packages (Georgia job tax credits, Ohio JCTC, Kansas APEX, Illinois REV, NC JDIG) are counted at the state's maximum estimate - they are earned only if jobs/investment materialise, so the counted figure is an upper bound.
- **Multi-year abatements** (Renaissance Zones, PILOT/FILOT, Nevada abatements, Texas Ch. 313) are counted at the lifetime estimate at approval (undiscounted, as the states report them); see usa_sub_ratios.md for discounting guidance.
- **Plant-specific infrastructure** (roads, interchanges, rail spurs, site prep, water/sewer, dedicated training centres) is counted as support to the plant.
- **Tax expenditures** (block 2) are dated at the end of the state fiscal year (TX 31 Aug; AK, LA, ND, CA, WA 30 Jun) at the state's own revenue-forgone estimate. Projected years are labelled "(projected)" in the project field.
- **Status** `cancelled` = withdrawn, terminated, clawed back or being repaid (Gotion MI, BlueOval SK KY loan and KBI credits, AESC SC add-on, Natron NC). Not counted. `consumer_levy` = ratepayer-funded (CT Green Bank surcharge, NY Green Bank, NJ Charge Up, CA Clean Fuel Reward, NY Drive Clean pending verification). Not counted.
- One deal per row-set; no double counting between blocks: Texas Ch. 313 renewable categories are in block 3, and the Tesla Austin Ch. 313 sits in block 1 (manufacturing category, which block 3 does not include).

## Federal pass-through EXCLUDED

Not recorded at all (they belong to the federal tracker): NEVI formula funds; State Energy Program; Weatherization Assistance; IRA HOMES/HEAR rebates (incl. state Solar for All and GGRF sub-awards); BIL grid-resilience formula grants (40101(d)) and other DOE/DOT formula funds administered by states; DOE Loan Programs Office loans and conditional commitments (BlueOval SK $9.63bn, StarPlus, Rivian $6.6bn, Redwood $2bn, Ultium $2.5bn); DOE MESC/battery grants (Ascend Elements, Albemarle, Piedmont); federal 45X/48C/30D/48E credits; federal share of hydrogen hubs (H2Hubs). State matching funds would be in scope but none were found itemised (gap).

## Main gaps (not yet in the CSV)

- **Megadeals without a retrieved value**: GM-Samsung SDI New Carlisle IN (IEDC did not disclose); BMW Woodruff SC battery plant; AESC Bowling Green KY (part of a $350m 2021 KY appropriation shared with BlueOval SK); AESC Smyrna TN; Ultium Cells Spring Hill TN; Hyundai Mobis/supplier deals in GA; Siemens Energy Charlotte transformer JDIG; Hitachi Energy South Boston VA and Mississippi transformer plants; Prolec GE Goldsboro NC; wind tower/blade/monopile factories (EEW Paulsboro NJ, Arcosa, Marmen); state-funded offshore-wind ports (NJ Wind Port, VA Portsmouth Marine Terminal, MD, MA New Bedford/Salem); hydrogen hubs' state matching shares (none itemised in sources; ARCHES reported $11.4bn public+private match without a state split); Piedmont Lithium TN; Freyr GA (cancelled), KORE Power AZ (cancelled), Microvast TN; Louisiana ITEP abatements for LNG terminals and refineries; Pennsylvania Resource Manufacturing Tax Credit awards after 2023 (2023 award of $4.95m to Shell is in the CSV) and Shell's KOZ abatement.
- **Tax expenditures not retrieved**: Texas high-cost gas outturns for FY2023-FY2025 (CSV uses the Comptroller's Feb 2023 projections) and Texas oil exemptions FY2018-2022 (~$30m/yr per Earth Track); Alaska per-barrel credits FY2020-FY2025; Louisiana FY2018-FY2020; North Dakota FY2018-FY2023; Oklahoma gross production incentive rate (OTC Tax Expenditure Reports 2019-20/2021-22/2023-24); Colorado severance ad valorem credit and innovative motor vehicle credit (per-vehicle credit $2,500-$5,000 in TY2021-2024; totals not retrieved); Wyoming and West Virginia coal severance reductions; New Mexico; Pennsylvania; California CAEATFA sales-tax exclusion FY2018-19 and FY2019-20 (FY2020-21 to FY2024-25 are in the CSV; the exclusion also covers non-energy advanced manufacturing - energy share not split; CAEATFA pipeline PDFs returned 403); New York solar equipment credit tax year 2024; California active-solar property-tax new-construction exclusion and oil/gas percentage depletion/IDC conformity (~$7-9m/yr, small); Arizona, South Carolina, Hawaii solar credits; Georgia, Michigan, Ohio, Tennessee, Kentucky, Indiana, Nevada, Illinois energy lines beyond the megadeals; New Jersey ZEV sales-tax exemption.
- **Demand side**: CARB FY2020-21, FY2022-23, FY2024-25 plans not itemised; Massachusetts MOR-EV, Oregon Clean Vehicle Rebate, Colorado, Illinois, Texas TERP LDPLIP, Washington 2024 instant EV rebate (Climate Commitment Act funds) not valued.
- **Local abatements beyond Texas**: Georgia, South Carolina FILOT, Ohio, Indiana, Michigan PILOTs for wind/solar farms are not compiled statewide; no rows.

## 2026 items (listed separately, not counted)

- South Carolina: ~$150m Scout Motors infrastructure cost overruns reported Jan 2026; Governor's FY2027 budget asks +$50m "inflationary construction cost".
- Michigan: MSF revised Our Next Energy's $200m SOAR package to $150m (Sep 2026); Gotion refused to repay $23.67m (Feb 2026).
- Kentucky: Ford agreeing to assume repayment of the full $250m BlueOval SK forgivable loan (negotiation reported Feb 2026).
- New York: $228m awarded to five offshore-wind/working-waterfront port projects (Nov 2026) from the 2022 $500m offshore wind supply-chain initiative; NYSERDA $300m port-infrastructure solicitation announced 19 Dec 2025 (no awards in 2025).
- New York: +$30m Drive Clean Rebate allocation (Apr 2026).

## Sources (main)

Georgia DEcD Hyundai EDA executive summary (Sep 2023); AJC/AP/GPB on Hyundai, SK On-Hyundai and Rivian packages; Axios/Ford Authority/Tennessee press on the $884m BlueOval City package; Kentucky legislature committee documents and WDRB/Spectrum on BlueOval SK; NC Commerce/EDPNC/pv-magazine on VinFast and Toyota; The State/AOL on Scout; GJF Subsidy Tracker entries (SK Battery GA, AESC SC, Honda OH, LGES AZ); Bridge Michigan, Michigan Public, Michigan.gov on Ford Marshall, GM/Ultium, Gotion, ONE; NPR Illinois on Rivian and Gotion; IBJ on StarPlus; Kansas Commerce/KC Star on Panasonic; WOSU/JobsOhio on Honda-LGES; Business Journal Daily on Ultium Lordstown; Nevada GOED (Tesla, Redwood); Louisiana Economic Development (First Solar); NewsChannel5 (LG Chem TN); Texas Comptroller Ch. 313 summary 2025 and Tax Exemptions & Tax Incidence Jan 2025; Earth Track PRR table (TX high-cost gas); Alaska Legislative Finance 2021 Indirect Expenditure Report; Louisiana Tax Exemption Budget 2023-24; North Dakota Monitor (stripper wells); CARB funding plan releases FY2018-19, FY2019-20, FY2021-22, FY2023-24; JLARC 2024 alternative fuel vehicle review (WA); NGA green bank brief; CT 2014 Green Bank presentation. Full URLs are in each CSV row.
