# Research note: state allocation data for the political-profile layer (2026-12-20)

Lane: the inputs for "who gains / who pays / who is exposed" by US state. These are three state-level allocation keys plus EV assembly plant locations.

Tags:
- **[S]** sourced.
- **[D]** derived, with the arithmetic shown.
- **[J]** judgement.

No Rhodium TAF numbers are used. Builds on `ev_vehicles.md` and `ev_demand_basis.md`; their Verification sections were applied (Rivian GA 300k phase 1 / $4.5bn; VW ID.4 ended Apr 2026; Fairfax Bolt ending ~Jan 2027 is unconfirmed by GM).

Files written:
- `data/raw/political/ev_assembly_plants.csv`: 24 plants, 19 with counted output and 5 due by 2030 at 0.
- `data/raw/political/state_allocation.csv`: 50 states + DC. Each share column sums to 1.

Geocoding: plant city and state only. District assignment uses `config/portfolio/pilot_us/political/plant_sites.csv` / `districts.csv` (scripts/66).

## Headline shares (top 5)

| Rank | EV registrations (`ev_share`) | Storage MW (`storage_share`) | EV production (`ev_production_share`) |
|---|---|---|---|
| 1 | CA 31.3% | TX 36.5% | CA 42.0% (38-46%) |
| 2 | FL 7.2% | CA 23.7% | TX 19.8% (16-24%) |
| 3 | TX 6.3% | AZ 12.0% | GA 8.7% |
| 4 | NY 4.5% | NV 4.0% | MI 8.0% |
| 5 | WA 3.9% | CO 2.1% (NM 2.1%) | IL 5.4% |

TX, CA and AZ hold 72% of storage MW (operating plus planned to 2028).

## 1. EV assembly plants and `ev_production_share`

**Source.** There is no open plant-level US EV production series; Wards and S&P are paywalled. I therefore used a **sales-of-US-built-models proxy** [D]:
- Model-level US sales come from the Cox Automotive / Kelley Blue Book EV Sales Reports:
  - Q4 2025, full-year 2025: https://www.coxautoinc.com/wp-content/uploads/2026/01/Q4-2025-Kelley-Blue-Book-EV-Sales-Report.pdf (estimates as of 13 Jan 2026).
  - Q3 2026, YTD Jan-Sep 2026: https://www.coxautoinc.com/wp-content/uploads/2026/10/Q3-2026-Kelley-Blue-Book-EV-Sales-Report-updated-as-of-10-13-26.pdf.
- Each model is mapped to its US assembly plant. Models built in Mexico, Canada, Japan, Korea or Europe are excluded: Equinox EV, Blazer EV, Optiq, Mach-E, Prologue, Charger EV, Wagoneer S, bZ, Solterra, and others.
- `ev_output_units` = mean of 2025 sales and 2026 YTD × 4/3. The arithmetic for each plant is in the `output_basis` column.

**PHEVs.** Cox does not report PHEVs, so PHEV plants carry [J] volumes:
- Jeep Wrangler 4xe (Toledo OH) and Grand Cherokee 4xe (Detroit Mack, MI). Both were dropped for the 2026 US model year after the 2025 fire recall.
- BMW Spartanburg SC PHEVs.
- Mercedes Vance AL GLE PHEV.
- Ford Louisville KY Escape/Corsair PHEV.

**Plants due by 2030** are listed at 0 output: Scout SC, Rivian GA, Slate IN, Toyota KY, Ram Ramcharger MI. Ford Louisville's 2027 LFP pickup is also not counted.

**Chemistry.** Almost all current US EV output is NMC/NCA:
- **LFP today:** only GM Fairfax's Bolt (imported CATL cells) and some Tesla/Rivian standard-range trims [J].
- **LFP due:** Ford Louisville in 2027 (Marshall cells).

**Totals and cross-check** [D]:
- Counted output is **892,833 units a year**: about 795k BEV and 97.5k PHEV.
- Cross-check against the Comtrade-derived BEV production in `ev_demand_basis.md`:
  - 2025: about 0.94M.
  - 2026: about 0.80M (≈ 968k annualised sales − ~235k imports + ~70k exports).
  - Mean: about 0.87M. Adding ~75k of exports to my 795k BEV gives about 0.87M, so the proxy reconciles at national level.
- The proxy **excludes exports**. That understates export-heavy plants: Mercedes Vance, Lucid Casa Grande, Hyundai Metaplant to Canada, and BMW (whose PHEV estimate does include exports).

**Uncertainty.**
- **Main swing: the split of Model Y between Fremont and Austin.** Tesla does not publish it; I assume 55/45 [J].
  - At 45/55: CA 38.0%, TX 23.8%.
  - At 65/35: CA 46.0%, TX 15.9%.
- **Other swings** are a few points each:
  - PHEV volumes [J, ±30%].
  - Kia EV6 sourcing (West Point vs Korea).
  - Lucid production vs sales (~18k vs ~12k).
  - Mercedes exports.
- **2025 vs 2026 weighting.** On a 2026-only basis, MI, TN and OH fall: Lightning, ID.4 and the Jeep 4xe models ended. GA, IL and KS rise.
- For an **exposure** view (a China cutoff in 2027+), a forward-run-rate basis would drop the ended lines: Rouge BEV, Chattanooga, Toledo/Mack PHEV, Louisville PHEV, and Fairfax after Jan 2027. That basis uses 2026-annualised output only, drops the ended lines and keeps the [J] PHEV volumes for BMW and Mercedes. On that basis the shares are CA 45.1%, TX 22.8%, GA 9.9%, IL 7.2%, SC 5.1%, MI 3.5%, TN 3.1% [D]. It is not written to the CSV; the CSV is the 2025-26 central.

## 2. Who buys EVs: `ev_registrations`, `ev_share`

- **Source** [S]: US DOE Alternative Fuels Data Center, "Vehicle Registration Counts by State", 2025 table ("2025 Light-Duty Vehicle Registration Counts by State and Fuel Type"). https://afdc.energy.gov/vehicle-registration (scraped from the HTML table on 2026-12-20).
- **Underlying data:** Experian Information Solutions, from VIN decoding, rounded to the nearest 100. This is the light-duty **stock** registered through 2025.
- **Measure:** `ev_registrations` = Electric (EV) + Plug-In Hybrid (PHEV) columns.
- **US totals:** 5,689,100 BEV + 1,765,700 PHEV = **7,454,800**. The 51 state rows sum exactly to the US row.
- **Licence:** AFDC content is published by DOE (NREL) and is public domain as a US Government work. The counts are Experian-derived and AFDC publishes them openly, with the credit "data from Experian Information Solutions". Keep that attribution. No restriction on use is stated.
- **Caveat:** this is stock, not new sales. It overweights early-adopter states (CA, WA) relative to 2025-26 flow. Florida and Texas rank 2-3 on stock.

## 3. Who buys storage: `storage_mw`, `storage_mwh`, `storage_share`

**Source** [S]: EIA Form EIA-860M, "Preliminary Monthly Electric Generator Inventory", October 2026 vintage (`october_generator2026.xlsx`), sheets Operating and Planned, Technology = "Batteries". This covers utility-scale generators of 1 MW and above.
- eia.gov returned HTTP 403 (Akamai) to automated download.
- The file was therefore taken from the Internet Archive copy of the official URL: https://web.archive.org/web/20261125144228/https://www.eia.gov/electricity/data/eia860m/xls/october_generator2026.xlsx (Wayback digest 3QFMMGI4OKF2UFZR2PP4VZBMZLT6WQVV, 14.0 MB).
- Landing page: https://www.eia.gov/electricity/data/eia860m/.
- **Licence:** US public domain (EIA).

**Method** [D]:
- `storage_mw` = operating nameplate MW plus planned MW with planned operation year ≤ 2028, all planned statuses (P, L, T, U, V, TS, OT).
- **Operating:** 56,734 MW, of which 19,805 TX, 16,508 CA and 6,888 AZ.
- **Planned to 2028:** 51,665 MW.
- **Total:** 108,399 MW.
- `storage_mwh`:
  - **Operating:** the reported "Nameplate Energy Capacity (MWh)" (156,482 MWh), scaled up for the few generators with no MWh.
  - **Planned:** 860M gives no MWh for planned units, so planned MW × that state's MWh/MW ratio for batteries that came online in 2024-2026 (national 2.78 h where a state has under 100 MW of recent builds) [D]. The ratio is 1.74 h in TX, 3.48 h in CA and 3.67 h in AZ.
  - **Total:** ~298 GWh.
  - By MWh, CA (88.6 GWh) is larger than TX (67.6 GWh) because Texas batteries are short-duration.

**Sensitivity.**
- `storage_share` is MW-based. If you allocate by MWh, CA becomes #1.
- Status P ("planned, no regulatory approvals") is 19.6 GW of the planned total and speculative. Using only advanced statuses (T/U/V/TS) gives TX 33.6%, CA 27.4%, AZ 12.6%, NV 3.4%, NM 2.6%.
- Operating only: TX 34.9%, CA 29.1%, AZ 12.1%.
- Ranking is stable; the TX lead widens with early-stage projects.

**Out of scope:** behind-the-meter and residential storage (CA-heavy; EIA-861M). If added, it would raise CA.

## 4. Licences summary

| Source | Use | Licence |
|---|---|---|
| EIA-860M Oct 2026 (via Internet Archive copy) | storage MW/MWh | US public domain |
| EIA API v2 `electricity/operating-generator-capacity` (DEMO_KEY) | verification | US public domain |
| DOE AFDC vehicle registrations 2025 (Experian data) | EV registrations | Public (DOE/NREL); attribute Experian |
| Cox Automotive / KBB EV Sales Reports Q4 2025, Q3 2026 | plant output proxy | Proprietary, free web; cite figures only, do not republish tables |
| FCA US sales releases; Cars.com / KBB / Carscoops news on 4xe discontinuation | PHEV judgement | Copyright; figures only |
| `ev_vehicles.md`, `ev_demand_basis.md` (Comtrade, press) | plant status, chemistry, cross-check | As recorded there |

## 5. Gaps

1. **No open plant-level output.** Every plant number is a sales proxy or [J]. A Wards/S&P plant table or NHTSA VIN-plant decoding of registrations (the 11th VIN character is the plant code) would replace this. Experian registration-by-plant data is not open.
2. **Model Y Fremont/Austin split** is unpublished. It drives ±4 pts of the CA and TX shares.
3. **PHEV plant volumes** (BMW, Mercedes, Jeep, Ford) are [J]. Neither Cox nor the AFDC tables give PHEV output by model.
4. **Exports** are excluded from the BEV proxy. This understates Mercedes AL, Lucid AZ and Hyundai GA.
5. **AFDC is stock, not flow.** A 2025 new-registration split by state (Experian / S&P, paywalled) would better reflect current buyers. Atlas EV Hub state registration data was not used; its licence was not checked.
6. **Storage MWh for planned units is estimated.** The EIA-860 annual (2025 final, due mid-2026) would give MWh for proposed units in Schedule 3 Energy Storage; it was not pulled.
7. **Puerto Rico** storage (Operating_PR / Planned_PR sheets) and **MHDV assembly** (Tesla Semi NV, bus makers) are excluded.
8. **Volvo/Polestar Ridgeville** treatment under the BIS connected-vehicle rule is unverified (carried from `ev_vehicles.md`).

## Verification (second-source re-check of the 5 biggest numbers)

1. **TX operating battery capacity, 19,805 MW (860M Oct 2026).**
   - EIA API v2 `operating-generator-capacity`, energy source MWH, status OP, period 2026-09, gives TX **19,195 MW** (the next state is CA at 16,267 MW).
   - The 3% difference is one month of additions.
   - US total in the API is 55,617 MW vs 56,734 MW in the 860M file.
   - **Confirmed.**
2. **CA operating battery capacity, 16,508 MW.**
   - Same API gives CA **16,267 MW** (Sep 2026).
   - **Confirmed.** The API and 860M share an origin (EIA-860/860M) but are independent extractions. The planned-to-2028 component (51.7 GW) has no second source this pass.
3. **CA EV registrations, 2,334,000 (BEV 1,843,100 + PHEV 490,900; AFDC 2025).**
   - The California Energy Commission reported that cumulative ZEV sales passed **2.5 million** at the end of 2025 (CEC news release, 20 Jan 2026: https://www.energy.ca.gov/news/2026-01/california-surpasses-25-million-zev-sales). The CEC notes that the on-road population is below cumulative sales because of retirements and out-migration.
   - The CEC population dashboard (https://www.energy.ca.gov/zevstats) 2025 value was not retrieved.
   - **Consistent; not exactly matched.**
4. **US EV registrations, 7,454,800, and the CA share of 31.3%.**
   - The AFDC state rows sum exactly to the US row (internal check).
   - Cumulative US BEV sales of 1.30M (2024) and 1.28M (2025) per Cox, plus earlier years, are of the same order.
   - **CA ≈ one-third** matches the CEC's 2.5M against a US plug-in stock of ~7.5M.
   - **Consistent** (no fully independent US stock count retrieved).
5. **Tesla Fremont, 375k units/yr, and the CA production share of 42%.**
   - Tesla's US sales (Cox) were 589,160 in 2025 and 386,194 in Jan-Sep 2026. All US Teslas are built in Fremont or Austin, which bounds Fremont + Austin at ~552k/yr (mean basis).
   - Fremont's stated installed capacity, Model 3/Y >550k plus S/X ~100k (Tesla quarterly reports, J recall, not re-fetched), is above the estimate, as expected for a plant also exporting.
   - The national total (~0.87M BEV with exports) reconciles with the Comtrade-derived production (§1).
   - **Plausible, plant split unverified** (see Gap 2).
