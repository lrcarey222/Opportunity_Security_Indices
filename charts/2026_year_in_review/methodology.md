# Methodology and source register

Machine-readable source register: `data/sources.csv` (69 sources; merged from `data/sources_<family>.csv` by
`scripts/90_build_gallery.R`). Each row gives URL, publisher, retrieval and publication dates, units, coverage,
frequency, status (observed / estimate / forecast / announced), licence, limitations and the cached local file.

## Standards applied to every family

- **Real data only.** No mock or illustrative charts. Hand-entered values (from PDFs or releases) sit in
  `data/raw/<family>/manual/*.csv` with a source URL per row. Nothing is interpolated and presented as observed.
- **Missing is not zero.** Missing values are drawn as grey placeholders or labelled n/a; explicit zeros are drawn as 0.
- **Status grammar.** Observed solid, forecast/scenario dashed; announced hollow, realized filled; proposed hollow,
  enacted solid; partial 2026 labelled with its months and compared with the same months of earlier years.
- **Units.** Energy (TWh) is compared with energy and capacity (GW) with capacity; nominal and real values and FX
  conversions are labelled; stocks and flows are not mixed without a note.
- **Countries.** One country code set and one colour per country across all families (`R/yir_style.R`). The EU is
  an aggregate code and is never shown alongside its own members in the same total.
- **2026 events** were verified by web search on 1-3 December 2026; each family records its event sources.
- **Sensitivity.** Each family reports alternative definitions, windows and normalisations and whether they change
  the finding. Specifications were not chosen for drama.
- **Reproducibility.** `scripts/run_all.R` rebuilds data and figures (`--charts-only`, `--refresh`, `--families`);
  downloads are cached in `data/raw`; each family's run order is below.
- **Style.** NEIS card (`R/chart_of_day/cod_card.R`): white and navy grounds, Roboto, 6.5 in wide (1950 px PNG),
  legible at 700-800 px.

## 1. Hormuz and the electrification response

### Methodology

**Sources** (all registered in data/sources_01_hormuz.csv): FRED DCOILBRENTEU (EIA, daily), GASREGW (EIA, weekly),
PNGASEUUSDM and PNGASJPUSDM (IMF Primary Commodity Prices, monthly); Ember Monthly EV Sales (methodology Oct 2026,
CC BY 4.0, 59 countries + EU + World); Ember China Cleantech Exports (Chinese customs, updated 20 Nov 2026); Ember
Monthly Electricity Data (downloaded, solar generation; used only as context); OWID energy dataset (EI Statistical
Review, 2024); UN Comtrade annual imports of HS 2709, 2710, 271111 by partner (2024, 2023 fallback); hand-compiled
verified events (data/raw/01_hormuz/manual/hormuz_events.csv, source URL per row).

**Definitions and transformations**
- Prices: monthly means of daily/weekly observations; the current incomplete month is dropped. Indexed to the mean of
  Dec 2025-Feb 2026 = 100 (1A); to months -3..-1 before onset (1D). All nominal USD.
- EV = BEV + PHEV (PHEV includes EREVs in China); share = EV / all new car registrations in Ember's national series.
  Country scopes differ (US all light-duty vehicles; Korea incl. commercial; Thailand incl. pickups; Indonesia
  wholesales; Malaysia and Vietnam PHEVs within hybrids); comparisons are within-country.
- Aggregates: Southeast Asia (5) = THA+IDN+MYS+VNM+SGP, months where all report; EU big four = DEU+FRA+ITA+ESP (for
  2022, as Ember's EU starts 2023); World excl. China = Ember World estimate minus China. EU is shown as one aggregate,
  never alongside its members.
- Acceleration (1B, 1C): window share = sum EV / sum all over the window; YoY pp change vs the same months a year
  earlier, computed for a pre window ending Feb 2026 and a post window starting Mar 2026; acceleration = post - pre.
  Windows: 3 months (Dec-Feb / Mar-May), 6 months (Sep-Feb / Mar-Aug, main), 8 months (Jul-Feb / Mar-Oct). Windows
  require every month present (missing is never zero).
- Trend deviation: OLS of monthly share on linear time + calendar-month dummies, Jan 2023-Feb 2026; mean residual over
  Mar-Aug (and Mar-Oct) 2026; also without seasonal dummies.
- Exposure (1C): net oil import dependence = (consumption - production)/consumption in TWh, floored at 0. Hormuz-route
  exposure = [oil consumption x net oil dependence x Gulf share of crude+product imports + gas consumption x net gas
  dependence x Gulf share of LNG imports] / (oil + gas consumption); Gulf = SAU, IRQ, KWT, QAT, ARE, IRN, BHR (Oman
  excluded, outside the strait); value shares proxy volumes; EU = sum of member imports.
- Crisis alignment (1D): month 0 = Feb 2022 (24 Feb invasion) and Feb 2026 (28 Feb war).
- Exclusions: Mexico (INEGI omits BYD, Tesla, Chirey, Omoda), Ukraine (wartime market; -25 pp swing dominated the
  scatter) from the cross-country analysis, quarterly-only Canada and South Africa, Taiwan and Nepal in windows lacking
  data.

**Sensitivity analyses** (data/processed/01_hormuz/sensitivity_*.csv, compare_windows.csv, trend_deviation.csv)
- Window length (3/6/8 months): world and world excl. China acceleration between +0.3 and +1.4 pp in all; the sign for
  Australia, Brazil, Korea, China, UK, Japan, India (positive) and Türkiye (negative) is unchanged. Vietnam, Thailand,
  Indonesia and Malaysia magnitudes swing with window length; their signs flip under the trend method. The
  conclusion (modest global change, heterogeneous country response) does not change.
- Method (YoY difference vs seasonal linear trend): agrees in sign for most large markets; the EU and UK look stronger
  under the trend method because their 2023-24 plateau makes the linear trend too flat.
- Exposure definition (oil only, oil+gas, Hormuz-route, Hormuz-route excl. UAE for Fujairah bypass) x response measure
  (3 windows, trend, post-only): Spearman always between -0.07 and +0.22; excluding China gives -0.11 to +0.21.
  Including Ukraine (dropped as a wartime market) gives -0.11 to +0.23: no change in conclusion.
- Sign agreement across the five specifications (sensitivity_ranking.csv): 11 of 17 large markets/aggregates. Not
  robust: US, EU, Malaysia, Thailand, Indonesia and World (all near zero or window-dependent).
- Weighting by car-market size raises correlations only for the post-only level change, driven by China and the US.

**Limitations and vintages**: Ember EV file retrieved 2026-12-02 (to Oct 2026; India to Nov); FRED retrieved
2026-12-02; Ember exports retrieved 2026-12-02 (to Oct 2026); OWID 2024 data; Comtrade 2024. Event dates verified by web
search on 2026-12-02 (Wikipedia timeline cross-checked against IEA, Bloomberg Law, Al Jazeera, Foreign Policy). The
sources disagree on some details (e.g. US blockade end 29 May vs 18 Jun), so only dates with two agreeing sources are
drawn.


### Blockers and substitutes

- Daily TTF and JKM are not freely redistributable: used IMF monthly EU gas (TTF-based) and the IMF Japan LNG import
  price (oil-indexed contracts, lags spot) - labelled as such.
- No comparable monthly solar, storage or heat-pump installation data across countries. Substitute: China's export
  values by destination (Ember, Chinese customs), labelled as shipments, not deployment. Ember monthly solar generation
  was downloaded but not charted: generation reflects capacity built over previous years and weather, so it cannot
  identify a response within 8 months.
- Philippines has no monthly EV series in Ember; Southeast Asia (5) excludes it.
- Brand-level sales (to measure Chinese brands' share of new EV demand) are not freely available; the 1C variant uses
  export values as a proxy.
- Autumn 2026 escalation: only the 6 Sep "tanker war" date is drawn; no single verified closure date for Sep-Oct.


### Questions to watch in 2027

1. Do the markets that accelerated (Australia, Vietnam, Korea, Japan) keep gaining EV share as Brent falls back toward
   $80-100, or was 2026 a fuel-scare pull-forward?
2. Does China's domestic EV volume recover when the purchase tax steps to the full 10% in 2028, and does export growth
   (+81% for EVs in Mar-Oct 2026) keep absorbing the shortfall?
3. Does retail fuel-price pass-through (not structural import exposure) explain which markets switched? This needs
   monthly retail fuel prices by country, a gap in this analysis.

Data gaps: free daily LNG/TTF benchmarks; monthly solar/storage/heat-pump installations; brand-level EV sales by
market; Philippines and Gulf-region EV data.


### Run order

```
Rscript charts/2026_year_in_review/scripts/10_hormuz_data.R      # downloads (cached; YIR_REFRESH=1 to refresh) + processing
Rscript charts/2026_year_in_review/scripts/11_hormuz_analysis.R  # windows, trend, exposure, correlations, 2022 vs 2026 tables
Rscript charts/2026_year_in_review/scripts/12_hormuz_charts.R    # all figures (~15 min); pass chart ids to render a subset
Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_01_hormuz.R')"
```
10 needs COMTRADE_API_KEY in the .Renviron named by OPSI_RENVIRON (only on first run or refresh).


## 2. The financial and physical economies of AI

### Methodology

#### Sources

Each source is registered in `data/sources_02_ai.csv`, and raw files are cached in `data/raw/02_ai`.

**Equity indices**
- **Nasdaq Global Indexes public history export:** SOX, NQINTEL, and the ICB Technology indices NQUSB10, NQJP10,
  NQKR10, NQCN10, NQEU10 and NQTW10. All are USD price indices.
- **FRED:** NASDAQ100, SP500 (price), CPIAUCSL and GDPDEF.
- **Stooq is blocked.** The Stooq CSV now sits behind a JavaScript bot challenge, and this was not circumvented. The
  SOX therefore comes from its publisher, Nasdaq, so no custom basket was needed.

**Company capex**
- **Source:** SEC EDGAR XBRL companyfacts, fetched with a generic research user agent (no personal data).
- **Concepts:** `PaymentsToAcquirePropertyPlantAndEquipment` for MSFT, GOOGL, META, ORCL and CRWV;
  `PaymentsToAcquireProductiveAssets` for Amazon.
- **Finance-lease sensitivity:** `RightOfUseAssetObtainedInExchangeForFinanceLeaseLiability`, used for MSFT and AMZN,
  the two companies with continuous tagging.
- **Quarterly values:** derived by differencing year-to-date facts that share a fiscal-year start (Q4 = FY - 9M). A
  directly reported three-month fact wins, and a later filing replaces an earlier one.
- **Calendar mapping:** Oracle's fiscal quarters (ending Aug, Nov, Feb and May) are mapped to calendar Q3, Q4, Q1 and
  Q2, a one-month offset.
- **CoreWeave:** listed in 2025, with quarterly data from 2024. It cannot be indexed to 2022 and is shown only in the
  data.
- **TSMC:** XBRL capex is annual only, through FY2024, and was not used quarterly. TSMC capex in TWD fell from 1,083bn
  (2022) to 956bn (2024). SEMI billings by location are the better fab-investment measure.

**Construction**
- **Source:** Census privsatime.xlsx (private, SAAR, nominal $m): Data center (an office subcategory, from 2014),
  Electric, Manufacturing, and Computer/electronic/electrical.
- **Quarterly values:** quarterly means of monthly SAAR, kept only when all three months are present.

**Equipment**
- **Source:** SEMI WWSEMS billings by region, hand-entered from the text tables of SEAJ, the Japanese equipment
  association, which publishes the joint SEMI/SEAJ statistics. The file is
  `data/raw/02_ai/manual/semi_billings.csv`, with a URL on every row; 2021 quarters were added from the SEAJ
  back-number PDF.
- **Checks:** regions sum to the world total within 0.03, and the figures were cross-checked against SEMI release text
  and The Star.
- **Vintage:** latest available (Sep 2026). 2026Q3 had not been released at retrieval.

**Electricity**
- **EIA-861M:** monthly retail sales by state and sector, through Sep 2026 (preliminary).
- **EIA-860M (Oct 2026):** the generator inventory.
  - The capacity stock at each quarter end counts the Operating and Retired sheets with an operating date on or before
    that date and no retirement by then.
  - Uprates and derates are not tracked, and units retired before 2002 are missing, so early-period levels are slightly
    understated.
  - Capacity "added" in a year counts units entering service that year, including units since retired.
  - Planned units are classified by their status code. U, V and TS count as under construction or testing.
- **EIA-930:** the Lower-48 hourly file (annual peak) and 13 region files (daily demand and net generation). A window
  or year with fewer than 360 valid days is set to NA.
- **Ember:** monthly generation and demand, CC BY 4.0.

**Data-centre electricity**
- **LBNL 2025 Update:** copied from the NEIS BAAJA package (chart04). History was digitized to about ±2 TWh, and
  values stated in the text replace digitized ones.
- **IEA Key Questions on Energy and AI (Apr 2026):** Table A.4, hand-entered.
- **IEA Electricity 2026:** US total demand from the annex, p.216.

#### Index rule ("2022 = 100")

- **Prices and stocks:** the mean of the four 2022 quarterly values = 100.
- **T4Q/T12M flows:** the calendar-2022 total (the T4Q value at 2022Q4) = 100.
- **SAAR construction:** the 2022 mean = 100.
- **Missing values:** a T4Q sum needs all four quarters. Nothing is interpolated, and missing is never zero.

#### Definitions

- **Dispatchable ("firm") capacity:** gas, coal, nuclear, hydro, geothermal, and oil/other, all at nameplate net
  summer capacity. This is NOT accredited capacity (ELCC).
- **Data-centre-state proxy:** commercial-sector sales in VA, TX, GA, OH, AZ, IL, OR, IA, NV and NE.

#### Sensitivity analyses

Results are in `data/processed/02_ai/sensitivity_2a.csv`.

1. **Base period:** 2022 average against Q1 2022.
   - Equities fall because 2022 was a bear market: SOX goes from 410 to 344 and the S&P 500 from 186 to 171.
   - Flows rise: data-centre construction goes from 711 to 816, capex from 407 to 453, and Virginia from 130 to 146.
   - The gap between the investment/finance leaders and the electricity series is unchanged. The order within groups
     changes.
2. **Nominal against real:** deflating by CPI-U (+14.3% from the 2022 average to 2026Q3) lowers USD series by about
   13%, so SOX goes from 410 to 358, capex from 407 to 362 and data-centre construction from 711 to 623. The
   conclusion does not change. Physical series are not deflated.
3. **Capex definition:** for Microsoft plus Amazon, adding finance-lease assets moves the index from 397 to 408
   (2022 base) and from 402 to 391 (Q1-2022 base). The effect is immaterial.
4. **Price against total return:** these are price indices only. Dividends would add roughly 1-1.5 percentage points
   a year for the S&P 500 and less for the SOX, which does not change any ranking.
5. **Data-centre electricity source:** for 2D, the IEA (+70 TWh, 2023-25) and LBNL (+45 TWh, 2022-24) estimates both
   sit well below generation growth, so the finding holds under either source.

#### Exclusions and limitations

- There is no AI-specific capex series. Company-wide capex includes non-AI data centres, logistics and offices.
- Announced capex (guidance) is not used; only realized cash capex is.
- Generation and transmission (T&D) investment data by utility were not available for free, so private electric-power
  construction (Census) is the proxy. It covers generation plus T&D and is private only.
- Census data-centre construction is the building and site work only. IT equipment is in capex, not in construction.

#### Vintages

- Retrieved 2-3 Dec 2026.
- Equities run through 1 Dec 2026, but the charts stop at the 2026Q3 average.
- SEC 10-Q filings run through quarters ending Sep 2026 (Oracle: Aug 2026).
- Census VIP: Oct 2026 (preliminary).
- SEMI: 2026Q2.
- EIA-861M: Sep 2026.
- EIA-860M: Oct 2026.
- EIA-930: through 1 Dec 2026.
- Ember: Oct 2026 (US, China, Japan); Sep 2026 (Korea); Nov 2026 (EU).


### Blockers and substitutes

- **SOX via Stooq:** blocked by bot protection. Substitute: the official Nasdaq Global Indexes export. No custom AI
  basket was built; the Nasdaq CTA AI index (an established third-party index) is used instead.
- **SEMI press releases:** semi.org returns 403 and its tables are images. Substitute: SEAJ text PDFs of the same
  statistics.
- **Country data-centre investment and electricity (Japan, Korea):** no comparable data. Omitted rather than forced.
- **Transmission and distribution investment:** no free consistent series. Private electric-power construction is used
  as the proxy.
- **TSMC quarterly capex:** not in XBRL (TSMC files 6-K reports without XBRL tags). The location-based SEMI series is
  used instead.
- **EPRI data-centre scenarios:** not added. They would need further verification of the 2024 report's TWh values.


### Questions for 2027 and data gaps

1. **Does US demand growth accelerate?** The data-centre construction surge of mid-2026 ($73bn to $105bn SAAR,
   Jun-Oct) should show up as load in 2027-28. Watch Virginia, Texas and Ohio commercial and industrial sales, and PJM
   and ERCOT peaks.
2. **How much of 2027's 92.6 GW of planned additions arrives,** and how much of it is firm? Gas turbine and
   transformer lead times are the main risk. Under-construction plans fall to 12% for 2028.
3. **Does fab investment return to the US?** North American billings fell in 2025, and chip and electronics factory
   construction is down 58% from its 2024 peak. Meanwhile, chip-equipment demand is being driven by Taiwan and Korea.

**Data gaps:**
- an AI-specific capex split
- metered data-centre electricity (only modelled estimates exist)
- accredited capacity (ELCC) by region
- TSMC quarterly capex
- SEMI 2026Q3, due in December


### Run order

Run from the repo root (worktree `osi-worktrees/yir`). Rscript is
`Rscript` (R 4.4+).

```
# data (cached in data/raw/02_ai; YIR_REFRESH=1 to re-download; about 550 MB, mostly EIA-930 region files)
Rscript charts/2026_year_in_review/scripts/20_ai_data.R            # national series -> data/processed/02_ai
Rscript charts/2026_year_in_review/scripts/21_ai_regional_data.R   # EIA-930 regions (13 x ~40 MB)
# charts (about 1-2 min per chart, both grounds + PDF)
Rscript charts/2026_year_in_review/scripts/22_ai_charts.R          # 2A, 2A analytical, 2B x3, 2C x3 (arg e.g. "2A,2C")
Rscript charts/2026_year_in_review/scripts/23_ai_charts_2d.R       # 2D historical, scenarios, regional (arg "hist,scen,reg")
Rscript charts/2026_year_in_review/scripts/24_ai_sensitivity.R     # sensitivity table + 02A_ai_common_index_sensitivity
# tests
Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_02_ai.R')"
```

Hand-entered inputs are in `data/raw/02_ai/manual/`:
- `semi_billings.csv`
- `iea_datacentre_projections.csv`
- `lbnl_us_datacentre_2025update.csv`

To update: when SEMI releases 2026Q3, append its rows to `semi_billings.csv` with the source URL. To change the EIA-860M
edition, set `YIR_EIA860M_URL`.


## 3. Electricity abundance and national competitiveness

### Methodology

**Sources.** Every source is registered in `data/sources_03_abundance.csv` with URL, licence and limitations.

| Data | Source | Notes |
|---|---|---|
| Generation, demand and capacity by technology | Ember Yearly Electricity Data, Dec 2026 | CC BY 4.0; 215 areas; EU aggregate |
| Final consumption by sector and carrier | IEA World Energy Balances Highlights 2026, via the free IEA data browser API | "IEA Terms of Use for Non-CC Material"; the xlsx needs a login and was not used |
| Population, MVA (constant and current), industry VA, GDP, deflator, FX, PPP | World Bank WDI | EU deflator from Eurostat `nama_10_gdp` (PD15_EUR, EU27_2020) |
| US manufacturing value added | BEA via FRED (RVAMA real value added; VAPGDPMA share of GDP) | |
| US electricity prices | EIA `avgprice_annual` and Electric Power Annual table 2.4 | Average revenue per kWh, industrial |
| US gas prices | EIA N3035US3 | Industrial gas delivered by local distribution companies |
| EU prices | Eurostat `nrg_pc_205` (electricity, band ID 2-20 GWh) and `nrg_pc_203` (gas, band I3 10-100 TJ) | Semesters averaged; a year with only one semester = NA |
| Japan industrial price | METI/ANRE "Japan's Energy 2025" fig. 3-1, fiscal years, yen/kWh | Includes the renewable surcharge; transcribed to `data/raw/03_abundance/manual/japan_meti_tariff_fy.csv` |
| Korea industrial price | KEPCO industrial (산업용) average sales price, via KPX EPSIS | |
| Storage | EIA-860M December 2021 and 2025 operating batteries; China NEA (end-2021 "more than 4 million kW"; end-2025 136 GW / 351 GWh) | |

**Definitions.**
- TFC includes non-energy use; TFEC excludes it. Charts use TFC, with TFEC in the processed data.
- Industrial electricity = IEA industry sector (TOTIND). It excludes energy-industry own use, and data centres
  (commercial services).
- Fossil (unabated) = coal + gas + other fossil.
- "Bioenergy, geothermal & other" = bioenergy + other renewables.
- Storage is never counted as generation.

**Prices.**
- Converted to USD at WDI annual average FX. The EU uses euro-area FX.
- The real index deflates by the national GDP deflator, with 2017-19 = 100.
- Real 2024 USD = deflated to 2024, then converted at 2024 FX, so exchange-rate swings do not drive the trends.
- US gas: $/Mcf converted at 1.036 MMBtu/Mcf and 293.071 kWh/MMBtu.
- The ratio is the electricity price per kWh divided by the gas price per kWh (gross calorific value).
- Heat-pump break-even of about 3.3 = COP 3 against a 90% boiler.

**Manufacturing value added splices.** WDI constant-price MVA has only the 2015 point for the US and China.
- **US:** BEA real value added in manufacturing (RVAMA) is indexed onto the WDI 2015 level for all other years.
  Nominal MVA after 2021 = GDP x the manufacturing share of GDP.
- **China:** WDI industry value-added growth (which includes construction and utilities) is spliced onto the 2015
  MVA level. This is a flagged proxy.
- `mva_kd_method` records which method applies in each row.

**Sensitivity analyses.**
- 3C ranking across four measures (GW, % of 2021, TWh, W per person): China stays first on every capacity measure.
  On TWh relative to 2021, Vietnam and India edge China. The headline is unchanged.
- 3B: four alternative specifications (table above). None produces a strong abundance-price relationship.
- 3D: tax treatment, and industrial vs TFC electrification share. Direction unchanged; strength modest.
- 3E: the 2005-15 window gives a stronger correlation (0.86) than 2015-24 (0.74). Coupling is weakening.

**Exclusions.**
- No composite country ranking.
- China, India, Australia and Canada are excluded from the price panels because no comparable official industrial
  price series exists. They are shown as grey "no comparable data", never as zero.
- The IEA Energy Prices database is paywalled and was not used.

**Vintages.** Ember Dec 2026; IEA WEB Highlights 2026; WDI and Eurostat as fetched on 2026-12-01/02; EIA as of
Nov 2026.


### Blockers and substitutes

- **Japan monthly industrial prices** (Electricity and Gas Market Surveillance Commission, EGC, workbooks).
  - The site returns HTTP 202 bot challenges. Only 6 of 124 workbooks were fetched and these were not circumvented.
  - Substitute: the METI fiscal-year industrial average. `scripts/30_abundance_fetch_japan.R` resumes the polite
    download if wanted, as a cross-check only.
- **IEA Energy Prices** is paywalled. There is therefore no harmonised price for China, India, Australia or Canada,
  and those economies are shown as placeholders. DESNZ withdrew its IEA-derived international price tables in Sept
  2026.
- **China MVA** after 2015 is a proxy (see above). A National Bureau of Statistics (NBS) manufacturing value-added
  series would replace it.
- **Storage stocks** for the EU, India, Japan and Korea have no verified official figure. They are shown as n/a.
- **Industrial gas prices** for Japan, Korea, China and India are not comparable, so 3D covers only the US and the EU.


### Questions for 2027 and data gaps

1. **Does BAAJA (or its permitting and transmission pieces) become law?** If it does, does the US net-addition rate
   rise above about 32 GW a year (the 2021-25 average)? Watch EIA-860M and the interconnection queues.
2. **Do EU and Korean real industrial prices fall back toward their 2017-19 level?** Or do network and policy costs
   lock in a higher plateau? Watch Eurostat semester data and KEPCO tariff decisions.
3. **Does the US electricity-to-gas ratio fall as LNG exports grow?** That is the lever most likely to move US
   industrial electrification, more than additional supply.

**Data gaps.**
- Comparable industrial prices for China and India.
- Japan monthly industrial prices (EGC, blocked).
- Official storage stocks outside the US and China.
- A clean China manufacturing value-added series.


### Run order

From `charts/2026_year_in_review/`. The Rscript path on this machine is
`Rscript` (R 4.4+).

```sh
Rscript scripts/30_abundance_fetch_japan.R   # optional, resumable EGC download (cross-check only; 202-blocked)
Rscript scripts/31_abundance_data.R          # fetch + process -> data/processed/03_abundance/ (cached in data/raw)
Rscript scripts/32_abundance_charts.R        # all charts; AB_CHARTS=3A,3C to render a subset
Rscript -e "testthat::test_file('tests/test_03_abundance.R')"
```

Do not edit `32_abundance_charts.R` while a render runs, because Rscript reads the file incrementally.


## 4. The emerging architecture of international industrial cooperation

### Database (4A)

Files (data/processed/04_trade/):
- `agreements_2026.csv`: one row per agreement (77). Key fields: `agreement_id` (unique), `name`, `short_label`,
  `neis_ref` (curated-layer ids it extends), `form` (bilateral / plurilateral / unilateral / national_programme),
  `arrangement_class` (7 classes), `agreement_type`, `announce_date`, `sign_date`, `effective_date`, `participants`
  (ISO3 or bloc codes EU, AFR53; pipe-separated), `participants_complete`, `institutions`, `technologies`, `stages`
  (six NEIS stages: Extraction, Refining, Components, Assembly, Deployment, Recovery), `instruments` (10 spec
  categories, multi-valued), `primary_instrument`, `objectives`, `status`, `status_basis`, `event_2026`,
  `delivery_summary`, `source_url`, `source_publisher`, `source_type`, `verification_basis`, `verified_on`,
  `instruments_basis`, `n_delivery_items`.
- Long tables: `agreements_2026_participants.csv`, `_instruments.csv`, `_technologies.csv`.
- `finance_ladder.csv` (21 rows): agreement, stage (headline / allocated / committed / disbursed), kind
  (investment / purchase), amount, currency, FX, US$, `nested_in` (amounts inside a larger pledge), as-of date,
  source. `finance_totals_investment.csv` and `finance_totals_purchases.csv` sum one stage across packages and exclude
  nested rows.
- `delivery_evidence.csv` (29 milestones, D01-D29), `unverified_candidates.csv` (12 items checked and not recorded).
- Network: `network_nodes.csv`, `network_pair_edges.csv`, `network_hyper_edges.csv`, `country_coords.csv`,
  `wdi_mva_latest.csv`. Summaries: `status_by_{country,technology,instrument,form,class}.csv`, history tables.

Rules:
- **Status ladder:** announced (leaders' statement or intention) < negotiation (formally launched) < signed (signed
  or concluded text, MoU, framework, declaration) < implementation (governance body meeting, projects selected,
  concessions in effect) < operational (a linked project reached financial close, FID, construction or investment).
- **Finance:** headline is never treated as deployed capital. Korea's US$120bn nuclear and US$150bn shipbuilding
  earmarks are nested in the US$350bn package and excluded from totals. Purchase commitments are kept separate.
  FX: EUR 1.16, C$ 0.71 US$ per unit.
- **Instruments:** NEIS curated instrument codes are cross-walked to the spec's 10 categories
  (`COOP_NEIS_INSTRUMENT_XWALK` in R/trade_coop.R) and grouped into 6 colour groups; the primary instrument is always
  included in the multi-valued field.
- **Verification bases:** `neis_curated_2026-11` (25, already source-checked in the NEIS layer), `neis_evidence_2026-11`
  (25, from NEIS evidence tables with source URLs), `yir_web_2026-12` (27, verified by web search for this family).
  Source types: 61 primary government, 5 official institution, 3 official text archive, 5 reputable secondary,
  1 state media, 2 company.
- **No double counting:** 2026 records that extend a curated row cite it in `neis_ref`; the history series drops the
  curated duplicate. Plurilaterals are agreement nodes (hypergraph), never expanded into member cliques.
- **Unverified (not recorded):** China-GCC FTA, China-Africa CAEPSD agreement, "AZEC 2.0", a US-Japan third tranche,
  Japanese or Korean Project Vault participation, China-Brazil and China-Arab summit 2026 outcomes, US-Armenia 123,
  China-Turkey rare-earth MOU, Korea-Canada stockpiling plan; FORGE roster incomplete.


### Methodology

- **Sources** (data/sources_04_trade.csv): NEIS partnership-agreements layer and evidence tables (copied into
  data/raw/04_trade/neis); WTO RTA database export; DESTA v2.3; Global Strategic Partnership dataset (year counts);
  World Bank WDI NV.IND.MANF.CD (latest year per country) and country metadata; hand-verified 2026 records, finance
  ladder and delivery evidence in data/raw/04_trade/manual.
- **Network:** bilateral records become pair edges (count, modal instrument group, highest status). Plurilateral and
  unilateral records become `AG:<id>` nodes with spokes to members. National programmes are excluded. Layouts:
  igraph Fruchterman-Reingold (seeded), circle by region, geographic (capital coordinates) and a hand-set schematic for
  the publication chart. Node area = WDI MVA; grey placeholders where WDI has no value (never zero).
- **Matrix:** bilateral cells only, symmetric; letters give the modal instrument group; "Clubs" = plurilateral count.
- **History (4E):** WTO by entry-into-force year; DESTA by signature year (ends Sep 2025); NEIS curated + 2026 records
  by first announcement year and class.
- **Sensitivity checks** (computed on agreements_2026.csv):
  - Committed finance excluding Project Vault: US$4.9bn instead of US$14.9bn (both shown in the 04D subtitle).
  - Primary-government sources only (60 records): 15 (25%) implementing or operational vs 23 of 76 (30%) overall.
  - Records first announced in 2026: 65 of 76; signed in 2026: 46; 11 were announced before 2026 and advanced in
    2026. Counting by signature year would shrink the 2026 wave by about a third but not change its composition.
  - Instruments: 57 records are coded from primary sources for this family, 17 rely in whole or part on the
    curated-layer crosswalk. Dropping the crosswalked records keeps economic security (25) and public finance (22)
    on top, but strategic investment falls from 3rd (27) to 5th (14) behind trade access and offtake: the
    investment share is partly a product of the curated coding.
  - Without the US: 29 records, 11 (38%) past signature, so non-US agreements are not less delivered.


### Blockers and substitutes

- No complete census of 2026 agreements exists; China MOFCOM, Gulf and African sources are thin. Recorded as a
  coverage caveat, not filled.
- ggraph is not installed: networks are drawn with igraph layouts and ggplot2 segments.
- DESTA ends in 2025; GSP ends in 2020. Shown as missing, never zero.
- Several 2026 packages disclose only headline amounts; allocated and committed stages are left missing for them.


### Questions to watch in 2027

- Does the ATCM (plurilateral minerals trade agreement with price floors) conclude, turning US bilateral spokes into a
  club?
- How much of the US-Japan US$550bn and US-Korea US$350bn reaches signed finance, and how much of it is gas?
- Do Chinese purchase pledges (soybeans, US-China; canola, Canada-China) materialise at pledged volumes?
- Do Russian nuclear agreements with Vietnam and Kazakhstan reach EPC contracts?


### Run order

From charts/2026_year_in_review:
1. `Rscript scripts/40_trade_data.R` (about 1 min; env `OPSI_AGR_BACKUP` points to the NEIS agreements backup for
   DESTA; fetches WTO, WDI and World Bank metadata; validates and stops on any problem).
2. `Rscript scripts/41_trade_charts.R [04B|04C|04D|04E]` (no argument = all; env `YIR_IDS` = comma list of chart ids
   to render only those). Do not edit the script while it runs: Rscript parses it incrementally.
3. Tests: `testthat::test_file("tests/test_04_trade.R")` (unique ids, valid ISO3, status vocabulary, no double
   counting, finance totals, network construction).


## 5. Industrial policy strength, spending and strategic prioritization

### Methodology

#### 4.1 5A review: what IPS strength measures

- **Unit:** a country by technology (11) by stage (6) cell. Strength (0-100) is the need-weighted share of the
  cell's binding constraints covered by the policy set.
  - Coverage combines policies by noisy-OR across mechanisms and by max within a mechanism.
  - A gateway cap of 50 applies when a gateway constraint (for example permitting or offtake) is covered below 25%.
- **Policy score (100 points):** Fit 60 (instrument matches the cell's maturity, stage, competitive position and
  constraint), Force 20 (legal form, binding status) and Delivery 20 (materiality, implementation).
  - Hard caps: announcement-only 40; wrong maturity or stage 50; both 30; no stated objective 60.
- **Status treatment:** evidence fields are observed, partial, unknown or not_applicable, and unknown is not 0.
  Record status (announced, in_force, ...) acts through the caps rather than as a filter. The record sets were
  screened to exclude expired or withdrawn measures.
- **Money:** spending is not scored. Dollars enter only through the 8-point materiality evidence, on the
  gap_coverage basis (19 records) or the fiscal_intensity basis (1); most records use stringency bands (67).
  Strength is therefore close to expenditure-independent by construction. The money-free rerun confirms it
  (mean |Δ| 0.05).
- **Intensity (0.9.0):** a separate measure of how hard support is pushed. It correlates more with spending
  (r = 0.67) and is used only as a sensitivity.
- **Need weighting and China:** cells with low import need weigh little, so China (and leading incumbents)
  scores low by design.
- **Coverage:** 19 sets covering 670 records (US 123, others 10-55); there is no EU set. EU-wide records (EU-*)
  are repeated in the DEU, FRA and ITA sets. The EU row in 05B therefore carries spending only, and EU instruments
  are never added on top of member scores, so nothing is double-counted.
- **Vintage:** records to 30 Nov 2026, version-locked (MD5 ff9a60d6fe499894fcce672c4fe911a2). Production
  outputs were copied, not modified. Every variant is a project-level rerun in
  `data/processed/05_industrial_policy/ips_variants/`. The baseline rerun reproduces production exactly
  (max diff 0, `reproduction_check.csv`).
- **Technology-level strength:** the unweighted mean of the six stages, as in the module's `mean_strength`.
  Need-weighted and max are sensitivities.
  - **Critical minerals** is not an IPS technology. It is derived as the mean of the battery, EV and wind
    Extraction and Refining cells, so it overlaps those columns.

#### 4.2 Spending

- **Source:** NEIS subsidy-value ledgers (CEEPR subsidy-value method), central government only, converted to
  2024 USD with the BEA GDP deflator and FRED FX. Values are 2021-25 annual averages by technology.
- **Rules follow ausub scripts/53:**
  - Scope is in or adjacent; programme administration and out-of-scope rows are dropped.
  - IEA RD&D replaces ledger R&D rows where the IEA reports the country (not the EU), allocated by IEA
    technology. The remainder goes to "RD&D (other / unallocated)".
  - Japan's Green Innovation Fund is spread over FY2021-30.
  - Demand-side rows are included for Australia, Japan and Korea (excluding Japan grid batteries and Korean
    feed-in tariff rows to 2023).
  - The EU ledger holds EU-level programmes plus RRF energy spending for the 24 members without their own ledger.
- **US:** USAspending File B obligations that count as support (Treasury 020- accounts excluded), plus first-year
  tax-expenditure estimates. 25D and 30D count as purchase incentives.
- **Project-level adjustment:** Italy's Superbonus ($34.5bn a year), which the ledger files entirely as
  Solar | Deployment, is moved to buildings efficiency (outside the chart). The `*_as_filed` columns keep the
  original.
- **Technology tags corrected (2026-12-23):** a ledger rule matched "wind" inside "windows" and "wind-down", so Italy's
  building Ecobonus ($2.3bn a year) and Germany's hard-coal subsidies ($0.13bn a year) counted as wind. The ledgers
  for ARG, BRA, CAN, DEU, FRA, GBR, ITA and the EU were rebuilt. Other moves: the UK Renewable Heat Incentive out of
  solar, Italy's Transizione 5.0 credit out of solar, Canada's clean-technology and clean-electricity credits out of EVs
  and grid, gas networks and CO2 pipelines out of grid, and some EU hydrogen-steel awards out of hydrogen. Country
  totals are unchanged except Germany batteries (-$0.05bn a year: the KfW Northvolt loss now counts only the federal
  half). China and the other ledgers keep the 2 December 2026 vintage.
- **UK council grants corrected (2026-12-23):** a 5% ratio meant for National Wealth Fund lending to local
  authorities also hit 21 grants paid to or through councils (home upgrades, heat networks, public chargers).
  They now count in full, which adds $1.0bn a year to the UK in 2021-25: $0.9bn in buildings efficiency (outside the
  chart) and $0.08bn in EVs ($0.27bn to $0.35bn). Multi-year grants count in full in the year of award.
  A Northvolt Poland Innovation Fund grant, counted at the 25% ratio of the EIB's Northvolt loans, also counts in full
  now (EU batteries $0.37bn to $0.38bn a year).
- **Not measured:** sub-national support (including Chinese provinces), state-bank credit, below-market land and
  energy, equity stakes at fair value, and loan guarantees at face value. Russia has no ledger ("?").

#### 4.3 2026 policy developments against the records (web-verified 2026-12-01/02)

| Development | Status in 2026 | In IPS records? |
|---|---|---|
| Japan Growth Strategy (21 Jul) | adopted strategy; ¥370tn+ public-private target to FY2040; funding from FY2027 budget | no |
| EU Industrial Accelerator Act, 2026/0068(COD) (4 Mar) | proposed | no |
| Korea K-GX (7-8 Oct) | adopted strategy; KRW 1,000tn targets | no |
| Korea National Growth Fund | implemented Dec 2025 | yes (awarded) |
| Korea production tax credit (3 Aug) | proposed | yes (proposed) |
| China 15th Five-Year Plan (12 Mar) | adopted plan | no |
| China 2026 export VAT rebate cut to 6% | in force | no (record shows the 2024 cut to 9%) |
| India Budget 2026-27 duty changes; ALMM List-II (1 Jun) | in force | no (ALMM only generic in IND-LOCAL-CONTENT-POWER) |
| India REPM scheme; SHANTI nuclear act | in force | yes (SHANTI in IND-NUCLEAR-MISSION) |
| India National Manufacturing Mission | announced | unverified |
| US BAAJA (Senate 19 Nov 62-33, House 1 Dec 249-176) | passed, awaiting signature; permitting-focused | no |
| US Section 232 polysilicon (4 Dec) | in force after the record cutoff | yes (implementation 2026-12-04; drops out of the Dec 2026 cut) |
| US FEOC rules; 232 copper and aluminium; equity stakes | in force / done | yes |
| Brazil Law 15.506 (16 Sep) | enacted | no |
| Canada Strong Fund (C$25bn, Apr) | announced | no |
| Mexico tariff increases (1 Jan) | in force | yes |
| Australia Critical Minerals Reserve | in force | yes |
| Indonesia 2026 nickel quota | in force | no |

The records dated between Dec 2025 and Dec 2026 are listed in
`data/processed/05_industrial_policy/records_dated_2025-12_to_2026-12.csv`.

#### 4.4 Sensitivity (`data/processed/05_industrial_policy/sensitivity_summary.csv`)

| Check | Result | Changes finding? |
|---|---|---|
| Need-weighted or max stage aggregation | country-mean rank r 0.99 / 0.91; top 3 US, France, India in all | no |
| Money-free strength (gap_coverage and fiscal_intensity evidence removed) | rank r 0.998; mean cell change 0.05 | no |
| Enacted-only records | rank r 0.99; mean country change -0.4 | no |
| Spending as % of GDP | r 0.50 (vs 0.61) | weaker, same sign |
| Manufacturing support per $100 trade | r 0.47 | weaker, same sign |
| Deployment-only / producing-only / excl. RD&D spending | r 0.42 / 0.57 / 0.57 | same sign |
| Need-weighted strength | r 0.56 | no |
| IPS intensity instead of strength | r 0.67 | stronger |
| Italy Superbonus as filed | Italy solar $0.5bn → $35.0bn, the largest bubble in the matrix | yes, hence the adjustment |
| Similarity: centred / uncentred / 42 stage cells | 0.47 / 0.86 / 0.37 | uncentred inflated |
| Capability: within-sample rank / AIB global percentile | r 0.52 / 0.65 | no |


### Blockers and substitutes

- **No EU strength set.** The EU row shows EU-level spending with a "no strength score" tile, and EU instruments
  live inside the Germany, France and Italy scores. A separate EU set would be needed for an EU-level strength.
- **5E is additions-only.** A true 2025 vintage of the IPS records does not exist (the change layer has no IPS
  vintages). Fiscal change 2025-26 is not charted because ledger 2026 years are partial.
- **Most 2026 strategies are not in the records** (table 4.3). The records need a refresh before any
  "2026 effect" claim beyond "little binding change".
- **Data bug, ausub (for the ledger owner):** the Italy ledger files the entire Superbonus (about EUR 166bn
  cumulative) as Solar | Deployment. It is adjusted here at project level and should be fixed upstream.
- **Shared-file note (no edit made):** `yir_usd()` prints "$100000" for values below $1m. The 5C axis uses a local
  `usd_lab` formatter; a sub-million branch in `R/yir_style.R` would remove the need.


### Questions for 2027 and data gaps

- Do Japan's Growth Strategy, K-GX, the EU IAA and China's 15th FYP become funded, binding instruments, and does
  strength move by Dec 2027?
- Does US strength hold as OBBBA phase-outs bite? The 2021-25 spending window overstates current US credits.
- Do upstream (refining) and recovery stages gain instruments after the 2026 minerals frameworks?
- Data gaps:
  - Chinese provincial and state-bank support.
  - A Russian ledger.
  - An EU IPS set.
  - Dated records (458 of 670 have no date).
  - Vintaged IPS snapshots for real year-on-year change.
  - Sector output by technology for a defensible "per unit of activity" spending measure.


### Run order

From `charts/2026_year_in_review`:

1. `Rscript scripts/50_policy_data.R`. This copies the IPS, ledger, fiscal and AIB inputs from sibling worktrees
   (env `POL_IPS_DIR`, `POL_SUBSIDY_DIR`, `POL_FEDSPEND_DIR`, `POL_STAGES_DIR`; read-only) into
   `data/raw/05_industrial_policy` and writes the processed tables.
2. `Rscript scripts/51_policy_ips_variants.R [set ...]`. This reruns the IPS engine read-only for the baseline,
   cutoff_2025_12, cutoff_2026_12, enacted_only and money_free variants. It is resumable per set (about 35-190 s
   each; run sets in parallel; `POL_REFRESH=1` recomputes).
3. Charts: `Rscript scripts/52_policy_charts_matrix.R`, then 53 (scatter), 54 (heatmaps), 55 (change),
   56 (capability) and 57 (portfolio). Each takes about 2-3 min per chart. Env `POL_ONLY=<regex>` renders a subset.
   Do not edit a script while it runs: Rscript parses incrementally.
4. `Rscript scripts/58_policy_sensitivity.R` (after 53, 56 and 57).
5. Tests: `Rscript -e "testthat::test_file('tests/test_05_industrial_policy.R')"`.


