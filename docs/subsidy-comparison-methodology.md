# Cross-country industrial policy support: comparison method (draft, 2026-11-30)

How `scripts/53_chart_subsidy_gdp.R` puts the US federal spending tracker and the Australian, Japanese and Korean
subsidy ledgers on one basis (`R/aus_subsidies/as_compare.R`).

## Coverage: the NEIS policy framework

- **Instruments:** every fiscal archetype in `config/industrial_policy/instruments.csv`: RD&D and demonstration,
  capital grants, FOAK support, investment and production tax credits and incentives, concessional loans, guarantees,
  public equity, procurement and offtake, contracts for difference, strategic stockpiles, export finance, supplier
  development, workforce, enabling infrastructure, public data. Only out-of-scope lines and programme administration
  are dropped.
- **Technologies and stages:** all NIPO technologies in and adjacent scope, all six stages, including deployment and
  fossil fuels.
- **Demand side:** technology purchase and deployment incentives count (US 25D and 30D / 25E / 45W credits; EV,
  home-battery, heat-pump and efficiency subsidies in `data/reference/demand_side/demand_side.csv`). Consumer
  energy-price relief (fuel and electricity price subsidies) is not a NEIS instrument and is not counted; the OECD
  Fossil Fuel Support inventory is the reference for it.
- **Assets abroad** (export finance, overseas equity) count at their subsidy value, which is small.
- **Measure:** subsidy value (grants, RD&D, tax credits, purchase incentives and paid contracts in full; loans,
  guarantees and equity at their below-market part), national government, nominal USD at annual average rates, as a
  share of nominal GDP (IMF WEO), averaged over 2021-2025 (the US tax-expenditure series starts in 2021).

## RD&D

| Country | Source | Notes |
|---|---|---|
| Australia, Korea | IEA Energy Technology RD&D Budgets, public sector, RD&D, nominal national currency (`scripts/54`) | Replaces the ledgers' own R&D and demonstration rows in totals (they stay at record level for technology detail) |
| Japan | IEA as above, plus the Green Innovation Fund | The IEA series leaves the fund out (its hydrogen line is JPY 22-28bn a year); the fund's relevant theme ceilings (JPY 1.66tn) are spread evenly over FY2021-FY2030 |
| United States | Federal R&D and demonstration obligations from the tracker | The IEA has no US data after 2015 |

RD&D sits in the "not stage-specific" panel: IEA budgets carry a technology but no supply-chain stage.

## Set-aside segments: fossil fuel producer support and non-EV vehicles and transport

Two kinds of support are shown as their own segments (any instrument except RD&D), so they are not read as clean
industrial strategy, and countries are sorted by **net** support (total excluding both):

- **Fossil fuel producer support:** support to oil, gas and coal (Pemex capital injections, Brazil's REPETRO, Trans
  Mountain, Uniper, Eskom's coal share, Argentina's gas production payments, coal-company transfers).
- **Non-EV vehicles and transport** (the `Transport (non-EV)` cells, adjacent scope): general vehicle-assembly
  programmes (South Africa's APDP and AIS, Brazil's regional automotive regime, Rota 2030 and 70% of Mover, Hyundai's
  Saudi plant) plus small rail, freight and waterway lines.

RD&D stays in the RD&D segment (IEA totals carry a small fossil share without a split). Bars that are at least a
quarter set-aside support carry their net value in the label.

## Demand side

`data/reference/demand_side/` (see its README): Japan outturns from the Cabinet Office RS review system; Korea budgets
from NABO and press reports; Australia Treasury tax-expenditure and budget estimates (Cheaper Home Batteries 2025-26 is
a forward estimate). Japan's grid-battery rows and Korea's 2019-2023 feed-in tariff are dropped in the build because
the ledgers already hold them.

## Results (2021-2025, annual average share of GDP)

| | RD&D | Grants | Tax credits | Purchase and deployment incentives | Loans and equity | Non-EV vehicles and transport | Fossil fuel producer support | Total | Net |
|---|---|---|---|---|---|---|---|---|---|
| Italy | 0.016% | 0.130% | 0.024% | 1.701% | 0.003% | 0.000% | 0.000% | 1.875% | **1.874%** |
| Germany incl. subnational (partial) | 0.063% | 0.316% | 0.000% | 0.276% | 0.002% | 0.000% | 0.033% | 0.690% | **0.657%** |
| Germany | 0.062% | 0.298% | 0.000% | 0.276% | 0.001% | 0.000% | 0.031% | 0.669% | **0.638%** |
| France | 0.083% | 0.126% | 0.026% | 0.090% | 0.000% | 0.000% | 0.000% | 0.325% | **0.325%** |
| United States incl. subnational | 0.041% | 0.097% | 0.110% | 0.050% | 0.006% | 0.002% | 0.018% | 0.325% | **0.305%** |
| United States | 0.041% | 0.088% | 0.106% | 0.048% | 0.006% | 0.002% | 0.013% | 0.305% | **0.290%** |
| Canada incl. subnational | 0.068% | 0.075% | 0.047% | 0.053% | 0.024% | 0.000% | 0.094% | 0.361% | **0.267%** |
| China incl. subnational | 0.000% | 0.069% | 0.034% | 0.151% | 0.002% | 0.013% | 0.011% | 0.281% | **0.257%** |
| Indonesia | 0.000% | 0.178% | 0.049% | 0.007% | 0.017% | 0.000% | 0.005% | 0.257% | **0.251%** |
| China | 0.000% | 0.042% | 0.019% | 0.149% | 0.002% | 0.012% | 0.010% | 0.235% | **0.212%** |
| Canada | 0.058% | 0.053% | 0.041% | 0.040% | 0.019% | 0.000% | 0.044% | 0.254% | **0.211%** |
| South Africa | 0.000% | 0.000% | 0.015% | 0.011% | 0.180% | 0.414% | 0.622% | 1.241% | **0.206%** |
| Japan | 0.084% | 0.046% | 0.000% | 0.068% | 0.000% | 0.000% | 0.001% | 0.198% | **0.197%** |
| United Kingdom | 0.049% | 0.072% | 0.000% | 0.036% | 0.000% | 0.000% | 0.000% | 0.158% | **0.158%** |
| Australia incl. subnational | 0.015% | 0.026% | 0.001% | 0.064% | 0.047% | 0.000% | 0.009% | 0.162% | **0.153%** |
| Brazil incl. subnational (partial) | 0.039% | 0.000% | 0.096% | 0.001% | 0.013% | 0.054% | 0.119% | 0.322% | **0.149%** |
| Korea | 0.035% | 0.007% | 0.002% | 0.101% | 0.000% | 0.000% | 0.000% | 0.145% | **0.145%** |
| Argentina | 0.024% | 0.043% | 0.074% | 0.001% | 0.000% | 0.000% | 0.246% | 0.387% | **0.141%** |
| Brazil | 0.039% | 0.000% | 0.087% | 0.000% | 0.013% | 0.053% | 0.118% | 0.310% | **0.139%** |
| Australia | 0.014% | 0.023% | 0.000% | 0.055% | 0.026% | 0.000% | 0.007% | 0.125% | **0.118%** |
| European Union | 0.011% | 0.068% | 0.000% | 0.021% | 0.007% | 0.000% | 0.004% | 0.110% | **0.106%** |
| India incl. subnational (partial) | 0.010% | 0.019% | 0.000% | 0.019% | 0.005% | 0.000% | 0.007% | 0.059% | **0.052%** |
| Türkiye | 0.003% | 0.009% | 0.039% | 0.000% | 0.002% | 0.000% | 0.055% | 0.107% | **0.052%** |
| India | 0.010% | 0.019% | 0.000% | 0.015% | 0.005% | 0.000% | 0.007% | 0.055% | **0.048%** |
| Mexico | 0.002% | 0.000% | 0.031% | 0.010% | 0.000% | 0.000% | 1.200% | 1.242% | **0.042%** |
| Saudi Arabia | 0.000% | 0.003% | 0.000% | 0.000% | 0.017% | 0.000% | 0.001% | 0.021% | **0.020%** |

By supply-chain stage, net (total including set-aside segments in brackets where they differ):

| | Upstream (extraction, refining) | Midstream (components, assembly, recovery) | Deployment | Not stage-specific (RD&D, cross-cutting) |
|---|---|---|---|---|
| Italy | 0.004% | 0.021% | 1.808% | 0.042% |
| Germany incl. subnational (partial) | 0.001% (0.003%) | 0.018% | 0.548% (0.580%) | 0.089% |
| Germany | 0.001% | 0.012% | 0.544% (0.575%) | 0.081% |
| France | 0.016% | 0.035% | 0.153% | 0.122% |
| United States incl. subnational | 0.004% (0.016%) | 0.024% (0.028%) | 0.208% (0.209%) | 0.070% (0.072%) |
| United States | 0.004% (0.011%) | 0.013% (0.017%) | 0.204% (0.205%) | 0.070% (0.072%) |
| Canada incl. subnational | 0.028% (0.066%) | 0.037% | 0.127% (0.183%) | 0.075% |
| China incl. subnational | 0.007% (0.013%) | 0.040% | 0.210% (0.215%) | 0.000% (0.013%) |
| Indonesia | 0.012% (0.015%) | 0.018% | 0.034% (0.036%) | 0.187% |
| China | 0.003% (0.008%) | 0.009% | 0.200% (0.205%) | 0.000% (0.012%) |
| Canada | 0.020% | 0.018% | 0.109% (0.153%) | 0.063% |
| South Africa | 0.000% | 0.000% | 0.206% (0.827%) | 0.000% (0.414%) |
| Japan | 0.002% | 0.030% | 0.071% (0.072%) | 0.094% |
| United Kingdom | 0.000% | 0.004% | 0.097% | 0.057% |
| Australia incl. subnational | 0.008% (0.015%) | 0.003% | 0.121% (0.123%) | 0.022% |
| Brazil incl. subnational (partial) | 0.000% (0.009%) | 0.004% | 0.096% (0.206%) | 0.049% (0.103%) |
| Korea | 0.001% | 0.002% | 0.108% | 0.035% |
| Argentina | 0.016% (0.037%) | 0.000% | 0.058% (0.282%) | 0.068% |
| Brazil | 0.000% (0.008%) | 0.004% | 0.092% (0.202%) | 0.042% (0.095%) |
| Australia | 0.006% (0.010%) | 0.003% | 0.091% (0.093%) | 0.019% |
| European Union | 0.001% | 0.004% | 0.082% (0.085%) | 0.020% |
| India incl. subnational (partial) | 0.000% (0.004%) | 0.000% | 0.042% (0.044%) | 0.010% |
| Türkiye | 0.003% (0.058%) | 0.000% | 0.010% | 0.038% |
| India | 0.000% (0.004%) | 0.000% | 0.038% (0.040%) | 0.010% |
| Mexico | 0.001% (1.198%) | 0.000% | 0.040% (0.043%) | 0.002% |
| Saudi Arabia | 0.000% | 0.010% | 0.009% (0.010%) | 0.000% |

## Country notes

- **United States:** obligations and Treasury tax-expenditure estimates by fiscal year (claims-based, lag production).
- **Japan:** METI economic-security certifications at their maximums, mostly not yet paid.
- **Australia:** includes CEFC's expected concessional charge on Marinus Link and the Cheaper Home Batteries forward
  estimate (both 2025).
- **Canada:** loans and equity are mostly Trans Mountain at subsidy value; EV battery production contracts at amounts paid.
- **Germany:** grants include the EEG account transfers from the federal budget (production payments); purchase
  incentives are mostly BEG building grants and the Umweltbonus.
- **France:** grants include renewable support paid from the State budget, net of the 2022-23 paybacks.
- **United Kingdom:** CfDs and the Renewables Obligation are consumer levies (not counted); NWF finance for Sizewell C is on commercial terms (0%).
  Corrected 2026-12-23 (0.130% before): 21 council grants had been counted at 5%. Warm Homes grants for FY2025-28 count in
  full in 2025, the year of allocation, like other awards; spread over the funding years the UK would be 0.148%.
- **Italy:** purchase incentives are dominated by the Superbonus and Ecobonus building tax credits (1.70% of GDP). Any bar above twice the next in its panel is drawn to 1.5x that bar and labelled "axis cut".
- **Brazil:** almost all tax expenditures (REPETRO oil and gas relief, regional income-tax relief at assumed energy
  shares, automotive regimes); BNDES loans at subsidy value. REPETRO has no figure for 2022, 2024 or 2025; filling them
  at the 2021/2023 average would add about 0.15 points.
- **Mexico:** about 97% is fossil producer support to Pemex (capital contributions at 100%, DUC tax relief, development-bank
  and P-Caps financing); everything else is about 0.04% of GDP. Fuel-price and electricity-tariff relief is consumer relief (excluded).
- **Türkiye:** tax expenditures dominate (oil and gas exploration exemptions, investment-certificate relief with assumed energy
  and mining shares, TTK coal transfers); more than half the lira rests on tax-expenditure projections, not outturn.
- **South Africa:** Eskom equity and debt relief at 100% (split 75% coal, 20% grid, 5% nuclear) and the diesel refund are
  fossil support; about 0.43% of GDP is the general automotive production programme (APDP, customs duty forgone). Thin
  ledger: no RD&D, DFI lending or grant programmes by year yet.
- **Indonesia:** biodiesel price-gap payments from the palm-oil fund dominate; fuel, LPG and electricity subsidies and
  compensation (about IDR 2,200tn) are consumer relief; tax-holiday share apportioned by project count.
- **Argentina:** gas production payments (Plan Gas.Ar, Res. 46/2017) and gas infrastructure are fossil support; CAMMESA and
  ENARSA current transfers for below-cost tariffs and imported LNG are consumer relief; the mining regime counts at 30%.
- **Saudi Arabia:** PIF stakes (Lucid, ACWA Power, Vale Base Metals) count at 0% (commercial-return mandate) and the SEC
  mudaraba conversion at its 5.2% fair-value concession; Aramco's domestic price equalisation (about SAR 160bn a year) is
  consumer relief, which is why Saudi Arabia is lowest.
- **European Union:** EU budget, EU funds and the EIB Group, as a share of EU-27 GDP; RRF energy spending in Germany,
  France and Italy is in their ledgers (recorded, not counted here), the other 24 member states' RRF energy spending is
  in the EU bar, so the EU and member-state bars add up. Uses its own Horizon rows, not the IEA European Commission series.
- **China:** central government only; NEV purchase subsidies, the purchase-tax exemption and the trade-in dominate (deployment).
  Manufacturers' central support runs through the central 60% of corporate-tax preferences (15% high-tech rate, R&D
  deduction), the VAT additional deduction and below-market equity in central SOEs (Changan, Dongfeng): midstream 0.009%.
- **China incl. subnational:** adds provincial and local support from a separate `chn_sub` ledger: grants reported by 42 listed
  manufacturers (all levels of government), the local 40% of their corporate-tax preferences and half of the VAT deduction,
  below-market equity in local SOE carmakers and CALB, local equity at a below-market element and local programmes:
  0.257% of GDP net, midstream 0.040%. CEEPR overlap USD 40.2bn vs 119.7bn (CEEPR's wider equity measure, undisclosed VAT
  deductions, unlisted firms and wind explain most of the rest).
- **United States incl. subnational:** adds state and local support from a `usa_sub` ledger (megadeal packages at award value,
  state tax expenditures incl. fossil severance incentives, Texas Chapter 313, state-funded EV rebates; federal pass-through
  and ratepayer-funded programmes excluded): 0.305% of GDP net, midstream 0.024% (federal only 0.013%).
- **Canada incl. subnational:** adds provincial support from a `can_sub` ledger (provincial shares of the battery deals,
  Investissement Québec at below-market or realised-loss ratios, Alberta TIER grants, provincial EV rebates; Alberta and BC
  fossil support: Sturgeon losses, crude-by-rail, Keystone XL, gas royalty credits): 0.267% of GDP net, fossil 0.094%,
  midstream 0.037% (federal only 0.018%).
- **Brazil incl. subnational (partial):** adds state support from a `bra_sub` ledger, but only Rio Grande do Sul publishes
  item-level ICMS breaks that could be read (São Paulo, Rio de Janeiro, Bahia and Minas Gerais are missing): 0.149% of GDP
  net against 0.139% federal, a substantial understatement; labelled partial on the chart.
- **India incl. subnational (partial):** adds a thin `ind_sub` ledger: a modelled all-India estimate of state EV road-tax
  waivers plus Delhi and Odisha EV incentives; no state payments to named plants were disclosed: 0.052% of GDP net against
  0.048% Union only; labelled partial. State tariff subsidies to DISCOMs (about 77 times larger) are consumer relief.
- **Germany incl. subnational (partial):** adds a `deu_sub` ledger: the Länder 30% of IPCEI awards, Land co-funding of the
  steel projects, Schleswig-Holstein's half of the Northvolt bond loss (the federal ledger now carries the Bund half), Länder
  awards of EUR 10m+ and main storage and charging programmes: 0.657% of GDP net against 0.638% federal; smaller Länder
  schemes are incomplete.
- **Australia incl. subnational:** adds an `aus_sub` ledger: state energy-company capital at below-market ratios (CopperString,
  Collie battery, NSW Transmission Acceleration Facility, Queensland generators, SEC Victoria, Marinus Link), Victoria Solar
  Homes, state hydrogen and minerals funds, SA's Whyalla share: 0.153% of GDP net against 0.118% federal.
- **India:** Union budget cash only (fiscal years dated at 31 March); manufacturing PLI and green-hydrogen awards had
  paid little by end-2025, so their ceilings are not counted; no tax expenditures extracted yet (tax-credit segment empty).
- **Grant valuation corrected 2026-12-23:** besides the UK, five grants had taken a loan or equity ratio because the ratio
  overrides also match recipient and project names: Scout Motors (South Carolina, +USD 665m in 2024 dollars), Griffin Coal
  (Western Australia, +104m, fossil), a Northvolt Poland Innovation Fund grant (EU, +63m), Port Bonython (South Australia,
  +2m) and Lithion (Quebec, +1m). They now count in full; no net total moves at three decimals.
- Ledger docs: `docs/<aus|jpn|kor|can|deu|fra|gbr|ita|bra|ind|mex|tur|zaf|idn|arg|sau|eu|chn|usa-sub|can-sub|bra-sub|ind-sub|deu-sub|aus-sub>-subsidy-ledger-methodology.md`.

## Quality checks (outputs in `data/processed/subsidy_comparison/`)

- **CEEPR RC-2026-10** (`qc_ceepr_overlap.csv`), on the overlap only (battery, EV, rare-earth and wind
  manufacturing, 2018-2025): Australia's rare earths USD 95m vs CEEPR's 91m; all four groups USD 167m vs about 135m
  implied. US: USD 15.8bn from the tracker vs CEEPR's 26.7bn; the tracker uses Treasury's claims-based tax-expenditure
  estimates by fiscal year, CEEPR estimates credits from production.
- **OECD GBARD energy R&D budgets** (`qc_rdd_vs_gbard.csv`): GBARD runs well above the IEA series for Japan
  (JPY 0.5-1.4tn vs 0.31-0.41tn) and Korea (KRW 1.5-1.8tn vs 0.8-0.9tn). GBARD's energy objective is wider (it includes
  energy-related science and, for Japan, fund allocations) and has no demonstration; the IEA is the energy-technology
  definition. Read the RD&D segment as a lower bound for Japan and Korea.
- **OECD QuIS** (grants and tax expenditures by programme, 2019-2023): Korea only among our four countries; it corrected
  Korea's 2021 investment tax credit (KRW 1.30tn, not 0.60tn) and added the legacy renewable feed-in tariff.
- **OECD Fossil Fuel Support inventory** (AUS, JPN, KOR; the US is not reported): line-by-line check of fossil producer
  measures (Australia's refinery upgrades and fuel stocks; Japan's JOGMEC capital contributions and stockpiling).

- **GTA NIPO** (`scripts/55_nipo_subsidy_crosscheck.R --country <iso>`, newest NIPO workbook in data/raw): national and
  national-financial-institution subsidy entries (Türkiye is "Türkiye" in the workbook) flagged energy, low-carbon or minerals, 2018-2025, matched to the ledger
  by beneficiary firm or distinctive title words; unmatched entries with a reported size are the review list
  (`nipo_check_<iso>.csv`).

## Run

Exchange rates come from FRED (H.10 or OECD MEI). When FRED blocks scripted downloads (bot challenge), the build stops on
an HTML file: Saudi Arabia uses the 3.75 peg and Argentina the World Bank official rate (PA.NUS.FCRF), written in FRED's
layout to `data/raw/<iso>_subsidies/fred_<series>.csv` (see the two ledger docs).

```
Rscript scripts/54_extract_iea_rdd_lcu.R      # OPSI_IEA_RDD=<path to RDDPUBLIC.zip or .csv>
Rscript scripts/53_chart_subsidy_gdp.R        # OPSI_FS_OUT_DIR=<US tracker outputs>
```
