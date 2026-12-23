# Research findings: Five Moments That Defined Energy Industrial Strategy in 2026 — And Five Tests for 2027

NEIS Center, data run 2–3 December 2026. Every number below is traceable to a chart's data file
(`figures/<family>/data/<id>.csv`), a processed table (`data/processed/<family>/`) or the source register
(`data/sources.csv`). Family-level detail, including all sensitivity checks, is in `notes/<family>.md`, compiled into
`chart_catalog.md` and `methodology.md`.

## 1. Executive summary

2026 was a year in which the *physical* foundations of the energy-industrial economy mattered more than ever — but the
data tell a more nuanced story than the article's five hypotheses.

- **Hormuz did not produce a global electrification shock.** Brent rose from a $67/bbl pre-war average to a $124
  monthly peak (daily high $138 on 7 April). EV shares kept rising almost everywhere, but the *global* rate of increase
  barely changed (+0.3 percentage points of acceleration in the year-on-year share gain). The response was
  concentrated in a handful of import-dependent markets supplied by cheap Chinese EVs (Australia, Vietnam, Korea,
  Japan), and exposure to Gulf oil does not predict which countries accelerated. What *is* new relative to 2022: EV
  share growth sped up after this shock, where it slowed after the last one.
- **AI's money layers have outrun its electricity layer, but national supply has kept pace so far.** Hyperscaler capex
  is 4x its 2022 level and US data-centre construction 7x, against +6% for US electricity sales. Yet in like units,
  US generation grew several times faster than data-centre demand in 2023–25. The strain is regional (the Mid-Atlantic/PJM)
  and in firm capacity, which *fell* while batteries tripled — and in projections, where LBNL's central data-centre
  path to 2030 equals the IEA's forecast for all US demand growth.
- **China is building the electricity economy; the rich world plateaued.** China added a net 1,474 GW of generating
  capacity in 2021–25 (11.5x the US) and electricity is now 29% of its final energy (US and EU 22%). Among economies
  with comparable price data, US industrial power is the cheapest ($81/MWh vs EU $181) — but US gas is cheaper still,
  so US industry is *de*-electrifying. Abundance and affordability are only weakly correlated.
- **The new cooperation architecture is mostly paper, and US hub-and-spoke.** 76 verified international agreements in
  2026; only 30% have moved past signature. Of $940bn in headline investment pledges, $14.9bn of finance has actually
  been signed ($4.9bn excluding the domestic Project Vault loan), and the largest delivered items are gas plants for
  data centres. Conventional FTAs are flat; growth is in minerals frameworks, sector compacts and managed trade.
- **Strong industrial policy and big budgets go together — and 2026's strategies have not yet become instruments.**
  Across 126 country-technology pairs, NEIS policy strength and central-government spending correlate at r = 0.61
  (spending is not part of the score). The US leads on both. China is the big-spend, low-strength exception by design
  of the index (its mature industries have little need). The year's headline strategies (Japan's Growth Strategy,
  K-GX, China's 15th FYP, the EU Industrial Accelerator Act proposal, BAAJA) are strategies, proposals or bills awaiting
  signature, so measured strength barely moved in 2026.

**Recommended publication charts** (one per family, chosen on empirical results):

| Family | Chart | Why |
|---|---|---|
| 1 Hormuz | `01B_hormuz_country_acceleration` | The most direct, seasonality-robust test; shows both the winners and the flat global picture. Alt: `01D_hormuz_crisis_comparison` (2022 vs 2026). |
| 2 AI | `02A_ai_common_index` | The gap between money and electricity is robust to base period and deflation. Pair it in the text with `02D_ai_regional_balance` so readers do not infer a national shortage. |
| 3 Abundance | `03C_capacity_additions` | Absolute and relative build-out in one card; storage shown separately. Alt: `03A_electricity_divergence`. |
| 4 Cooperation | `04D_announcement_to_delivery` | "Trillion-dollar pledges, billion-dollar delivery" does not depend on the agreement census being complete. |
| 5 Industrial policy | `05B_policy_strength_spending_matrix` | First joint view of NEIS design strength and subsidy value by technology. |

## 2. The five most compelling empirical findings

1. **Pledged $940bn, signed $14.9bn.** Headline 2026 investment pledges (US–Japan $550bn, US–Korea $350bn, Quad $20bn,
   Project Vault $12bn, US–Australia $8.5bn) total $940bn; $140bn has been assigned to named projects and $14.9bn of
   finance signed — only $4.9bn outside the domestic EXIM Project Vault loan. The first delivered projects are mostly
   gas generation for data centres (US–Japan batches; a 6.5 GW US–Korea gas plant). Clean-industrial delivery is
   concentrated in Australian minerals (Arafura Nolans FID, Alcoa–Sojitz gallium), Rincon lithium, India's Khavda HVDC
   line and the EU–Egypt grid loan. *(04D; `data/processed/04_trade/finance_ladder.csv`, `delivery_evidence.csv`.)*
2. **China added 1,474 GW of generating capacity in four years** — 11.5x the US (128 GW) and 2.3x the other nine
   economies in the chart combined — expanding its system by 65% (Brazil +35%, India +28%, EU +26%, US +11%,
   Japan +4%). It also reached 136 GW of new-type storage (US utility-scale 43 GW). Generation per person in China rose
   7x since 2000 and passed the EU in 2022. *(03C, 03A; Ember Yearly Electricity Data Dec 2026; NEA; EIA-860M.)*
3. **US data centres vs US supply, like for like:** data-centre use +70 TWh (IEA estimate) against total demand
   +259 TWh and generation +266 TWh in 2023–25 (solar +150, coal +62, wind +43); a record 57 GW of capacity entered
   service in 2025. But dispatchable capacity fell from 927 to 908 GW (end-2021 to 2026Q3) while batteries rose from 28
   to 79 GW, and in the Mid-Atlantic demand grew 63 TWh against 55 TWh of in-region generation. Data-centre
   construction jumped from $73bn to $105bn (SAAR) between June and October 2026 — new load arriving in 2027–28.
   *(02D, 02A; EIA-860M, EIA-930, Census VIP, IEA.)*
4. **Hormuz moved some markets, not the world.** Acceleration in the year-on-year EV-share gain, six months after vs six
   months before 28 February: Australia +12.0 pp, Vietnam +8.1, Brazil +5.9, Korea +4.4, UK +2.7, Japan +1.7 (its share
   doubled to 6.2%); World +0.3, World excl. China +0.8, EU +0.3, US −0.1; reversals in Türkiye (−7.9), Thailand (−6.6)
   and Indonesia (−5.4). Outside China, EV sales rose 29% in Mar–Oct 2026 against 3% for all cars. Where EV sales grew
   fastest, Chinese EV exports to that market grew fastest too (rank correlation 0.63, n = 24). *(01B, 01C; Ember
   Monthly EV Sales; Ember China Cleantech Exports.)*
5. **Policy design follows money and existing capability.** NEIS policy strength and central-government subsidy value
   correlate at r = 0.61 across 126 country-technology pairs (0.42–0.67 across every variant, including a money-free
   strength rerun). The US has the highest mean strength (38 vs France 25, India 24, Korea and Germany 20, Japan 19) and
   ~40% of measured spending ($58bn a year of ~$145bn, 2021–25, 2024 USD). Strength also tracks existing capability
   (r = 0.52) far more than industrial opportunity (0.24), and is strongest at deployment (mean 24) and weakest in
   extraction (9) and recycling (4). *(05B, 05C, 05D, 05F; NEIS IPS 0.9.0; NEIS subsidy-value ledgers.)*

## 3. Findings that surprised us

- **China's EV share surge is a combustion collapse.** China's EV share jumped from 45% (Feb) to 68% (Oct) while its EV
  *sales* fell 10% (Mar–Oct, YoY): combustion sales fell 23% after the purchase-tax change. It is not a Hormuz response.
- **China's EV export boom predates the war.** EV-car export growth was +94% YoY in Sep 2025–Feb 2026 and +81% after;
  battery (+31% → +43%) and heat-pump (+34% → +58%) exports did accelerate. Solar exports were flat apart from a March
  spike before the 1 April VAT-rebate cut.
- **Coal was the second-largest source of new US generation in 2023–25** (+62 TWh), from existing plants.
- **AI is not (yet) a broad US industrial-investment cycle.** Construction of computer/electronics plants peaked in
  2024Q3 (index 294, 2022 = 100) and is now 123; all manufacturing construction fell from 200 to 135; North American
  chip-equipment billings fell in 2025 while Taiwan's nearly doubled. Korea's tech equities (index 584) far outran its
  flat electricity demand.
- **The US is de-electrifying its industry despite the cheapest power.** US industrial electricity costs 5.2x gas per
  kWh (EU 2.6x) — the least electrification-friendly ratio of 26 economies — and US industry's electricity share fell
  from 29.6% to 26.1% (2000–24).
- **Korea built more supply but got dearer power** (generation per person 10.7 → 12.1 MWh, 2015–24; real industrial
  price +32%).
- **EU capacity rose 26% while EU generation fell 78 TWh** (2021–25).
- **Countries spread policy design evenly but concentrate money.** Strength HHI is 0.15–0.28 across countries;
  spending HHI is 0.19–0.62 (China 0.62, nearly all EVs).

## 4. Evidence that challenges the original hypotheses

| Article hypothesis | What the data show |
|---|---|
| An oil shock with competitive electrification technologies produces a different response (Moment 1) | **Partly supported.** EV-share growth sped up after 2026 (World excl. China +0.8 pp; EU big four +1.6) where it slowed after 2022 (−1.9; −6.7). But the global acceleration is small (+0.3 to +1.4 pp across windows), oil/Hormuz exposure does not predict the response (Spearman −0.07 to +0.22 across 4 × 5 specifications), and policy changes (US credit expiry, China purchase tax, Korea subsidy) explain several big movers. |
| The physical foundations of AI are not keeping up (Moment 2) | **Not supported nationally, so far.** National energy supply outgrew data-centre demand; the constraint is regional (PJM), in firm capacity and in projected 2027–30 load. Valuations outrunning capacity is not evidence of shortage. |
| Electricity abundance underpins competitiveness, and economies diverge into abundant/cheap vs scarce/expensive (Moment 3) | **Divergence in quantity is real (China, India); the abundance–price link is weak** (Spearman −0.28; ~0 for supply growth). The cheapest-power economy (US) is not electrifying because gas is cheaper. Low per-capita use in the EU/Japan reflects efficiency and structure, not scarcity. BAAJA targets build rates (permitting, transmission, interconnection), not prices. |
| A new international industrial architecture is emerging beneath the trade war (Moment 4) | **Overstated.** The 2026 network is US hub-and-spoke (US in 47 of 76 agreements), mostly signed frameworks; delivery is small and gas-heavy. China cut a separate set (managed trade with US/Canada/EU, ACFTA 3.0, zero tariffs for 53 African countries). Coverage bias: the curated census under-captures China-led, Gulf and South-South deals. |
| Strong policy design and big budgets rarely coincide; 2026 strategies changed the picture (Moment 5) | **Opposite.** They coincide (r = 0.61), led by the US. 2026's strategies are not yet binding instruments; on the record, 2026 moved strength by +0.27 points on average (largest US +1.3). |

## 5. Analytical summary by chart family

### 1. Hormuz and the electrification response (13 charts)
The shock was bigger than 2022's in oil (Brent peak index 193 vs 152, indexed to the three pre-onset months) and gas.
Electrification indicators kept rising and the 2026 response compares favourably with 2022, but gains were
concentrated in markets with fast-falling Chinese EV prices and new model availability (Australia, Vietnam, Brazil,
Korea, Japan); the world rate barely moved. No exposure–response gradient exists in any specification. Chinese
manufacturers captured the incremental demand wherever there was no tariff wall. Comparable monthly solar, storage and
heat-pump installation data do not exist across countries; Chinese export values are used and labelled as shipments.

### 2. The financial and physical economies of AI (12 charts)
Since 2022: data-centre construction index 711, SOX 410, hyperscaler capex 407 ($151bn → $615bn T4Q), S&P 500 186,
chip-equipment billings 137, Virginia commercial electricity sales 130, US generating capacity 114, US electricity sales
106. The base period reorders the leaders but not the gap. Like-for-like, national supply kept pace; regional (PJM,
Northwest, California) and firm-capacity strains are the real constraint, and LBNL's central 2030 path (+413 TWh) would
match IEA's forecast of all US demand growth (+426 TWh). Developers report 92.6 GW planned for 2027 (53% under
construction). Links to NEIS work: grid equipment (electric-power construction index 160, record peak load), firm
supply (dispatchable capacity falling), storage, and the fab build-out shifting to Taiwan and Korea.

### 3. Electricity abundance and national competitiveness (15 charts)
China is the only large economy where generation per person, electrification and industrial electricity use all rose
steeply together; India is rising from a low base. The US, EU and Japan are flat on supply per person. Real industrial
prices rose since 2017–19 in the EU (+30%), Japan (+25%) and Korea (+46%) and fell slightly in the US. China, India,
Australia and Canada have no comparable official industrial price series (shown as missing). Industrial electricity
tracks manufacturing growth (Spearman 0.74, 2015–24) but less than in 2005–15 (0.86). BAAJA passed the Senate 62–33
(19 Nov) and the House 249–176 (1 Dec) and awaits signature; it addresses the US build-rate constraints the data
identify (interconnection, transmission, permitting) but not industrial electricity prices or the gas–electricity
price ratio.

### 4. International industrial cooperation (11 charts + database)
77 verified records (76 international): 33 critical-minerals agreements, 11 sector compacts, 9 economic-security
partnerships, 8 managed-trade deals, 7 FTAs, 4 public-finance/offtake and 4 strategic-investment arrangements. Status:
12 announced, 2 negotiating, 39 signed, 17 implementing, 6 with projects financed or built. Critical minerals is the
largest and least delivered category (18% implementing); nuclear (5 of 10) and grid (2 of 2) deliver more per
agreement; managed trade is implemented fastest but purchase pledges lag (US–China soybeans 10.2 Mt by late September
vs a 25 Mt/yr pledge). WTO RTAs entering into force are flat (7 in 2026). 12 candidate agreements (including "AZEC 2.0",
China–GCC FTA) could not be verified and are excluded.

### 5. Industrial policy strength, spending and prioritization (30 charts)
Uses the NEIS Industrial Policy Strength module (0.9.0, 670 records, 19 country sets) and the NEIS subsidy-value
ledgers (CEEPR method, central government, 2021–25, 2024 USD). The baseline rerun reproduces production scores exactly.
Spending and strength coincide (r = 0.61); no pair has strength ≥ 35 with bottom-third spending, while 19 pairs pair
top-third spending with strength < 20 (China solar, wind, EVs; hydrogen in the US, Germany, France, Italy). Of 263 high-need
cells, only 7 have strong policy. Mean pairwise similarity of technology priorities is 0.47 (Japan 0.30 and Italy 0.37
are the outliers): countries pursue similar sectors, which is descriptive, not evidence of waste. The 2025→2026
comparison is an additions-only reconstruction (458 of 670 records undated) and should be published only with that
caveat.

## 6. Five evidence-based tests for 2027

1. **Does electrification stick when oil falls back?** Watch whether Australia, Vietnam, Korea and Japan keep gaining EV
   share as Brent returns toward $80–100, and whether China's domestic EV volume recovers. Metric: YoY EV-share change
   by market (Ember monthly), 01B rerun with 2027 windows.
2. **Does the 2026 data-centre construction wave arrive as load, and is it met with firm supply?** Data-centre
   construction rose to $105bn SAAR in October 2026. Watch Virginia/Texas/Ohio commercial sales, PJM and ERCOT peaks,
   and how much of the 92.6 GW planned for 2027 (53% under construction) is built — and how much is firm.
3. **Does BAAJA change the US build rate?** If signed, watch interconnection queue times, transmission miles approved
   and annual capacity additions vs the record 57 GW of 2025 — and whether anything moves the 5x electricity-to-gas
   price ratio that keeps US industry on gas.
4. **Do the pledges become projects?** Track the US–Japan $550bn and US–Korea $350bn packages from $140bn "selected" to
   signed finance, the share that is gas vs clean industry, whether the ATCM concludes as a plurilateral minerals club
   with price floors, and whether Chinese purchase pledges are met.
5. **Do 2026's strategies become binding instruments?** Japan's Growth Strategy (funding from the FY2027 budget), K-GX,
   China's 15th FYP implementation rules, the EU Industrial Accelerator Act and BAAJA. Rerun the IPS module on a
   December 2027 record cut-off with the same methodology and see whether strength moves — especially upstream
   (refining) and recycling, where it is thinnest.

## 7. Outstanding data gaps and research priorities

- **Prices:** no free daily TTF/JKM; no comparable official industrial electricity prices for China, India, Australia,
  Canada (IEA Energy Prices is paywalled); Japan's monthly regulator workbooks sit behind bot challenges.
- **Deployment:** no comparable monthly solar, storage or heat-pump installations across countries; brand-level EV sales
  by market (to measure Chinese brands' share directly); Philippines and Gulf EV data.
- **AI:** no AI-specific capex split; data-centre electricity is modelled, not metered; no accredited (ELCC) capacity by
  region; TSMC quarterly capex not in XBRL; SEMI 2026Q3 due in December.
- **Cooperation:** no complete census of 2026 agreements (China MOFCOM, Gulf and African sources are thin); several
  packages disclose only headline amounts.
- **Industrial policy:** IPS records need a 2026 refresh (China's 2026 export-rebate cut, India's Budget 2026–27 and
  ALMM List-II, Brazil Law 15.506, Canada's Strong Fund, Indonesia's nickel quota, the 2026 strategies); no EU-level IPS
  set; no Russian ledger; Chinese provincial and state-bank support are outside the ledgers; 458 of 670 IPS records are
  undated and no vintaged IPS snapshots exist (needed for a true year-on-year comparison in 2027).
- **Upstream data issue found:** the Italy subsidy ledger files the entire Superbonus (~EUR 166bn) as Solar |
  Deployment; this project reclassifies it as buildings efficiency (the original values are kept in `*_as_filed`
  columns). It should be fixed in the ledger itself.
