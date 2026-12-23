# Chart family 5: Industrial policy strength, spending and strategic prioritisation

Research question: which governments combine well-designed industrial policy with money, where do their policy bets
sit across technologies and supply-chain stages, and how much did 2026 change the picture? Data run 2026-12-02 on
the NEIS Industrial Policy Strength (IPS) module, methodology 0.9.0 (records to 30 Nov 2026), the NEIS
subsidy-value ledgers (CEEPR method) and the AIB Explorer strategic-position table. 2026 policy events were
web-verified on 2026-12-01/02 (section 4.3).

All charts are in `figures/05_industrial_policy/{white,blue}/<id>.{png,svg}` (plus a .pdf of the white version),
with data in `figures/05_industrial_policy/data/<id>.csv` and metadata in `figures/05_industrial_policy/meta/<id>.json`.
Processed tables are in `data/processed/05_industrial_policy/`.

## 1. Executive summary

- **The US leads on both axes.** It has the highest mean strength across seven clean technologies (38, against
  France 25, India 24, Korea 20, Germany 20 and Japan 19). It also has the largest spending, $58bn a year in
  2021-25 (2024 USD), or about 40% of the measured total of about $145bn. US EVs (50), batteries (48), solar (43) and
  grid (42) are four of the five strongest country-technology pairs. The fifth is France batteries (43).
- **China is the big-spend, low-strength exception.** It spends $37bn a year at central level, of which $28.5bn
  goes to EVs, mostly deployment. Its mean strength is 14. This is by design of the index: China's leading, mature
  industries have little import need, and deployment subsidies to mature sectors earn little fit.
- **Spending and strength are positively related.** Spearman r = 0.61 across 126 country-technology pairs. The
  sign holds in every variant (r 0.42-0.67): per cent of GDP, per $100 of trade, deployment-only, producing-stage-only,
  excluding RD&D, need-weighted strength, and strength with all money-based evidence removed. **No pair** combines
  strength 35+ with bottom-third spending. 19 pairs have top-third spending and strength below 20, among them China
  solar, wind and EVs, hydrogen in the US, Germany, France and Italy, and Italian grid.
- **Policy is strongest at deployment and thin upstream and in recycling.** Mean strength by stage across 8 clean
  technologies and 19 countries: Extraction 9, Refining 12, Components 15, Assembly 17, Deployment 24, Recovery 4.
  Deployment carries the largest share of strength in most countries: 49% in Argentina, against 21% in the US.
- **Almost no high-need cell gets strong policy.** Of 263 high-need cells (AIB need ≥ 0.67), 256 sit below
  strength 60 and only 7 are "supported priorities". 9 low-need cells score 60+.
- **Policy reinforces capability that already exists.** Within-sample competitive-position rank and strength
  correlate at r = 0.52 across 133 pairs (0.65 on the AIB global percentile). 39 pairs are above both medians, and
  19 pairs have above-mean strength with below-median capability.
- **On the record, 2026 barely moved strength.** 23 of 670 records are dated between Dec 2025 and Dec 2026.
  37 of 1,254 country-technology-stage cells move by a point or more. The largest country gains are US +1.3,
  Italy +0.9, France +0.9 and Mexico +0.8. The year's headline strategies (Japan's Growth Strategy, Korea's K-GX,
  China's 15th Five-Year Plan, the EU Industrial Accelerator Act proposal) are **not yet in the records**.
- **Recommended chart: 05B_policy_strength_spending_matrix**, the spec's primary chart, which shows both findings on
  one page.

## 2. Analytical summary and hypothesis challenges

- **"Strong design and big budgets rarely coincide" is wrong for this sample.** The draft framing expected a
  disconnect. The data show the opposite at country level: the US dominates both, and the countries with deep
  records and big budgets (US, France, Germany, Japan) also score higher. Two caveats keep this from being a
  "money buys good policy" story:
  - Spending does **not** enter strength. Dollars reach the score only through 20 of 670 records' materiality
    evidence. Removing that evidence moves cell strength by 0.05 points on average and the correlation by
    less than 0.001.
  - Much of the relationship is breadth. Countries with many instruments have both more spending lines and more
    covered constraints. The strength/spending ratio is **not** cost-effectiveness and is not shown as such.
- **China's position is a feature of the index, not a measurement failure.** IPS asks whether policy covers the
  binding constraints of the cells that need it. China's mature, export-leading industries have little need, so
  large deployment subsidies score low. Readers must not take low strength as "weak China policy". The 05B title
  and notes say so.
- **2026 was a year of strategies, not instruments.** Most 2026 headlines are adopted strategies or proposals:
  Japan's Growth Strategy (¥370tn+ public-private target by FY2040, funding from the FY2027 budget), K-GX
  (KRW 1,000tn of targets), the EU IAA proposal (March 2026), the US BAAJA (passed both chambers, awaiting
  signature) and Korea's proposed production tax credit. The IPS caps announcement-only measures at 40 and the
  records do not yet hold most of them, so 2026 shows up as almost no change. That is the honest result, not a
  bug. The binding instruments of 2026 that **are** in the records explain the movement: US FEOC rules, Section 232
  aluminium, the FCC inverter listing, CBAM going definitive, NZIA resilience criteria and Mexico's tariff increases.
- **Enacted-only barely matters.** Dropping announced, signed and proposed records lowers country means by 0.4
  points on average; the US loses most (3.4 points). The rank correlation with the published scores is 0.99.
- **Priorities are similar, but less than the headlines suggest.** The mean centred similarity of technology
  profiles is 0.47 (0.86 uncentred, which is inflated because everyone scores something everywhere). Batteries and
  EVs are above the country's own average almost everywhere and hydrogen below it. Japan (0.30 average similarity
  with the other major economies) and Italy (0.37) are the outliers: Japan is low on solar (0.3x its own average),
  Italy low on nuclear (0.1x).
- **Countries spread design widely but concentrate money.** Strength HHI ranges from 0.15 to 0.28 (3.6-6.5
  effective technologies). Spending HHI ranges from 0.19 to 0.62: China 0.62 (EVs), South Africa 0.54 and Brazil 0.48.

## 3. Chart catalogue

Common fields for all 5B-5G charts:
- **Data quality:** medium. The datasets are validated NEIS datasets, but the IPS judgements outside the US pilot
  are draft and unreviewed, and record depth is uneven (US 123 records; others 10-55).
- **2026 link:** Moment 5, the 2026 wave of industrial strategies.

### 05B_policy_strength_spending_matrix (primary) - RECOMMENDED

- **What it shows:** 20 rows by 8 technologies.
  - Rows: the US, China, the EU (EU-level spending only), Germany, France and Italy (indented, with EU-wide
    instruments in their scores), the other G20 members with an IPS set, and Russia.
  - Columns: batteries, solar, grid, nuclear, critical minerals, wind, EVs and hydrogen.
  - Tile colour shows strength (0-60+). The orange bubble's **area** shows spending, as 2021-25 average 2024 USD a
    year.
  - Distinct glyphs mark: "0" for no measurable spending; a bold "0" with an outlined tile for strength 40+ with
    zero spending (no such pair occurs); "?" for spending unknown (Russia, no ledger); and a grey tile for no
    strength score (the EU row).
- **Why it matters:** it separates how well instruments fit binding constraints from how much money is spent, in one
  picture.
- **Finding:** the US is dark and large across the board. China's large EV, solar and wind bubbles sit on
  pale tiles. EU-level money is mainly grid, solar and wind. Spearman r = 0.61.
- **2027 question:** will the 2026 strategies (Japan's Growth Strategy, K-GX, EU IAA) gain funded, operational
  instruments that move strength?
- **Originality:** high. It is the first joint view of NEIS design strength and CEEPR-basis subsidy value at
  technology level.
- **Suitability:** medium-high. It is dense but legible, and the glyph key is essential.
- **Limitations:**
  - Spending covers 2021-25, while strength is a Dec 2026 snapshot. US 2025 includes credits since curtailed by
    OBBBA.
  - Central government only; China excludes provincial support.
  - Critical minerals re-cuts battery, EV and wind minerals stages and is not additive.
  - Italy's Superbonus is moved out of solar (section 5).
- **Headline:** "The US pairs big budgets with strong design; China spends where the index sees little need".
- **Subtitle:** Industrial policy strength (colour) and central-government spending (bubble area), by country and
  technology.

### 05B_..._pctgdp, 05B_..._per_trade, 05B_..._analytical (variants)

- **What they show:**
  - pctgdp: the same matrix with bubbles as a share of GDP.
  - per_trade: manufacturing-stage support per $100 of the country's trade in the technology (exports plus
    imports, AIB trade benchmark).
  - analytical: all 11 technologies, including gas, oil and coal.
- **Finding:**
  - Relative to GDP, China EVs (0.15%), South Africa grid, and Germany solar and wind stand out.
  - Per $100 of trade, manufacturing support is thin almost everywhere. The highest ratios are on tiny trade
    bases (Argentina batteries and minerals).
  - Fossil producer support is large where strength is low; Mexico oil is $20.4bn a year.
- **Limitations:** per-trade is defensible only for producing stages and is noisy on small bases. For the
  analytical variant, fossil strength is scored but fossil ledger coverage is uneven.
- **Headlines:**
  - pctgdp: "Relative to GDP, smaller economies' budgets come into view".
  - per_trade: "Per dollar of trade, manufacturing support is thin almost everywhere".
  - analytical: "All 11 technologies, including fossil fuels".

### 05C_spending_vs_strength (alternative) and variants _pctgdp, _per_trade, _by_tech, _by_country, _money_free

- **What it shows:** each country-technology pair (7 clean technologies, 18 countries with a ledger) plotted with
  spending on a log x-axis and strength on y. A grey strip marks zero spending. Colour picks out the US, China,
  EU members, Japan, Korea, India and Australia.
- **Finding:** Spearman r = 0.61 (n = 126).
  - By technology: hydrogen 0.84, nuclear 0.74, EVs 0.72, batteries 0.67, solar 0.61, grid 0.49 and wind 0.28.
  - Within countries (n = 7 each, noisy): US 0.86, UK and Canada 0.82, and Japan 0.68; Korea -0.29.
  - Money-free strength gives r = 0.61, and per cent of GDP gives r = 0.50.
  - Divergent pairs are listed in `data/processed/05_industrial_policy/divergence_pairs.csv`.
- **2027 question:** does China's spending shift upstream (refining, recovery) where the index sees need?
- **Originality:** medium-high. **Suitability:** high for analysts and medium for general readers.
- **Limitations:** the cross-section mixes deployment and manufacturing money; within-country correlations rest
  on 7 points each.
- **Headline:** "Where governments spend more, policy design also tends to score higher".

### 05D_policy_bets_heatmap, 05D_priority_tech_stages, 05D_stage_heatmap_{batteries,solar,electric_grid,nuclear,critical_minerals}, 05D_relative_prioritisation, 05D_stage_focus

- **What they show:**
  - bets: country by technology mean strength.
  - priority_tech_stages: strength by stage for five priority technologies (faceted).
  - stage_heatmap_*: country by stage for each priority technology.
  - relative_prioritisation: each technology's strength as a multiple of the country's own mean.
  - stage_focus: each stage's share of the country's total strength.
- **Finding:**
  - The US scores highest in seven of eight technologies.
  - Technology means: batteries 22, EVs 21, critical minerals 17, wind and solar 16, grid 13, nuclear 10 and
    hydrogen 7.
  - Stage means: 9, 12, 15, 17, 24 and 4, from Extraction to Recovery.
  - Strongest cells: US battery assembly 81, US solar components 78, US solar assembly 71, India solar assembly 69,
    US grid refining 65, US minerals refining 57, Japan battery refining 55 and UK nuclear deployment 51.
  - Relative favourites (strength ≥ 10): Mexico EVs 2.7x, Russia nuclear 2.6x, Saudi grid 2.3x, South Africa wind
    2.0x, and Germany and Korea batteries 1.8x.
- **Why it matters:** it shows where states are actually betting and the thin upstream and recycling coverage.
- **2027 question:** do the 2026 minerals frameworks (Family 4) translate into refining-stage instruments?
- **Originality:** high. **Suitability:** high for priority_tech_stages and bets; the per-technology heatmaps are
  supporting.
- **Limitations:** stage-level scores rest on few records outside the US; "0" means no records, not proven absence.
- **Headlines:**
  - bets: "The US scores highest in seven of eight technologies, on the deepest record set".
  - priority_tech_stages: "Policy is strongest at deployment and thinnest upstream and in recycling".
  - relative_prioritisation: "Relative to their own average, countries do pick favourites".
  - stage_focus: "Deployment carries the largest share of policy strength in most countries".

### 05E_strength_change_2025_2026, 05E_strength_change_heatmap, 05E_enacted_vs_all_records

- **What they show:** strength recomputed with the IPS engine on records dated up to 1 Dec 2025 and up to
  1 Dec 2026 (record date = the later of announcement and implementation date; undated records count in both).
  The change chart shows country means; the heatmap shows the largest cell moves; the enacted chart shows
  published scores against enacted-only records.
- **Finding:**
  - 23 records are dated in the window; 37 cells move by 1+ point; the mean country change is 0.27.
  - Largest cell moves: Mexico EV assembly +19.3, US grid assembly +13.3 and Korea oil extraction +12.1.
  - Non-enacted records add 3.4 points to the US, 1.3 to Korea and 1.2 to France.
- **2027 question:** which 2026 strategies have become binding instruments by Dec 2027?
- **Data quality:** low-medium as a time series.
- **Suitability:** medium. Publish only with the additions-only caveat.
- **Limitations:**
  - **This is an additions-only reconstruction, not a vintage comparison.** The records were compiled in Nov 2026
    with expired or removed measures screened out. Measures that lapsed in 2026 (for example US credits ended
    by OBBBA) never enter the 2025 state.
  - 458 of 670 records are undated.
  - Fiscal change is not charted, because 2026 ledger years are partial.
- **Headline:** "On the record, 2026 barely moved policy strength".

### 05F_capability_vs_strength (+ _analytical), 05F_need_vs_strength, 05F_opportunity_vs_strength

- **What they show:**
  - capability: country-technology pairs, AIB competitive-position rank within the 19 countries (x) against
    strength (y).
  - analytical: cells by AIB strategic choice.
  - need: need (AIB, 0-1) against strength, with IPS policy-gap quadrants (need 0.67, strength 60).
  - opportunity: industrial opportunity against strength.
- **Finding:**
  - Capability: r = 0.52 for pairs and 0.38 for cells (n = 532).
  - Mean strength by AIB choice: preserve 29.6, secure 23.6, catch-up 21.7, partner 15.5 and watch 9.6.
  - Need: of 263 high-need cells, 256 are major policy gaps and 7 are supported priorities; 9 cells are possible
    over-support.
  - Opportunity: r = 0.24.
- **2027 question:** do catch-up cells (high need, low capability) gain strength, or does policy keep following
  incumbency?
- **Originality:** high. **Suitability:** high for need_vs_strength, which needs the note that 60 is a high bar.
- **Limitations:**
  - The global AIB percentile puts every G20 economy in the top quartile, so the within-sample rank is primary
    (the global percentile is reported as a sensitivity).
  - "Major gap" depends on the IPS threshold of 60, which few cells reach anywhere.
- **Headlines:**
  - capability: "Policy strength mostly reinforces capability that already exists".
  - need: "Almost every high-need cell falls short of strong policy".
  - opportunity: "Policy strength tracks industrial opportunity only weakly".

### 05G_portfolio_similarity (+ _analytical), 05G_concentration_vs_strength, 05G_portfolio_shares

- **What they show:**
  - similarity: a clustered heatmap of centred cosine similarity of 7-technology strength profiles (11 major
    economies; analytical shows all 19).
  - concentration: strength HHI and spending HHI against mean strength.
  - shares: each technology's share of strength and of spending by country.
- **Finding:**
  - Mean similarity is 0.47. Most similar: Canada-Korea and Canada-UK (0.92). Least similar: UK-Italy (-0.22) and
    Italy-Japan (-0.13).
  - Japan (0.30) and Italy (0.37) have the lowest average similarity.
  - Strength HHI against mean strength: r = -0.72; strong countries are broad.
  - EVs take the largest spending share in 4 of 11 economies and solar in 4.
- **Why it matters:** it tests the "everyone is chasing the same technologies" claim.
- **2027 question:** do the 2026 strategies narrow portfolios, for example Japan's 17 strategic fields?
- **Originality:** medium-high. **Suitability:** medium; similarity is a technical concept.
- **Limitations:**
  - 7-element profiles are noisy.
  - Similarity is descriptive, not evidence of wasteful duplication.
- **Headlines:**
  - similarity: "Most major economies rank their technologies alike; Japan and Italy are the outliers".
  - concentration: "Countries spread policy design widely but concentrate their money".
  - shares: "Policy design is spread evenly; money goes to deployment-heavy technologies".

## 4. Methodology

### 4.1 5A review: what IPS strength measures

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

### 4.2 Spending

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

### 4.3 2026 policy developments against the records (web-verified 2026-12-01/02)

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

### 4.4 Sensitivity (`data/processed/05_industrial_policy/sensitivity_summary.csv`)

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

## 5. Blockers and substitutes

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

## 6. Questions for 2027 and data gaps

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

## 7. Run order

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
