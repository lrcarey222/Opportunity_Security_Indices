# Carbon border adjustments and implicit carbon tariffs: a short literature and data review

Prepared 5 December 2026 for the NEIS trade-fence explainer. It covers what the CBAM and carbon-tariff literature does,
which sources give product-level (HS) or exporter-specific carbon intensities, their licences, and what this package
reuses. Method and results: [README.md](README.md), [FINDINGS.md](FINDINGS.md).

## 1. EU Carbon Border Adjustment Mechanism (CBAM)

- **Legal basis and timing.** Regulation (EU) 2023/956. The transitional period (1 October 2023 to 31 December
  2025) required reporting only (Implementing Regulation (EU) 2023/1773). The definitive period started on 1 January
  2026. Certificates for 2026 imports are bought and surrendered from 1 February 2027, and the first declaration is due
  by 30 September 2027. The certificate price follows EU ETS auction prices.
- **Simplification.** The 2025 omnibus, Regulation (EU) 2025/2083, added a single mass-based de minimis of 50 tonnes
  per importer per year. Secondary sources disagree on whether the de minimis covers hydrogen and electricity; check
  the Official Journal text before relying on it.
  ([Commission](https://taxation-customs.ec.europa.eu/news/officially-published-simplifications-carbon-border-adjustment-mechanism-cbam-2025-10-20_en), [EY](https://www.ey.com/en_gl/technical/tax-alerts/eu-adopts-cbam-omnibus-regulation))
- **Covered goods (Annex I).**
  - Cement (including clinker and calcined clay).
  - Fertilisers: nitric acid, ammonia, urea, nitrates and mixed N fertilisers in HS 2808, 2814, 2834 21, 3102 and 3105.
  - Iron and steel: HS 72, apart from some ferro-alloys, plus selected articles of HS 73, such as tubes, structures,
    tanks and screws/bolts (7318).
  - Aluminium: HS 7601-7616, with exclusions.
  - Hydrogen (2804 10).
  - Electricity (2716).
- **Embedded emissions.** These are direct emissions of the production process plus the embedded emissions of
  relevant precursors, for example pig iron, sinter or ferro-alloys in steel. Indirect emissions (the electricity
  consumed) count only for cement and fertilisers: Annex II lists iron and steel, aluminium and hydrogen as
  direct-only goods. The boundary is therefore narrower than a cradle-to-gate footprint: iron-ore mining, coking
  coal, transport and, for aluminium, smelter electricity are outside it.
- **Methods.** Declarants report either of two things:
  - actual installation-level emissions, monitored by a calculation-based (source streams) or measurement-based method
    and verified by an accredited verifier; or
  - default values.

  In the definitive period the default values are country-specific: each exporting country's average emission
  intensity, plus a mark-up. Values are in Implementing Regulation (EU) 2025/2621 (16 December 2025), corrected by
  2026/1740 (20 July 2026). The Commission also publishes an information-only Excel copy: one sheet per country (about
  120 countries plus "Other countries and territories"), with tCO2e per tonne of good by CN code (direct, indirect,
  total) and the production route behind the benchmark.

  The mark-up is 10% in 2026, 20% in 2027 and 30% from 2028, with about 1% for fertilisers. The correcting act
  deleted the annex columns that showed mark-up-inclusive values for each year, so the information copy appears to
  give base values. Confirm the consolidated text before quoting any number as mark-up-free.
  ([Commission CBAM legislation page](https://taxation-customs.ec.europa.eu/carbon-border-adjustment-mechanism/cbam-legislation-and-guidance_en), [Reg. 2025/2621](http://data.europa.eu/eli/reg_impl/2025/2621/oj), [correction 2026/1740](https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=OJ:L_202601740), [Luxembourg Environment Agency webinar](https://environnement.public.lu/dam-assets/documents/emweltprozeduren/ets/cbam/webinar-171225final18-pptx-read-only.pdf))
- **Transitional defaults** (22 December 2023) were one global value per CN code, not country-specific
  ([PDF](https://taxation-customs.ec.europa.eu/system/files/2023-12/Default%20values%20transitional%20period.pdf)).
- **Reuse.** Commission documents can be reused under Decision 2011/833/EU, which is equivalent to CC BY 4.0. The
  defaults are the only official product-level (CN8/10) and exporter-specific intensities available. They cover only
  the CBAM goods and are deliberately conservative, to push importers towards reporting actual emissions. In the
  workbook, for example, US grey Portland cement is 1.21 tCO2e/t, against roughly 0.9 t in industry reporting.

## 2. Trade policy as an implicit carbon tax or subsidy

- **Shapiro (2021),** "The Environmental Bias of Trade Policy", *Quarterly Journal of Economics* 136(2): 831-886
  ([NBER w26845](https://www.nber.org/papers/w26845)).
  - In most countries, tariffs and non-tariff barriers are lower on dirtier industries, measured as CO2 per dollar of
    output including supply-chain emissions from a multi-regional input-output table.
  - This amounts to a global implicit subsidy to CO2 in traded goods of $85-$120 per tonne, several hundred billion
    dollars a year, against a social cost of carbon of about $40/t used in the paper.
  - Most of the pattern comes from tariff escalation: downstream goods are cleaner and more protected, which fits
    political-economy models where industries lobby for cheap inputs.
  - The 2018 US trade war "slightly attenuated but did not eliminate" the US bias.
  - Equalising tariffs across clean and dirty goods would cut global emissions with little change in real income.

  His unit of analysis, and the slope of tariff on CO2 intensity in $/t, is what this package reproduces for US
  tariffs today (`ct_bias.csv`).
- **Copeland, Shapiro and Taylor (2022),** "Globalization and the environment", *Handbook of International Economics*
  vol. 5. A survey of trade, leakage and border adjustment. **Böhringer et al. (2022),** "Potential impacts and
  challenges of border carbon adjustments", *Nature Climate Change*. These give the leakage and welfare case for
  carbon border adjustments over unilateral pricing.

## 3. US carbon-border and carbon-intensity proposals

- **Clean Competition Act** (Whitehouse; S.4355 in 2022, reintroduced with Rep. DelBene in December 2023, new
  version 2025).
  - It charges a carbon-intensity fee on domestic and imported energy-intensive goods above a benchmark set at the US
    industry average intensity. The benchmark tightens over time.
  - The price was $55/t in the 2022 bill; CSIS reports $60/t for the 2025 version.
  - Imports from transparent economies are assessed on the origin country's industry average intensity. Imports from
    opaque economies use the ratio of that country's economy-wide carbon intensity to the US one.
  - Covered sectors are energy-intensive primary goods: fossil fuels and refined products, petrochemicals,
    fertiliser, hydrogen, cement, iron and steel, aluminium, glass, pulp and paper, and others.
  - Sources: [bill text 2025](https://www.epw.senate.gov/public/_cache/files/5/c/5c7ea0cd-529d-4532-b681-e583f814a2ad/73389B059829CEC13546120EAF6F33A014B7DEAB5E1744DA6FF87C84B7B099F8.clean-competition-act---2025.pdf), [CSIS](https://www.csis.org/analysis/can-2025-clean-competition-act-cut-global-emissions-and-maintain-us-competitiveness), [RFF, Projected Effects of the CCA of 2025](https://www.rff.org/publications/reports/projected-effects-of-the-clean-competition-act-of-2025/)
- **Foreign Pollution Fee Act** (Cassidy and Graham; S.3198 in November 2023, revised version April 2025).
  - It is a fee on covered imports only, with no domestic carbon price. The fee is a percentage of customs value, in
    tiers set by the "pollution intensity difference" from comparable US production.
  - Products within 10% of the US intensity pay nothing. In the 2023 bill, tiers ran in 20-point steps up to a 200%
    difference, and Treasury was to set the charges.
  - Covered products include iron and steel, aluminium, cement, glass and fertiliser; the 2023 list was broader
    (crude and refined oil, biofuels, Li-ion batteries, solar and others). Treasury would implement it with EPA and
    DOE data.
  - Sources: [Cassidy FAQ 2025](https://www.cassidy.senate.gov/wp-content/uploads/2025/04/Foreign_Pollution_Fee_FAQs_2025.pdf), [RFF design brief](https://www.rff.org/publications/issue-briefs/foreign-pollution-fee-act-design-elements-options-and-policy-decisions/), [RFF projected effects 2025](https://www.rff.org/publications/issue-briefs/projected-effects-of-the-foreign-pollution-fee-act-of-2025/), [MIT CEEPR](https://ceepr.mit.edu/workingpaper/evaluating-the-economic-and-environmental-impacts-of-the-foreign-pollution-fee-act-on-carbon-intensive-sectors/)
- **PROVE IT Act** (Coons and Cramer; S.1863, reported by Senate EPW 14-5 in January 2024).
  - It is a DOE/NETL study comparing the emissions intensity of US-made goods with foreign ones. Goods include
    aluminium, cement, crude and refined oil, fertiliser, iron and steel, glass, pulp and paper, critical minerals,
    uranium, solar cells and wind turbines.
  - Sen. Cramer reports that the study language was enacted through an appropriations act. The year and status are
    not verified here. ([Cramer](https://www.cramer.senate.gov/news/press-releases/bipartisan-emissions-intensity-study-signed-into-law), [Wikipedia summary](https://en.wikipedia.org/wiki/PROVE_IT_Act))
- **Climate Leadership Council, *America's Carbon Advantage*** (2020; 2025 edition by Rorke, Nystrom and Hoenig).
  - It measures the emissions intensity of output by sector and country relative to the US (US = 1) on a supply-chain
    basis, from IEA, World Bank and BLS data. Headline: US manufacturing is more than twice as carbon-efficient as the
    world average and about four times China's.
  - The methodology is not published in enough detail to rebuild, and the licence is unstated, so it is used here
    only as a cross-check: our OECD-based exporter/US ratios point the same way, with China at about 2-3x the US
    by activity.
  - Sources: [report](https://clcouncil.org/wp-content/uploads/2025/06/2025-Carbon-Advantage_report-1.pdf), [blog](https://clcouncil.org/blog/understanding-carbon-advantage/)

## 4. Explicit carbon prices for comparison

- **OECD, *Effective Carbon Rates 2025*** covers 79 countries and 82% of global GHG. Carbon taxes plus ETSs covered
  27% of emissions in 2023, or 44% including fuel excise. China's ETS extension to steel, aluminium and cement could
  lift the carbon-price share to 34% in 2025. Rates are in EUR/tCO2e
  ([OECD](https://www.oecd.org/en/publications/2025/11/effective-carbon-rates-2025_a578dc11.html)).
- **IMF.** The International Carbon Price Floor proposal (Parry, Black and Roaf, IMF Staff Climate Note 2021/001) sets
  floors of $75, $50 and $25 per t by income group. The IMF also publishes the CO2E dataset, built on TECO, of CO2
  embodied in trade for 66 countries, 1995-2020 ([IMF data](https://data.imf.org/en/datasets/IMF.STA%3ACO2E)).

## 5. Carbon-intensity data: what gives product (HS) and exporter detail

| Source | Detail | Exporter-specific | Gases / boundary | Years | Licence | Used here |
|---|---|---|---|---|---|---|
| **OECD Greenhouse Gas Footprints (GHGFP) 2025 edition**, on ICIO 2025 ([dataset](https://oecd.org/en/data/datasets/greenhouse-gas-footprint-indicators.html), [method: Yamano, Lioussis and Cimper 2024](https://www.oecd.org/en/publications/measuring-greenhouse-gas-footprints-in-global-production-networks_fc426ab9-en.html)) | 50 ICIO activities (ISIC Rev. 4; iron and steel separate from non-ferrous) | Yes: 80 economies + rest of world | All GHGs, including process CO2, CH4, N2O and F-gases. Scope 1, scope 2, upstream scope 3, downstream scope 3 | 1995-2022 | OECD terms, CC BY 4.0 | **Yes**: exporter x activity level, cradle to gate (S1+S2+S3U), over TiVA 2025 gross output |
| OECD TECO (CO2 embodied in trade) | 36-45 activities | Yes | CO2 from fuel combustion only | to 2018/2020 | CC BY 4.0 | No: superseded by GHGFP, misses process CO2 (cement) |
| **EPA / Cornerstone Supply Chain GHG Emission Factors v1.4.0** (USEEIO v2.6; [Zenodo 17202747](https://zenodo.org/records/17202747)) | 1,016 NAICS-6 commodities | No: US production only | All GHGs (AR6 GWP-100), cradle to factory gate, kg CO2e per 2024 $ | 2023 data, 2024 $ | CC BY 4.0 | **Yes**: within-activity product shape; and the "US technology" variant |
| **EU CBAM default values** (2025/2621 as corrected by 2026/1740) | CN8/10, CBAM goods only | Yes: about 120 countries + "other" | Direct + precursors; plus indirect for cement and fertilisers | 2026 | EU reuse (CC BY 4.0 equivalent) | **Yes**: per-tonne variant for CBAM goods |
| EXIOBASE 3 ([3.9.6](https://zenodo.org/records/15689391), [3.10.1](https://zenodo.org/records/18937492)) | 200 products x 49 regions | Yes | All GHGs (PRIMAP + energy accounts) | 1995-2022 (3.10) | v3.8: CC BY-SA 4.0; v3.9+: custom non-commercial licence | No: licence and size (about 1 GB per year). The best upgrade for product detail by region (Shapiro-style) if the licence fits |
| GTAP / GTAP-E | 65 sectors x 160 regions | Yes | CO2 + non-CO2 satellites | 2017 (v11) | Proprietary | No |
| Eora26 / full Eora | 26 sectors (Eora26) or national detail | Yes | Multiple | to 2016/2021 | Free for academic use; restricted otherwise | No |
| CLC *Carbon Advantage* | About 10-20 sectors x 9 economies | Yes (ratio to US) | Supply chain (stated) | 2020s | Unstated | Cross-check only |

**HS bridges.** The Census import concordance (HS10 to NAICS, US government work) links tariff lines to the EPA
factors and, through NAICS, to ICIO activities. OECD BTDIxE and UNSD HS-ISIC tables are alternatives. No public
source gives exporter-specific intensities for every HS6 product. Product detail always comes either from a
single-country model (USEEIO) or from a product-level MRIO (EXIOBASE, 200 products), or is official but narrow
(CBAM).
