# Embodied carbon of US imports and the implicit carbon tariff of US tariffs

How much duty do US tariffs levy per tonne of greenhouse gas embodied in what the US imports, and are they higher on
dirtier goods? Built 5 December 2026 on the trade-fence explainer's line table: every HS10 x partner line, with 2024
import weights and 2024, August 2026, 4 December 2026 and 25 November USTR-proposal rates. Findings:
[FINDINGS.md](FINDINGS.md). Literature and data review: [LITERATURE.md](LITERATURE.md).

## Run

```
Rscript scripts/trade_fence_explainer/20_fetch_carbon_inputs.R   # downloads + Census API (CENSUS_API_KEY or OPSI_RENVIRON)
Rscript scripts/trade_fence_explainer/21_build_carbon_tariff.R   # about 2 minutes
```

The build needs `data/processed/trade_fence_explainer/goods_ustr_scenarios.rds`, which `01_build_data.R` writes.
Settings are in `config/trade_fence_explainer.yml`, block `carbon_tariff`; functions are in
`R/trade_fence_explainer/carbon_tariff.R`; tests are in `tests/testthat/test-carbon-tariff.R`. Raw inputs and their
manifest (URL, MD5, licence) go to `data/raw/carbon_intensity/` (not committed). The line-level table goes to
`data/processed/trade_fence_explainer/carbon_tariff_lines.rds`.

## Method

1. **Lines.** All 268,487 HS10 x partner lines and 2024 weights `w` from `goods_ustr_scenarios.rds`. Chapters 98-99
   (special provisions, 4.0% of imports) and lines with no industry (0.4%) are left out, leaving $3.11tn of $3.25tn.
2. **HS10 to industry.**
   - HS10 maps to NAICS through the Census 2022 import concordance. Lines created after 2022 take the most common
     NAICS of their HS8 (5.3% of value), then their HS6.
   - NAICS maps to the 50 OECD ICIO 2025 activities by prefix rules (`ct_naics_to_icio()`). Census 910000 (scrap)
     maps to materials recovery.
3. **Exporter x activity intensity** (kg CO2e per $). This is cradle-to-gate embodied emissions from the OECD
   Greenhouse Gas Footprints 2025 edition, divided by the TiVA 2025 gross output of the same ICIO vintage:
   - Scope 1: direct emissions.
   - Scope 2: purchased electricity and heat.
   - Scope 3 upstream: every other supply-chain emission, domestic and foreign.

   Downstream scope 3 (distribution) is left out. The data cover all GHGs, including process CO2 and CH4, N2O and
   F-gases; the year is 2022. Partners outside the ICIO's 80 economies (5.8% of imports) take the rest-of-world
   values. Cells with under $100m of output take the world activity average.
4. **Product detail within an activity.** The line's intensity is the exporter-activity intensity times a product
   shape. The shape is the line's US supply-chain factor (EPA/Cornerstone v1.4, NAICS-6, kg CO2e per 2024 $, without
   margins) divided by the import-weighted mean factor of its activity. The shape is the same for every supplier: a
   domestic-technology assumption for relative intensities only.
5. **Variants** (`ct_variants.csv`):
   - OECD activity intensity only, with no product shape.
   - EPA level times the OECD exporter/US ratio.
   - EPA US factors for every supplier, the domestic technology assumption that the Foreign Pollution Fee Act
     baseline resembles.
   - The main method on 2019 OECD intensities.
   - The main method with **CBAM country default values** for CBAM goods. These are tCO2e per tonne (Implementing
     Regulation 2025/2621 as corrected by 2026/1740, information workbook), converted to per-$ with 2024 unit values by
     HS6 and partner from Census quantities (weight units only; HS6 all-partner value as fallback). EU and EFTA
     partners have no CBAM values and keep the main estimate; rest-of-world lines use the "Other countries" sheet.
6. **Tariff scenarios** (percent ad valorem, 2024 weights held fixed):

   | Key | Scenario |
   |---|---|
   | `y2024_mfn` | 2024 without Section 232 metals and 201; a pre-2018 proxy, read on lines excluding China, whose 2018-19 Section 301 duty stays in |
   | `y2024` | 2024 applied rate (`tau_base`) |
   | `aug2026` | Observed August 2026 Census duty (`tau_collected`); lines with no August imports take the 2024 rate less the 201 safeguard, as in the explainer |
   | `dec4` | 4 December 2026 statutory regime without AD/CVD |
   | `proposal` | Dec 4 plus the USTR 25 November base-case increment, without AD/CVD |
   | `dec4_adcvd`, `proposal_adcvd` | The same two with AD/CVD (`tau_dec4`, `tau_pb`) |

7. **Implicit carbon tariff (ICT).** Duty per tonne embodied: `sum(tau/100 * w) / sum(e/1000 * w)`, in $ per t CO2e.
8. **Carbon bias** (`ct_bias.csv`, after Shapiro 2021). This is the import-weighted OLS slope of the tariff ($ duty
   per $ imported) on embodied intensity (t per $), giving $ per t:
   - Positive: dirtier goods pay more, an implicit carbon tariff gradient.
   - Negative: an implicit subsidy to embodied carbon.

   Specifications:
   - pooled lines;
   - within partner, comparing products;
   - within HS6, comparing suppliers;
   - excluding China;
   - US-technology intensities;
   - industry level, at NAICS-6 or ICIO activity (Shapiro's unit).

   Weighted correlations with intensity and log intensity are reported too.

## Files

| File | Content |
|---|---|
| `ct_headline.csv`, `ct_headline_long.csv` | Imports, embodied Mt, kg/$, duty, mean rate and ICT by group (blocs, China, basket, CBAM goods) x scenario |
| `ct_variants.csv` | The same for each intensity variant (uncertainty range) |
| `ct_by_country.csv`, `ct_by_activity.csv`, `ct_by_hs_section.csv`, `ct_by_hs_chapter.csv` | Breakdowns |
| `ct_basket.csv` | Electro-industrial basket (`energy_hs6_master.csv` producing cells) by technology, stage and supplier group; a code in two technologies counts in both |
| `ct_drivers.csv` | Section 232 lines, China (non-232) and other lines |
| `ct_bias.csv` | Shapiro-style slopes and correlations |
| `ct_cbam_goods.csv` | CBAM sectors x main partners: tonnes, $/t, tCO2e/t (main vs CBAM default), duty per tonne, ICT on both bases |
| `ct_exporter_activity_intensity.csv` | OECD kg CO2e/$ by area x activity and scope, 2022 and 2019, ratio to the US |
| `ct_hs6_intensity.csv` | Import-weighted kg CO2e/$ by HS6 with NAICS, EPA factor and basket flag |
| `ct_check_oecd_bilateral.csv` | This estimate vs OECD GHG embodied in US gross imports by exporter (2022, goods and services) |
| `ct_qc.csv` | Coverage and match rates |

## Caveats

- **Static weights.** Duty is the rate times 2024 imports. It is not revenue: trade has since shifted, which matters
  most for prohibitive rates on China.
- **Cradle to gate.** The emissions of burning imported fuels are not counted, matching CBAM and the CCA. Counting
  them would add about 1 GtCO2 for crude oil alone and push the fossil ICT towards zero.
- **Per-dollar intensities carry price levels.** Cheap suppliers look dirtier per $. Physical (per-tonne) checks
  exist only for CBAM goods. The OECD intensities are 2022 output values applied to 2024 import values without
  deflation.
- **Activity aggregation.** Inside an ICIO activity, products differ only by US relative factors, not by exporter
  technology.
- **CBAM defaults are conservative by design.** Cement and steel come out above the MRIO estimate. For aluminium they
  count direct emissions only (no smelter electricity), so they come out below it.
- **Odd per-$ intensities.** Ireland, Switzerland and Singapore look very clean per $ because pharma and IP pricing
  inflate output values.
