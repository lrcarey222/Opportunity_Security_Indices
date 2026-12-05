# US trade fences across the electro-industrial stack: chart package

Charts, data and code for the NEIS Center Substack explainer on US trade restrictions as of **4 December 2026**.
Built on branch `feat/trade-fence-explainer` (off `main` 2d0ae52d). Editorial notes: [TRADE_FENCE_EXPLAINER_CHARTS.md](TRADE_FENCE_EXPLAINER_CHARTS.md).
Known gaps: [DATA_GAPS.md](DATA_GAPS.md). Review sheet: [contact_sheet.html](contact_sheet.html).

## What is here

| File | What |
|---|---|
| `00a_electro_industrial_trade_overview`, `00b_trade_rewiring`, `00c_policy_timeline` `.{png,svg}` | Opening section: what the US trades, how sourcing changed, policy timeline |
| `00d_world_export_growth.{png,svg}` | Global context: world exports of each technology since January 2020 (index, 12-month totals) |
| `00e_global_distortive_policies.{png,svg}` | Global context: distortive policy interventions touching electro-industrial products, 2010-2025 (GTA NIPO) |
| `09_stated_objectives.{png,svg}` | The stated objective of every US trade measure in force, by technology, next to the posture engine's choices |
| `05c_secure_lens`, `05d_compete_lens`, `05e_deploy_lens` `.{png,svg}` | The posture question in three lenses: vulnerability, Strategic Industrial Value and deployment need against the fence |
| `01_fence_rising.{png,svg}` ... `08_trade_response.{png,svg}`, `05b_verdict_summary.{png,svg}` | The tariff-fence charts, 6.5 in wide (PNG 300 dpi = 1950 px) |
| `analysis/fence_change_vs_diversification.png` | Analytical scatter (not for publication) |
| `data/00a_*.csv`, `data/00b_*.csv`, `data/00_policy_timeline.csv`, `data/fence_change_vs_diversification*.csv` | Opening-section data: trade by technology and stage, diversification metrics, timeline, fence-change analysis |
| `data/00d_world_exports_index.csv`, `data/00d_world_exports_panel.csv` | Chart 00d: monthly world exports and index per technology; the reporters and which are in the balanced panel |
| `data/00e_*.csv` | Chart 00e: counts by type, government and technology; sensitivity under other rules; same-window comparison for 2026; what each rule removed; revisions between extracts; meta. Aggregates only |
| `data/09_*.csv` | Chart 09: each measure with its stated objective, quote, source and the cells it reaches; technology x objective and technology x stage tables |
| `data/05c_secure_lens.csv`, `data/05d_compete_lens.csv`, `data/05e_deploy_lens.csv`, `data/05c_need_update.csv` | Charts 05c-05e, and the US supply-chain need recomputed on January-August 2026 trade (engine and 2026 values, measures and families) |
| `data/01_*.csv` ... `data/08*.csv` | Chart-ready data, one or more files per chart |
| `data/A_B_cell_exposure_and_dependence.csv` | Supporting tables A (trusted-partner exposure) and B (coercive dependence) |
| `data/C_import_response.csv` | Supporting table C (import response by product group) |
| `data/D_domestic_response.csv` | Supporting table D (US production, capacity, prices; copy of the reference file) |
| `data/qc_checks.csv` | The quality checks, pass/fail with detail |
| `data/build_info.csv` | Data month, snapshot date, tracker commits |
| `contact_sheet.html` | All charts on one page, plus a 375 px (phone) column |
| `02b_ustr_proposal_delta`, `03b_ustr_partner_gate`, `05f_ustr_verdict_shift` `.{png,svg}`; appendix `02c_ustr_proposal_tariff_map`, `06b_ustr_dollar_weighted` | USTR's 25 November 2026 Section 301 excess-capacity proposals (proposed, not in force): change in the tariff wall, who is taxed, the audit before and after |
| `data/16_ustr_proposal_*.csv` | The proposal scenarios: bloc and USTR-status TRI (`benchmarks`), technology x stage and technology TRI with increments and import exposure (`cells`, `tech`), partners (`partners`), HS6 increments (`hs6`), exposure by bloc |
| `data/05_ustr_proposal_verdict_counts.csv`, `05_ustr_proposal_verdict_changes.csv`, `05_ustr_proposal_verdict_changes_high.csv`, `06_ustr_proposal_dollar_weighted.csv` | The Yards & Fences audit and the dollar-weighted mismatch under observed / Dec 4 / proposal base / proposal high, at open gates of 5, 10 and 15% |
| `data/ustr_301_excess_capacity_2026-11-25.csv`, `data/ustr_third_country_china_rationale.csv`, `data/ustr_vs_yards_fences_design.csv` | The 14 USTR actions (rates, netting, exemptions, dates, sources); which determinations cite third-country Chinese/NME investment, inputs or transshipment; the USTR vs Yards & Fences design comparison |
| `neis_cards/white/`, `neis_cards/blue/` `<chart>.{png,svg}` | Every chart as a NEIS Chart of the Day card, on the white and the navy ground (see "NEIS cards" below) |
| `neis_cards/index.html` | The cards on one page, white and blue side by side |
| `carousel/blue/`, `carousel/white/` | Animated 4:5 cards for a LinkedIn carousel (charts 00a, 00b, 00c so far): `<chart>.mp4`, `<chart>.gif`, `<chart>_still.png`, `carousel_stills.pdf` |

## How it is built

```
scripts/28_build_us_trade_restrictiveness.R              existing audit build (now also saves the line table)
scripts/trade_fence_explainer/fetch_comtrade.R           UN Comtrade downloads (2024 partner totals; monthly HS 854143 by partner)
scripts/trade_fence_explainer/fetch_comtrade_world.R     UN Comtrade data API (key): monthly world exports per technology, and imports from China
scripts/trade_fence_explainer/statutory_variants.py      Trade War Tracker engine: 15 Aug and 4 Dec 2026, full and without s.232/301/338
scripts/trade_fence_explainer/01_build_data.R            all CSVs and QC checks
scripts/trade_fence_explainer/03_build_trade_overview.R  opening section data (trade overview, diversification, timeline, world exports) and QC T1-T15
scripts/trade_fence_explainer/05_build_nipo_timeseries.R chart 00e from the GTA NIPO extracts (aggregates; entry list to data/processed) and QC N1-N10
scripts/trade_fence_explainer/06_update_us_need.R        US supply-chain need on January-August 2026 trade through the posture engine's functions; QC U1-U5
scripts/trade_fence_explainer/07_build_posture_lenses.R  charts 05c-05e data (the posture question in three lenses) and QC P1-P4
scripts/trade_fence_explainer/08_build_objective_map.R   chart 09 data: measures x technologies x stated objectives, and QC O1-O4
scripts/trade_fence_explainer/fetch_comtrade_bilateral.R  UN Comtrade data API (key): US exports and imports by HS6 with the 30 partners, 2024
scripts/trade_fence_explainer/10_tri_regression.R        TRI regression: supplier x cell data, models M1-M4, group tests, bootstrap, Shapley, premia
scripts/trade_fence_explainer/11_tri_regression_robustness.R  robustness battery, leave-one-policy-unit-out, line-level model
scripts/trade_fence_explainer/12_tri_regression_summary.R  verdicts, regression QC (regression/qc_checks.csv) and the data and titles of charts 10a-10c
scripts/trade_fence_explainer/fetch_wdi_gdp_pc.R         World Bank API: GDP per capita of the policy units (a post hoc check)
scripts/trade_fence_explainer/13_tri_regression_table.R  the classic regression table (regression/regression_table.{docx,html,tex,md,csv})
scripts/trade_fence_explainer/02_draw_charts.R           PNG/SVG and the contact sheet (publication sequence first); --cards=white|blue draws the NEIS cards instead
scripts/trade_fence_explainer/14_draw_neis_cards.R       the NEIS cards on both grounds (runs 02 --cards=white and --cards=blue)
scripts/trade_fence_explainer/fetch_ustr_301_secp.py     parses the annexes of the 14 USTR notices of 25 Nov 2026 (data/raw/ustr_301_secp_2026-11-25) into ustr_301_excess_capacity_hts.csv
scripts/trade_fence_explainer/build_ustr_301_secp_reference.py  the per-economy, rationale and third-country tables of the 25 Nov actions
scripts/trade_fence_explainer/01b_ustr_proposal.R        the 25 Nov proposals as scenarios on the Dec 4 regime (sourced by 01)
R/trade_fence_explainer/ustr_proposal.R                  pure: how each notice's rate, netting and exemptions are applied to a line
R/trade_fence_explainer/ustr_charts.R, scripts/trade_fence_explainer/02b_ustr_charts.R  the proposal charts (sourced by 02)
scripts/trade_fence_explainer/17_ustr_regression.R       does the proposal make country identity explain more of the tariff variation? (regression/ustr_*)
scripts/trade_fence_explainer/15_animate_carousel.R      animated 4:5 cards for LinkedIn (MP4, GIF, stills, stills PDF); --charts, --ground, --preview
R/trade_fence_explainer/neis_animation.R                 pure: the fixed-size social card, easing and timing helpers
R/trade_fence_explainer/anim_00a.R, anim_00b.R, anim_00c.R  pure: each chart's frame at time t (0 = start, 1 = finished chart)
R/trade_fence_explainer/neis_card.R                      pure card layout: NEIS logo, eyebrow, orange rule, headline, chart, footer
scripts/trade_fence_explainer/check_s338_hts.py          checks the Section 338 Canada basket against HTSUS chapter 99 note 51
R/trade_fence_explainer/explainer_data.R                 pure data functions (verdict mapping, dollar weighting, scenarios)
R/trade_fence_explainer/explainer_charts.R               pure chart functions and the visual system
R/trade_fence_explainer/trade_overview.R                 pure functions for the opening section (stage split, sourcing, HHI, quadrants, world index, mirror splice)
R/trade_fence_explainer/trade_overview_charts.R          charts 00a-00d and the analysis scatter
R/trade_fence_explainer/datawrapper_specs.R              Datawrapper versions of every chart (pure: CSVs in, chart specs out)
R/trade_fence_explainer/nipo_timeseries.R                pure NIPO functions (entries, scope, misfit signatures, include-list, counts)
R/trade_fence_explainer/need_update.R                    pure functions that replace the US rows of the posture engine's trade inputs
R/trade_fence_explainer/posture_lenses.R                 pure functions for the three posture lenses
R/trade_fence_explainer/intervention_objectives.R        pure functions: measures to cells (coverage rules) and the objective matrix
R/trade_fence_explainer/tri_regression.R                 pure regression functions (dyad TRI, balances, models, group tests, wild bootstrap, Shapley, verdict)
R/trade_fence_explainer/regression_charts.R              charts 10a-10c
data/reference/trade_fence_explainer/regression/         reviewed partner tables, sources in each:
                                                         - FDI positions (BEA) and investment pledges
                                                         - tariffs applied to US goods (WITS) and China's retaliation (PIIE)
                                                         - UN-vote ideal points (BSV)
                                                         - the 2026 Section 301 tiers and caps (FR 2026-15181)
                                                         - China's four-year-review steps (FR 2024-21217)
                                                         - GDP per capita
outputs/trade_fence_explainer/regression/                analysis plan (written before estimation), REPORT.md and every regression table
scripts/trade_fence_explainer/20_fetch_carbon_inputs.R   OECD GHG footprints, TiVA output, EPA factors, Census concordance and quantities, CBAM defaults
scripts/trade_fence_explainer/21_build_carbon_tariff.R   embodied carbon of US imports and the implicit carbon tariff (duty per tCO2e) by scenario
R/trade_fence_explainer/carbon_tariff.R                  pure: HS-NAICS-ICIO bridge, exporter intensities, CBAM parsing, ICT totals, carbon-bias slopes
outputs/trade_fence_explainer/carbon_tariff/             README (method), LITERATURE, FINDINGS and the ct_*.csv tables
data/reference/trade_fence_explainer/intervention_*.csv  reviewed coverage rules, stated objectives (with quotes) and carve-outs per snapshot measure
data/reference/trade_fence_explainer/nipo_include_list.csv  14 reviewed sector-targeted NIPO entries the product match misses
scripts/trade_fence_explainer/04_datawrapper.R           creates or updates the Datawrapper charts (needs the API token)
config/trade_fence_explainer.yml                         settings (dates, cells, partners, product groups, file paths)
data/dec4_2026_policy_snapshot.csv                       measures legally in force on 4 Dec 2026 (55 rows, sources)
data/reference/trade_fence_explainer/                    Dec 4 AD/CVD file, engine extra actions, chart 8 events, domestic data, fence-tools inputs
scripts/trade_fence_explainer/fence_tools/               the Python that built US_Fence_Tools_by_Stage.xlsx (vendored for the record)
```

## Refresh

```bash
Rscript scripts/28_build_us_trade_restrictiveness.R                  # OPSI_TWT_REFRESH=true for a new Census month
python scripts/trade_fence_explainer/statutory_variants.py <trade-war-redux-2025 clone> data/raw/trade_war_tracker/statutory_variants \
  --dates 2026-08-15 2026-12-04 --variants full no232 no301 no338 \
  --extra data/reference/trade_fence_explainer/statutory_extra_actions.csv --hs6 <basket hs6 list>
Rscript scripts/trade_fence_explainer/fetch_comtrade.R 202401 202608      # partner totals, HS 854143 by partner, basket X/M by month
Rscript scripts/trade_fence_explainer/fetch_comtrade_world.R 2019 2026 Solar   # chart 00d; one technology per process (_ for spaces), COMTRADE_API_KEY
python -I scripts/trade_fence_explainer/check_s338_hts.py data/raw/hts/chapter99_current.pdf <clone>/tariff-lists/canada-338-autos-2026-10-30.csv \
  data/raw/trade_war_tracker/statutory_variants/basket_hs6.txt data/reference/trade_fence_explainer/s338_hts_check.csv
Rscript scripts/trade_fence_explainer/01_build_data.R
Rscript scripts/trade_fence_explainer/03_build_trade_overview.R
Rscript scripts/trade_fence_explainer/05_build_nipo_timeseries.R      # GTA NIPO extracts in data/raw (October 2026 plus three earlier)
Rscript scripts/trade_fence_explainer/06_update_us_need.R             # engine inputs copied from the stages worktree (below)
Rscript scripts/trade_fence_explainer/07_build_posture_lenses.R
Rscript scripts/trade_fence_explainer/08_build_objective_map.R
Rscript scripts/trade_fence_explainer/fetch_comtrade_bilateral.R 2024  # COMTRADE_API_KEY; kept unless OPSI_COMTRADE_REFRESH=true
Rscript scripts/trade_fence_explainer/fetch_wdi_gdp_pc.R
Rscript scripts/trade_fence_explainer/10_tri_regression.R             # about 15 minutes (99,999-draw bootstrap)
Rscript scripts/trade_fence_explainer/11_tri_regression_robustness.R  # about 45 minutes
Rscript scripts/trade_fence_explainer/12_tri_regression_summary.R
Rscript scripts/trade_fence_explainer/13_tri_regression_table.R
python scripts/trade_fence_explainer/fetch_ustr_301_secp.py            # after downloading the 14 FRNs (see data/raw/ustr_301_secp_2026-11-25)
python scripts/trade_fence_explainer/build_ustr_301_secp_reference.py
Rscript scripts/trade_fence_explainer/17_ustr_regression.R            # after 01 (reads goods_ustr_scenarios.rds and the regression models)
Rscript scripts/trade_fence_explainer/02_draw_charts.R
Rscript scripts/trade_fence_explainer/14_draw_neis_cards.R            # NEIS cards, white and blue (about 2 minutes)
Rscript scripts/trade_fence_explainer/15_animate_carousel.R           # LinkedIn carousel animations, both grounds (needs the av package)
OPSI_RENVIRON="<path to .Renviron>" Rscript scripts/trade_fence_explainer/04_datawrapper.R   # OPSI_DW_DRY_RUN=true lists the specs only
```

Use the full path to Rscript on this machine (`C:\Users\LCarey\AppData\Local\Programs\R\R-4.4.1\bin\Rscript.exe`). The engine
needs Python with pandas (<3), pyarrow and nbformat (the venv in `osi-worktrees/scratch_twt/venv` has them) and a full
clone of github.com/tradewartracker/trade-war-redux-2025. For a new Census month also move `statutory_base_date` to the
middle of that month, review `data/reference/adcvd_orders.csv` and its Dec 4 copy, and re-check the policy snapshot.
Chart 4 reads frozen copies of the fence-tools workbook's derived tables (built 2026-11-08 in `osi-worktrees/scratch_twt`):
sha256 `f0064041851dbff8319bc643afa42353ae086b0c91bfc8a626f81404454dce84` (`fence_stage_tbl.csv`),
`c23c1adc8807abe5753a38ce0150512a0b23bb490cceaa193972f71f3d5094d1` (`fence_measures.csv`),
`cfc7741f8cbb3f078ce67f3c6676bfda2b2f2006cfdc0994b2cb869d216ebdd7` (`td_scope_review.csv`). Inputs read from `data/processed/`: `geo_alignment_tbl.rds`, `outputs/strategic_position_tbl.csv` and `cm_fdi_projects_tbl.rds`
(copies of the stages worktree's files, identical by md5 on 2026-11-09). Script 06 also reads the posture engine's own inputs
from that run (stages worktree, 2026-10-30): `outputs/index_outputs.rds`, `import_exposure_tbl.rds` and
`trade_concentration_tbl.rds`, copied into `data/processed/` (QC U1 fails if they no longer reproduce the published need).

## Concepts kept apart

- **Observed tariffs**: Census calculated duty / customs value by HS10 line and partner, latest month **August 2026**
  (the Trade War Tracker's files, commit a9063f35). Census duty excludes AD/CVD.
- **Statutory measures in force on 4 December 2026**: `data/dec4_2026_policy_snapshot.csv`. Modelled as *observed August rate +
  the change in statutory added duty between 15 August and 4 December* from the tracker's tariff-action engine (commit 71ff5a8),
  extended with the Section 232 polysilicon tariff (Proclamation 11052) as an extra action, plus AD/CVD deposits in force on
  4 December (`adcvd_orders_dec4.csv`). The engine change touches 1.1% of 2024 import weight (Canada s.338 baskets, s.232
  polysilicon). Minimum import prices are **flagged, not converted** into tariff equivalents. The engine's statutory rate
  (2024 line rate + added duty) carries the TRI regression's three corrections (`tfe_statutory_fix()`, `tfe_china_fyr()` in
  `R/trade_fence_explainer/tri_regression.R`): the 2018-24 Section 232 metals duty in the 2024 rate is not counted again under
  the current Section 232 rate, the Section 201 solar safeguard (ended 6 February 2026) is out, and China's Section 301
  four-year-review steps (which the engine omits) are in. On the full regime they cancel between 15 August and 4 December (no
  step falls in between), so the Dec 4 values of charts 1, 2, 5 and 6 are unchanged by them. They move only chart 7's
  all-supplier index without Section 301 (China's steps now come out) and its engine-only columns; the 2024 rate a line falls
  back on or is floored at also loses the safeguard, which changes no cell (QC 7c).
- **AD/CVD**: all-others / country-wide cash deposits from Federal Register notices, added once per covered line, lines capped
  at 100% (as in the audit). Never in Census duty, never in the engine, so never double counted (QC 9).
- **Trade restrictiveness**: the Waugh Trade Restrictiveness Index, sqrt(sum w t^2 / sum w) on 2024 HS10 x partner weights,
  exactly as in the audit (it reproduces the tracker's published TRI to 2e-15). Charts 3 and 8 use effective rates
  (duties / imports), labelled as such. TRI is never called an average tariff or multiplied by imports.
- **Supplier groups**: the posture engine's rule (`sp_coercive_pairs()`), unchanged: trusted = US-leaning UN-voting bloc;
  coercive = China, Hong Kong, Macao, Russia and the China-leaning bloc; nonaligned = the rest. Under this rule **Vietnam
  and Indonesia are coercive** and Mexico, India, Taiwan, Thailand, Malaysia, Singapore and Switzerland are nonaligned.
- **Yards & Fences**: the six choices and the audit's verdict rule (`tri_posture_verdict()`, open 5%, high 15%) unchanged.
  The explainer maps the audit's five verdicts to four: In line -> Aligned; Taxes trusted partners; Fence above
  recommendation; No tariff fence / Partial fence -> Fence below recommendation / missing.

## Chart definitions and sources

| Chart | Measure | Data (CSV) | Built from |
|---|---|---|---|
| 1 Fence rising | Economy-wide TRI by supplier group, 2024 vs Aug 2026, Census duty only; Dec 4 modelled in caption | `01_fence_rising.csv` | `diagnostics/us_trade_restrictiveness/tri_benchmarks.csv` (audit) + line table |
| 2 Tariff map | TRI by technology x stage, all suppliers, Aug 2026 duty + AD/CVD; Deployment = Assembly basket; thin < $0.5bn | `02_tariff_map.csv` | `tri_vs_posture.csv` (audit) |
| 3 Gate | Effective rate (duty/imports, all goods, Jun-Aug 2026) vs UN-voting position; bubble = 2024 two-way trade | `03_who_gets_through_gate.csv`, `03_group_rates.csv` | line table; `geo_alignment_tbl.rds`; Comtrade 2024 |
| 4 Multi-tool | Percentile bands per tool vs whole economy, grid/solar/batteries; dagger = one measure | `04_multi_tool_fence.csv` | `fence_stage_tbl.csv`, `fence_measures.csv` (the workbook's inputs, frozen) |
| 5 Y&F audit | Audit verdict per cell, observed; Dec 4 re-run | `05_yards_fences_audit.csv`, `05b_verdict_summary.csv` | `tri_vs_posture.csv` + Dec 4 layer |
| 6 Dollar-weighted | 2024 imports by verdict, HS6 counted once (equal split across producing-stage cells, Deployment excluded) | `06_*.csv` | line table + verdicts |
| 7 Why allies pay | Trusted-partner TRI on the Dec 4 regime and with s.232, s.301, s.338 or AD/CVD switched off | `07_why_allies_pay.csv` | line table + engine variants |
| 8 Trade response | A: monthly c-Si module imports by origin + US module capacity; B: Li-ion imports by origin, Jan-Aug 2022 vs 2026, + Chinese ownership of battery FDI in each origin | `08a_*.csv`, `08b_*.csv`, `08_policy_events.csv`, `D_domestic_response.csv` | tracker monthly files; Comtrade monthly; CM-FDI; SEIA/WoodMac |

## The opening section (charts 00a, 00b, 00c)

**Periods.** January-August 2024 vs January-August 2026, the latest comparable months (Census data in the tracker files stop
at August 2026; the Census API needs a key, and UN Comtrade had no September 2026 data on 2026-11-10). QC T2.

**Imports and exports.** Imports: Census imports for consumption by HTS10 line and partner (tracker monthly files: 30 named
partners and the all-country total), summed to HS6. Exports: Census total exports by HS6 as reported to UN Comtrade (monthly,
partner World, fetched in batches of 125 codes). Both use the same 232 HS6 codes (producing stages of the nine technologies in
`energy_hs6_master.csv`). Comtrade's general imports for the same codes run 4-5% above Census consumption imports (QC T1).

**Overlaps.** Technology totals are attributed (a code in several technologies counts in each; exclusive totals in the CSV);
stage totals count each code once, split equally where it sits in different stages, and sum to the unique total (QC T4).
Deployment is never a traded stage (QC T3).

**Sourcing and concentration** (`00b_trade_diversification_metrics.csv`, per technology and technology x stage): import value,
China, coercive-excluding-China, trusted, nonaligned, unassigned (rest of world), North American (Canada + Mexico) and
Southeast Asian (named: Vietnam, Thailand, Malaysia, Indonesia, Singapore) shares, top supplier, top-three share, HHI,
effective number of suppliers and suppliers with at least 1%, each in both periods with changes. Shares sum to 100% (QC T5)
and reconcile to the Census total (T6); coercive change = China change + coercive-excl.-China change (T8). Concentration is
over the 30 named partners (84% of imports), so HHI is a lower bound (T7). Hong Kong and Macao are not separable.

**Chart 00b** plots technologies (and four HS6 product groups) by import growth and change in China's share, with the four
quadrant readings; oil, gas, coal and refined copper cathodes are in the CSV but off the chart. **Chart 00c** shows the key
events of `data/00_policy_timeline.csv` (25 events with sources; 18 checked against Federal Register or HTSUS text, 6 2025 IEEPA
steps from the tracker's registry). Every descriptive chart carries the note that trade changes cannot be attributed to
individual measures from these charts (QC T11).

**Chart 00d (world exports since 2020).** Exports of each technology's producing-stage HS6 basket (the same 232 codes) by
the world's main reporters, monthly, from the UN Comtrade data API (partner World, summed across codes by the API).
Hong Kong is left out (re-exports) and Taiwan does not report to Comtrade. The world total is a **balanced panel**: the
reporters with every month from February 2019 to the end month, chosen so they cover at least 85% of the candidates'
clean-energy and grid exports in the 12 months to January 2020 (fuels are not used for coverage: Russia, the UAE and Qatar
stop reporting monthly, and including them would end the panel in 2021). The end month is the latest month the panel
reaches: **December 2025** (50 reporters, 93% coverage; Korea, France and Turkey have not yet reported 2026). China's
monthly reports end in December 2024; its 2025 exports are estimated from 52 importers' reports of imports from China
(96% of that mirror value), scaled per technology so that mirror and own reports match over 2024 (factors 1.08-1.37 for
the clean technologies, 2.3-2.6 for oil and gas). The line is each technology's 12-month rolling total, indexed to the
12 months to January 2020 = 100 (so seasonality and single-month noise drop out). Current US dollars, not volumes:
falling module and cell prices hold the solar and battery lines down, fuel prices drive the fuel lines. An import-based
mirror index (`index_imports_mirror`) is in the CSV; it runs within 0-8% of the export index for the clean technologies.
Technology baskets overlap (switchgear, cable and converters sit in several). QC T15.

**Fence change vs diversification** (analysis only): change in all-supplier TRI (2024 rates to August 2026, Census duty) against
change in coercive-supplier share, by producing cell; archetypes at +10 points of TRI and -5 points of share.

## Methods specific to the new analyses

**Chart 6 (dollar weighting).** 91 of the 232 HS6 codes in the nine technologies sit in two to four baskets (static
converters, switchgear and cable sit in grid, EV, solar and wind assembly). The headline basis counts each code's 2024
imports once, split equally across the assessed producing-stage cells it sits in; Deployment cells (which repeat Assembly)
are left out. The CSV also carries the gross cell sum ($1,109bn, overlaps and Deployment included), the sum without
Deployment, and a variant in which Assembly goods take their technology's Deployment verdict. A third bar drops oil, gas and
coal, because crude oil and refined products ($224bn) make up most of the aligned dollars. Dedup total = unique assessed
basket imports, $531bn (QC 5).

**Chart 7 (counterfactuals).** An additive decomposition is not defensible: Section 232 goods are exempt from the Section 301
forced-labour duty and from parts of Section 338, so removing 232 brings other duties in. Each scenario re-runs the tracker's
engine with every action of one authority removed (and, for 232, the 232 carve-out of the stacked actions emptied), takes
the change in corrected statutory rate from 15 August to 4 December under that scenario, adds it to the observed August rate
(floored at the lower of the observed and 2024 rates, the 2024 rate without the Section 201 safeguard), then adds AD/CVD.
The 2018-24 Section 232 duty is taken out of both rates of that change, so it cancels: without Section 232 a line keeps it
through the floor. The regression's level instead keeps it in the rate. That stacks on it the duties the engine brings in once
232 is removed, which spare goods subject to 232 (Austrian steel tubes 25% to 35%, a UK steel line above its all-measures rate);
in chart 7 that would cut the cells halved without 232 from five to four. The engine-only columns follow the regression. The
corrections leave the trusted-partner scenarios unchanged, lower the all-supplier index without Section 301 by up to 0.5
points (China's four-year-review steps come out) and move the engine-only columns by at most 0.06 points. The all-measures
scenario equals chart 5's Dec 4 value (QC 7b). The engine-only version is in
the CSV (`engine_only_trusted_tri`); its levels run 1-5 points above observed because the engine assumes every listed good
pays (no USMCA claims, flat auto-parts duty on switchgear and lithium-ion batteries).

**Chart 8A (origins).** The tracker's monthly files name 30 partners; in January-August 2026, 80% of crystalline-silicon module
imports came from elsewhere. The Census remainder is split each month by each untracked country's share of US imports of
HS 854143 in UN Comtrade (the same Census data, all partners, HS6 including thin film). Monthly totals reconcile to Census
exactly (QC 8b). Africa = Ethiopia, Kenya, Nigeria, Djibouti, Ghana, Egypt and others.

**Chart 8B (ownership).** US imports of HTS 8507.60 by origin, January-August 2022 vs January-August 2026
(`battery_compare_years` in the config; January-August 2022 is before the Inflation Reduction Act and the 2024-26 Section
301 increases on Chinese lithium-ion batteries). The
Datawrapper version is a table whose last column answers the ownership question for each origin: CM-FDI battery
manufacturing projects (all statuses) in that country with a Chinese parent, out of all such projects, and their share of
disclosed capital (weighted by the database's attribution weight; Chinese parent = the database's `china_parent` flag). For
Korea and Japan, whose battery output comes mainly from domestic producers (`ownership_domestic_led`), the column says so,
because CM-FDI counts only inbound projects there. Project source URLs stay in
`cm_fdi_projects_tbl.rds` (left out of `08b_battery_fdi_projects.csv`: some news-URL slugs trip the CI secret scan).

## Chart 00e (distortive policies worldwide, GTA NIPO)

**Unit and scope.** One count per Global Trade Alert intervention (`Entry ID`; the export repeats EU-level measures under
each member state, so 62,561 rows are 35,086 interventions), by year announced. In scope: GTA's initial assessment
"Distortive"; names at least one of the 232 HS6 codes of the basket (HS 2017 code 6815.10 matched through its HS 2022
successors); names no more than 500 codes (broader entries are economy-wide sanction lists and tariff schedules);
implemented by a government or national financial institution (not by a multilateral bank, whether GTA records it as IFI
or as a supra-national twin). Instrument families come from GTA's own policy flags (one per intervention, sanctions as
their own family).

**Misfit signatures (audit of 2026-11-11).** An independent audit of a 90-entry stratified sample found about half of the
first-draft count incidental: whole families of entries name a basket code for reasons unrelated to the nine
technologies. The rules in `config` `nipo.exclusions` remove them (2010-2025 counts in `00e_distortive_policies_scope_summary.csv`):
Chinese listed-company firm-year subsidy disclosures (2,430; GTA has documented them only to 2024, so they made both the
2019-20 jump and the 2025 drop), Buy America steel conditions on transport, water and broadband grants (970; energy titles
kept), general vehicle support with no electric-vehicle reference (622; border measures kept), chip programmes, broadband
grants and aircraft engines. A reviewed include-list adds 14 sector-targeted measures with missing or economy-wide codes
(oil price caps, Iran-oil sanctions, China's October 2025 rare-earth controls, ARRA battery grants, REIPPPP solar awards).
After the rules the residual is still not clean (a second audit draw put it at roughly a quarter incidental), so the
chart claims a ratio, not a level: about 2.6 times between 2010-14 and 2022-24, which holds under every rule tested
(`00e_distortive_policies_sensitivity.csv`: focused, state acts, with each exclusion undone, implementation year).

**Recent years.** 2025 is provisional (its count rose from 682 to 761 between the February and October 2026 extracts as
GTA added and re-coded entries); 2026 is compared over 1 January to 5 October with the same window of earlier years (653
against 522 in 2025), not drawn as a bar. Entries before 2023 were added to NIPO from the main GTA database, and coverage
of some economies (Chinese provinces) has grown since 2022; the counts are not trade-weighted and 42% are firm-specific.

**Licence.** The GTA subscription terms treat a public chart built on NIPO as derived use; record-level content (titles,
links) is kept out of the published outputs (`nipo_00e_entries.csv` goes to `data/processed/`). See DATA_GAPS.

## Charts 05c-05e (the posture question in three lenses) and the 2026 need update

Each lens plots one posture-engine measure for the US against the Trade Restrictiveness Index on the 4 December 2026
regime, one point per technology x stage, with the engine's threshold and the audit's 15% high fence: supply-chain need
against the fence on coercive suppliers (05c), Strategic Industrial Value against the fence on all suppliers (05d) and
demand adequacy (one family of deployment need; `posture_lenses.deploy_x`, which can also be `deployment_need`) against the fence on deployment equipment (05e). Colours are the engine's Yards & Fences choices. The deployment families are read as the engine's family percentiles (`dn_demand`, what deployment need averages), not the pre-ranking measure means (`dn_demand_score`).

**US need on January-August 2026 trade (05c).** `06_update_us_need.R` re-runs the engine's own `sp_strategic_need()` and
`sp_supply_chain_need()` on the engine's inputs with the US rows of the three trade-based measures replaced; other
economies stay on 2024 trade. Each US measure is the engine's 2024 value moved by its January-August 2024-to-2026
change measured on one basis (Census imports by partner for supplier HHI and the China and opposite-bloc shares; UN
Comtrade exports and imports for net imports / GDP, annualised, over the engine's 2024 GDP), which keeps the Census
remainder and the general- vs consumption-imports gap out of the comparison. Checks: the functions reproduce the
engine's need on the unmodified inputs to 5e-16 (U1); Census January-August 2024 tracks the engine's 2024 values
(correlation 0.85 HHI, 0.97-1.00 for the rest; U2). Result: 12 high-need producing stages instead of 15; battery assembly
(0.89 to 0.64), EV components (0.73 to 0.57) and solar refining (0.71 to 0.57) fall below the line as their imports
diversified. The import-dependence family ranks net imports / GDP across economies, many of them near zero, so a tiny
change in sign can move a rank a long way: EV refining's need rises from 0.90 to 0.98 because US net trade in its basket
moved from a small surplus to a small deficit (about $0.1bn a year). The engine's 2024 values stay in the CSV
(`supply_chain_need_engine`); `posture_lenses.need_basis: engine` draws the chart on them.

## Chart 09 (stated objectives of US trade interventions)

**Objectives.** For each of the 55 measures in the 4 December 2026 policy snapshot (and 10 earlier timeline steps), the
aim the instrument gives in its own text, quoted with its location (`data/reference/trade_fence_explainer/intervention_objectives.csv`;
timeline steps in `intervention_objectives_timeline.csv`). Six research agents read every primary text (Federal Register
API, public laws); an independent check re-fetched 46 documents, confirmed every quote verbatim and corrected 7
classifications for consistency (all IEEPA orders Security; de-escalations coded by their own stated reason). Groups:
Security (national security, defence-industrial base, sanctions, declared emergencies: every Section 232 action, the
Russian uranium ban, the DPAS order, the securities-investment ban), Industrial competitiveness (injury or unfair
practices: AD/CVD, Sections 201, 301 and 337, onshoring offsets), Affordability & deployment (supply, price or deployment
as the stated aim) and Other (trade-deal caps, administration, balance of payments, retaliation, forced labour). A
clause inside a larger measure is classified by its own aim; a secondary objective is recorded only where the text
states one (most Section 232 proclamations also name the industrial base). Judgement call: the polysilicon price
floors are Security (the proclamation's national-security determination covers them) although their own rationale
sentences are industrial.

**Finding.** Of the 38 measures in force on 4 December 2026, 15 state a security aim, 15 industrial competitiveness and 8
something else; none states affordability or deployment as its aim. Supply aims appear only as carve-outs: the
forced-labour and Brazil 301 actions exempt raw materials whose tariffs "could lead to the unavailability of domestic
supply" (polysilicon and wafers among them), and the Russian uranium ban allows DOE waivers to 2028. The only measure in
the set with a primary affordability or deployment aim is the 2022 solar duty moratorium (Proclamation 10414), which
ended on 6 June 2024.

**Coverage.** A measure reaches a technology x stage cell when it names the cell's HS codes, reaches at least 1% of the
cell's 2024 imports (Section 232 and AD/CVD lines in the audit's line table, imports from the partner for
country-wide measures), or by a reviewed rule (`intervention_coverage.csv`, one or more entries per measure: China 301
is split into its lists 1-4A, shown once as economy-wide, and the 2024 increases on EVs, batteries, solar and critical
minerals). Six measures reach no cell (their products are outside the basket). The chart's last column gives the
posture engine's choices for the US by stage.

## Charts 10a-10d (what explains US tariffs: the TRI regression)

**Question.** Are US tariffs on electro-industrial goods higher, or did they rise more in 2025-26, where each of six
candidate explanations predicts? The six are geopolitical conflict, supply-chain vulnerability, industrial competition,
market access and deployment, balance of trade, and investment leverage. The plan was written before estimation and
revised twice after independent review (`regression/ANALYSIS_PLAN.md`). The report, with every number, is
`regression/REPORT.md`.

**Design.**
- **Unit:** pairs of supplier and technology x stage cell with at least USD 1m of 2024 US imports. There are 30
  suppliers less Taiwan; the EU counts as one policy unit.
- **Outcome:** the Waugh TRI on statutory rates (Trade War Tracker engine, corrected for Section 232 metals, the expired
  Section 201 safeguard and China's Section 301 four-year review) on 2024 weights.
- **Primary tests:**
  - Supplier explanations: the partner-specific part of the 2025-26 increase. That is the total increase minus the
    increase every partner's own product mix would show at the common (median) rate on each line. They are compared
    within cells, using a wild cluster bootstrap by policy unit (99,999 draws).
  - Product explanations: the cell premia of the increase, using a studentized permutation test.
- **Verdicts:** Holm-adjusted, and required to survive dropping China and the most influential partners.

**Outputs.** In `regression/`:
- `primary_tests.csv`, `regression_verdicts.csv`;
- `robustness_tests.csv` (about 35 checks), with `robustness_loo*.csv`;
- `exploratory_tests.csv` (geopolitics codings, post hoc), `exploratory_drop_topk.csv`;
- `bridge_market_access.csv` (the reciprocity result from the first run to R2), `china_premium.csv`,
  `change_decomposition.csv`;
- `instrument_decomposition.csv`, `instrument_spread.csv` and `partner_specific_premia.csv` (chart 10d: the 2025-26
  added duty with all measures and without Section 232 or Section 301; descriptive);
- `history/` (the first run and R1).

The chart data are `data/10*.csv`.

## Visual conventions

NEIS dashboard tokens and Roboto. Blocs: trusted #1889b0, nonaligned #9ca3af, coercive #f58229. Fence height: one sequential
NEIS blue ramp. Verdicts: aligned #0e8a3a, taxes trusted #7b4fbf, above #c98500, below #d03b3b, each with a glyph
(checked with the dataviz palette validator: CVD and normal-vision separation pass; the grey nonaligned colour fails the
chroma floor on purpose and is always direct-labelled). Low/Medium/High on chart 4 are the workbook's percentile bands;
chart 2 bins the TRI at the audit's 5% and 15% lines (and 30%), so the two are not the same scale.

## NEIS cards (blue and white)

`neis_cards/` holds every chart as a NEIS Center "Chart of the Day" card, in the look of the Allied Industrial Base
Explorer's export card (osi-worktrees/cod, `dashboard/src/chartOfDay/ExportCard.tsx`) and the affordability package's
blue/white figures: an orange bar along the top, the NEIS Center logo (vector), an uppercase eyebrow ("US trade fences
across the electro-industrial stack") and the chart's number from the contact sheet, the 85 x 6 px orange rule, a
Roboto Medium headline and grey subtitle, the chart, then a hairline and the footer (notes; "Source: .... Chart: NEIS
Center."). Two grounds: white (`#ffffff`, NEIS ink) and blue (NEIS navy `#001f3e`, white type; the Explorer card itself
sits on slate `#111827`: change `surface` in `tfe_ink("blue")` to match it exactly).

- Same charts, same data, same headlines and notes as the white originals; only the frame and the ground change. Cards
  are 6.5 inches wide (the charts' own width, so chart type sizes are unchanged); the height follows the text.
- On the blue ground every colour comes from each chart file's palette function (`tfe_palette_explainer()`,
  `tfe_palette_overview()`, `tfe_palette_regression()`): ink roles turn light, sequential ramps reverse so that more
  is lighter, NEIS navy series (the US, domestic subsidies, "all measures") turn light grey, and context greys recede.
  Bloc, verdict and brand colours are unchanged. Text on a filled mark follows the fill (`tfe_text_on()`).
- The white originals are untouched by card mode, and the refactor keeps them byte-identical (checked against a
  pre-refactor render of all 23 charts).
- Datawrapper drafts are unchanged (they use the NEIS Datawrapper theme).

### LinkedIn carousel (animated)

`carousel/<ground>/` holds animated versions for LinkedIn, starting with the first three charts in the publication order
(00a, 00b, 00c). Each is the NEIS card at 1080 x 1350 px (4:5, the shape LinkedIn shows largest in the mobile feed),
with the chart building up over 6 seconds and holding for 2.5: `<chart>.mp4` (H.264, 24 fps; post as video or use in a
video carousel), `<chart>.gif` (540 px, 12 fps), `<chart>_still.png` (the final frame) and `carousel_stills.pdf` (the
stills as one document: a LinkedIn document "carousel" is a PDF and cannot animate). The headline is the chart's; the
subtitle is shortened to its first sentences and the footer to one note and the source; each chart is re-laid out for
the 4:5 frame (see the comments in `anim_<chart>.R` for what was simplified). Encoding uses the `av` package (FFmpeg).

## Quality checks (data/qc_checks.csv)

All 55 checks pass on 2026-11-12 (the four objective-map checks O1-O4 and the statutory-correction check 7c added): the 17 audit and package checks, the 15 opening-section checks (T1-T15, incl. the Section 338 HTSUS verification and the world export panel), the 10 NIPO checks (N1-N10: deduplication, one family per entry, totals reconcile, HS 2022 match, economy-wide and multilateral-bank entries out, partial year not drawn, provisional years still revised, sanctions separate, every misfit signature still matches, include-list in scope), the 4 posture-lens checks (P1-P4) and the 5 need-update checks (U1-U5). The first 16 pass as on 2026-11-09: headline TRIs reproduce the audit (2.1->12.3, 13.6->24.8, 15.7->28.4, 6.6->15.6); 46 assessed
cells; verdicts 12/17/16/1 observed and on 4 December; blocs consistent; Deployment not double counted; HS6 overlaps handled;
observed vs statutory dates separated; AD/CVD once; chart 7 reconciles to chart 5; chart 8A reconciles to Census;
traceability to tracker commits. 7c: the TRI regression's statutory corrections leave the full-regime change to 4 December
equal to the engine's on every line. Policy dates were checked against Federal Register text on 2026-11-09 (corrections: IEEPA
collection ended 24 Feb 2026; the forced-labour 301 action covers 60 economies; India/Indonesia/Laos solar orders published
9 Nov 2026 with India's AD deposit 107.17% and Laos 65.36%). Mobile legibility was checked on the rendered PNGs and the
contact sheet's 375 px column.

## Datawrapper versions

`scripts/trade_fence_explainer/04_datawrapper.R` recreates the charts as Datawrapper charts in the NEIS team folder
**Trade fence explainer (Dec 2026)** (folder 460185, team tbtM5ZLH), NEIS theme, from the CSVs in `data/`
(specs in `R/trade_fence_explainer/datawrapper_specs.R`). Chart IDs are kept in `datawrapper_charts.csv`, so a rerun
updates the same charts. If the registry is open in Excel, the script writes `datawrapper_charts.new.csv` and warns; the next
run reads whichever copy is newer, so charts are not created twice (replace the registry with the copy when it is closed). They are **unpublished drafts**;
set `OPSI_DW_PUBLISH=true` to publish. The token is read from
`DATAWRAPPER_KEY`, or from the .Renviron named by `OPSI_RENVIRON`:

```bash
OPSI_RENVIRON="<path to .Renviron>" Rscript scripts/trade_fence_explainer/04_datawrapper.R
```

Datawrapper equivalents: multi-panel figures are split (chart 00a into four charts, chart 8 into solar imports, US module
capacity and a battery table with the ownership column, chart 00e into a stacked column chart by type and a line chart by
government); chart 00d is one multiple-lines chart (nine panels); the three lenses are scatter plots with reference lines; the dumbbell is a dot plot (2024, August 2026, the 4 December regime and the 25 November 2026 USTR proposal, not in force), the partner gate under the proposal a range plot, the counterfactuals a dot plot, the tariff map a heatmap table, and
the policy-intensity grid is a table whose cells give the band as a word (Low, Medium, High; † where it rests on one
measure), and the Yards & Fences grid a table with coloured verdict squares.
The API token cannot export PNGs or read charts back, so the Datawrapper rendering (colours, axis ranges, labels) has not
been checked visually; review each chart in the app before publishing.

| Key | Type | Chart | Title |
|---|---|---|---|
| `00a_trade_by_tech_clean` | d3-bars-grouped | [W6Ayh](https://app.datawrapper.de/chart/W6Ayh/visualize) | America imports far more clean-energy and grid goods than it exports |
| `00a_trade_by_tech_fuels` | d3-bars-grouped | [PgJaO](https://app.datawrapper.de/chart/PgJaO/visualize) | The US is a net exporter of fuels |
| `00a_trade_by_stage_all` | d3-bars-grouped | [ySQn4](https://app.datawrapper.de/chart/ySQn4/visualize) | Across all electro-industrial goods, the US exports raw materials and fuels and imports equipment |
| `00a_trade_by_stage_clean` | d3-bars-grouped | [Rcuaa](https://app.datawrapper.de/chart/Rcuaa/visualize) | 55% of clean-energy and grid imports are assembled goods |
| `00b_trade_rewiring` | d3-scatter-plot | [gEBcH](https://app.datawrapper.de/chart/gEBcH/visualize) | US electro-industrial trade is being rewired, not simply reduced |
| `00c_policy_timeline` | tables | [L688W](https://app.datawrapper.de/chart/L688W/visualize) | The policy environment changed fast between the two trade windows |
| `00d_world_export_growth` | multiple-lines | [lRqdH](https://app.datawrapper.de/chart/lRqdH/visualize) | Global exports of electro-industrial technologies since 2020 |
| `00e_distortive_policies_by_type` | stacked-column-chart | [chLtW](https://app.datawrapper.de/chart/chLtW/visualize) | Distortive measures touching electro-industrial goods are running at 2.6 times their early-2010s rate |
| `00e_distortive_policies_by_government` | d3-lines | [D5j1q](https://app.datawrapper.de/chart/D5j1q/visualize) | Who announces the distortive measures touching electro-industrial goods |
| `01_fence_rising` | d3-dot-plot | [xNeBV](https://app.datawrapper.de/chart/xNeBV/visualize) | The US raised the fence against China, and sharply raised the floor under its allies (with the 25 Nov 2026 proposal, not in force) |
| `02_tariff_map` | tables | [5A9yN](https://app.datawrapper.de/chart/5A9yN/visualize) | Where has America actually built tariff walls? |
| `02b_ustr_proposal_delta` | tables | [w4VlG](https://app.datawrapper.de/chart/w4VlG/visualize) | USTR's proposals would raise the tariff wall most at batteries assembly and EV refining (proposed, not in force) |
| `04_multi_tool_fence` | tables | [MXUSS](https://app.datawrapper.de/chart/MXUSS/visualize) | America's new trade regime is not really just a tariff regime |
| `05_yards_fences_audit` | tables | [WoMRE](https://app.datawrapper.de/chart/WoMRE/visualize) | Only 12 of 46 electro-industrial tariff fences match the strategic posture Yards & Fences recommends |
| `05b_verdict_summary` | d3-bars | [qCYIS](https://app.datawrapper.de/chart/qCYIS/visualize) | 12 of 46 US electro-industrial tariff fences match the strategy |
| `05f_ustr_verdict_shift` | d3-bars-stacked | [s9MGs](https://app.datawrapper.de/chart/s9MGs/visualize) | USTR's proposals would leave the audit unchanged (proposed, not in force) |
| `05c_secure_lens` | d3-scatter-plot | [7NoEs](https://app.datawrapper.de/chart/7NoEs/visualize) | Is the US defending where it's vulnerable? |
| `05d_compete_lens` | d3-scatter-plot | [khfm8](https://app.datawrapper.de/chart/khfm8/visualize) | Is the US developing industries where it could be competitive? |
| `05e_deploy_lens` | d3-scatter-plot | [eIrJC](https://app.datawrapper.de/chart/eIrJC/visualize) | Is the US encouraging deployment where it's demanded? |
| `09_stated_objectives` | tables | [cHEeM](https://app.datawrapper.de/chart/cHEeM/visualize) | US trade interventions cite security or competitiveness, never affordability or deployment |
| `06_dollar_weighted_misalignment` | d3-bars-stacked | [cNaMP](https://app.datawrapper.de/chart/cNaMP/visualize) | Outside oil, gas and coal, only 3% of the imports behind these fences meet an aligned one |
| `06b_ustr_dollar_weighted` | d3-bars-stacked | [SdlHy](https://app.datawrapper.de/chart/SdlHy/visualize) | Under USTR's proposals, 80% of clean-energy and grid imports from trusted partners would still sit behind fences that tax them (proposed, not in force) |
| `07_why_allies_pay` | d3-dot-plot | [RExwJ](https://app.datawrapper.de/chart/RExwJ/visualize) | Steel, aluminium and copper tariffs explain most of what trusted partners pay for clean-energy equipment |
| `08a_solar_trade_response` | stacked-column-chart | [fwgDj](https://app.datawrapper.de/chart/fwgDj/visualize) | Solar module imports collapsed and moved to new sources |
| `08a_us_module_capacity` | column-chart | [uWBIR](https://app.datawrapper.de/chart/uWBIR/visualize) | US module factories grew, but cell capacity stayed small |
| `08b_battery_trade_response` | tables | [Cu0G3](https://app.datawrapper.de/chart/Cu0G3/visualize) | Battery imports diversified away from China by origin more than by ownership |
| `03_who_gets_through_gate` | d3-scatter-plot | [jEgPo](https://app.datawrapper.de/chart/jEgPo/visualize) | The US has a China gate. It does not yet have a coherent trusted-partner gate |
| `03b_ustr_partner_gate` | d3-range-plot | [pic5G](https://app.datawrapper.de/chart/pic5G/visualize) | USTR's proposals would tax 8 of the 11 largest trusted suppliers, while Mexico and Canada face none (proposed, not in force) |
| `analysis_fence_change_vs_diversification` | d3-scatter-plot | [RV0gL](https://app.datawrapper.de/chart/RV0gL/visualize) | Analysis: higher fences and lower coercive dependence rarely coincide |
