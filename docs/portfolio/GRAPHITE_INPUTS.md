# Graphite pilot: candidate inputs from existing data (2026-12-10)

`scripts/57_build_portfolio_graphite_inputs.R` extracts candidate values for `US_GRAPHITE` from four sources. It writes them to `outputs/portfolio/pilot_us/graphite/` as review tables. **Nothing is promoted into model inputs automatically.** A value moves into `config/portfolio/pilot_us/` only after a person has reviewed it, with its evidence-register entry updated.

```
OPSI_RAW_DIR=<OneDrive checkout>/data/raw \
OPSI_PM_AIB_DIR=<worktree with AIB outputs>/data/processed/outputs/aib \
OPSI_PM_EVIDENCE_DIR=<evidence worktree>/outputs/evidence_base/tables \
Rscript scripts/57_build_portfolio_graphite_inputs.R
```

A missing optional source is skipped and recorded in `inputs_manifest.json`; it is never filled in.

## What the four sources gave

| Field | Candidate | Basis | Status |
|---|---|---|---|
| Credit subsidy rate, graphite anode loan | **0.078** | DOE ATVM loan to Novonix Enterprise South, FY2025: US$692m face, US$53.8m subsidy cost (USAspending via the federal spending tracker) | observed, one loan |
| Credit subsidy rate, ATVM programme | 0.121 weighted (p10–p90: 0.008–0.123) | 12 DOE loans, US$32.6bn face | observed |
| Credit subsidy rate, LPO Title 17 (1703/1705) | 0.025 weighted (0.000–0.123) | 39 loans, US$44.9bn | observed |
| Credit subsidy rate, LPO 1706 | 0.003 weighted (0.000–0.083) | 20 loans, US$69.3bn | observed |
| US graphite capacity, existing | **13,100 t/yr** (10,434 operational + 2,666 built, not yet online) | GCIM `mfg_ind_capacity`, Q4-2025 data | estimated |
| US graphite, under construction | 14,500 t/yr | GCIM | estimated; counterfactual only with a completion probability |
| US graphite, announced | 6,899 t/yr | GCIM | estimated; **not** capability, excluded from baseline |
| China share of allied-coalition supply, synthetic anode graphite | 0.63 | AIB stress test `china_100` (1 − static coverage), AIB run 2026-11-26 | repo output |
| Allied coverage after a China cutoff, synthetic anode graphite | 0.37–0.41 | AIB stress test, existing network, production-constrained | repo output |
| China share of supply, natural graphite | 0.52 | same | repo output |
| Allied coverage after a China cutoff, natural graphite | 0.49–0.52 | same | repo output |
| US anode graphite demand (cell-plant feedstock) | **114 kt (2025), 586 kt (2030), 734 kt (2035)** central; bands below | GCIM US cell capacity × utilisation × intensity | estimated, with judgement inputs |
| Additionality | **gap** | Evidence Base `P-investment_additionality` is empty | gap |

`evidence_priors.csv` lists ten Evidence Base parameters, all AI-provisional and not yet reviewed:
- **Have estimates:** the investment elasticity (Zwick–Mahon, 3.69), the battery learning elasticity (−0.113), tariff pass-through, downstream employment effects of input tariffs, and short-run input substitution.
- **Empty in the Evidence Base:** investment additionality, public-finance additionality, project completion probability, interaction effects and administrative cost.

## Caveats found while extracting

- **Syrah Vidalia shows only US$5.6m face** (ATVM, FY2022, rate 0.119) in the award table. DOE's announced loan was much larger (about US$100m, to verify), so the table seems to hold a modification rather than the original obligation. It is excluded from the graphite candidate.
- **Project Vault (EXIM, FY2026) appears under two award keys:** US$5.5bn at +0.35% and US$4.5bn at −0.43%. It is probably one facility plus a modification. It is not a graphite loan and is not used.
- **GCIM does not define its "Graphite" product** (natural flake, spherical, synthetic or anode-grade). Check the 13,100 t/yr against company capacities before using it as `baseline_domestic`.
- **GCIM "EAM" combines cathode and anode active material, and the US figure (about 1,000 kt/yr existing) looks implausibly large.** It is not used.
- **AIB coverage is a share of allied-coalition demand in trade value, not US demand in tonnes.** It is a check on the domestic/partner/adversary split, not the split itself.
- **The six AIB shocks are identical for graphite** (`largest_*` = China), so only `china_100`, `china_50` and `diversify_benchmark` are distinct.
- **Negative EXIM subsidy rates** (fee income exceeding expected losses) are kept and counted in `n_negative`.

## Demand (added 2026-12-10)

**Definition.** The graphite that US cell plants need as anode feedstock: cell output (GWh) × graphite intensity (t/GWh). This is what a domestic resilience floor protects. Graphite embedded in imported cells is a different measure and is shown only as context.

| Input | Value | Source |
|---|---|---|
| US battery cell capacity | 228 GWh/yr operating; 487 incl. built-not-yet-online; 538 under construction; 118 announced | GCIM `mfg_ind_capacity`, Batteries / Cells |
| Intensity | 1,000 t/GWh central (800–1,100) | IEA Critical Minerals Dataset 2026: EV battery-grade graphite 2025 = 1,199 kt. IEA [Global EV Outlook 2026](https://www.iea.org/reports/global-ev-outlook-2026/electric-vehicle-batteries): EV battery deployment 2025 = 1.2 TWh. The range is a judgement for chemistry mix and silicon blending |
| Utilisation | 2025: 0.4 / 0.5 / 0.65; 2030: 0.5 / 0.65 / 0.8; 2035: 0.6 / 0.75 / 0.85 | **Judgement, bounded by IEA.** IEA GEVO 2026 p.144: plants take "more than 5 years" to reach nominal output. pp.96–97: US deployment was about 180 GWh in 2025, so output from the 228 GWh operating must be under about 0.79 |
| Pipeline completion by 2030 / 2035 | Under construction 50–100%, announced 0–80% | **judgement** (same file) |

| Year | Low | Central | High | Domestic supply (IEA) | Domestic share of central demand |
|---|---|---|---|---|---|
| 2025 | 73 kt | 114 kt | 163 kt | 13.1 kt | ~11% |
| 2030 | 302 kt | 586 kt | 953 kt | 14.7 kt | ~2.5% |
| 2035 | 394 kt | 734 kt | 1,046 kt | 15.3 kt | ~2.1% |

- **The base year counts only operating plants;** built-not-yet-online plants count from 2030.
- **The band is wide on purpose.** Low, central and high combine the matching completion, utilisation and intensity cases, so the low and high rows are joint extremes, not confidence intervals.
- **Context (consumption side).** US EV battery deployment was about 10% of 1.2 TWh in 2025 (IEA), roughly 120 GWh or about 120 kt of embedded graphite before storage. That is the same order of magnitude as the central 2025 feedstock figure, which is a useful plausibility check.
- **The domestic supply figures agree.** IEA's US battery-grade graphite supply (13.1 kt) matches GCIM's 13,100 t/yr, and IEA projects only 14.7 kt by 2030. GCIM's under-construction capacity (14,500 t/yr) would roughly double that if it is completed.
- **Observed US cell output is still a gap.** IEA's regional output figures come from licensed Benchmark data. The 2025 utilisation is therefore bounded, not observed.
- **Chemistry split is still a gap.** US cells are mostly nickel-based: outside China almost 80% of EV batteries used nickel chemistries (GEVO 2026 p.149). The intensity range still reflects the global, LFP-richer mix. `config/portfolio/pilot_us/graphite_demand.yml` has `nmc_t_per_gwh` / `lfp_t_per_gwh` slots; filling both switches the model to a mix-weighted intensity. The Argonne BatPaC/GREET composition tables are the intended source, but they could not be fetched automatically.

## US imports by origin (2024)

From the Comtrade pull `data/raw/allied_comtrade_energy_data.csv`, which covers all partners: partner sums equal the World totals.

| HS code | Total | From China | China share (tonnage / value) | Next largest |
|---|---|---|---|---|
| 3801.10 synthetic (incl. coated anode powder) | 115.7 kt, $431m | 85.9 kt | 74% / 66% | MEX 5.4 kt, ESP 5.6 kt, FRA 5.0 kt, KOR 3.8 kt |
| 2504.10 natural flake / spherical | 63.7 kt, $142m | 25.8 kt | 40% / 66% | CAN 10.5 kt, MDG 8.4 kt, MOZ 7.9 kt, MEX 7.4 kt |
| 3801.90 preparations | 6.7 kt, $27m | 0.6 kt | 10% | MEX 2.2 kt, CAN 2.1 kt, KOR 1.2 kt |
| All three | 186 kt | 112 kt | 60% / 63% | |

- **These codes include non-battery graphite** (electrode stock, refractories, lubricants), so the anode-grade share of each code is unknown.
- **China's value share is higher than its tonnage share for natural graphite** (66% vs 40%). That suggests the Chinese material is the processed, spherical grade, while the African and Canadian flake is raw.
- **The adversary class is a scenario choice** (default China). Partner imports are not ownership-screened; Indonesian and Moroccan anode capacity, for example, may be Chinese-owned.


## What is still needed for a first calibrated graphite run

1. **Plant economics** for 2–3 representative US anode plants: capex, capacity and opex from Novonix, Syrah and others (10-Ks and DOE announcements). Run them through `pm_derive_intervention()` to get additionality and fiscal cost together.
2. **Anode-grade share of the import codes.** The split by origin is done; see the imports section above. What remains is how much of each code is battery-grade: needed are US customs 10-digit lines or industry data.
3. **Partner options.** GCIM shows existing graphite capacity in Mozambique (558 kt/yr), Madagascar (164 kt), Tanzania (40 kt), Germany (25 kt), Austria (20 kt) and Norway (10.5 kt). These are the physical basis for `US_GRA_IDN`/`US_GRA_JPN`-type options. Ownership is not screened (the ownership table covers batteries only).
4. **NEIS judgement:** see [GRAPHITE_NEIS_DECISIONS.md](GRAPHITE_NEIS_DECISIONS.md).
