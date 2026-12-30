# EV packs and vehicle assembly: scoping note (2026-12-18)

**Status (2026-12-20): phase 1 built.** The user decided three things on 2026-12-18:
1. Lost EV output is a **valued outcome**, not a floor.
2. EV cell demand is **rebased to US-assembled EVs, including exports**.
3. The scope is **light-duty only**, with MHDV as a line item.

The scoping text below is kept for the record. Where it differs, "What was built" overrides it.

## What was built (phase 1)

There is no separate vehicle or pack stage. The value term sits on the two cell stages. In the scoping note's terms, packs are folded into cells, and the "slim vehicle stage" became coefficients on the cells.

- **Demand basis.** `segments.ev.gwh` holds cells for US-assembled EVs plus exports:
  - central 150 / 230 GWh in 2030 / 2035 (was 220 / 270);
  - a new `--demand=export` case of 165 / 257;
  - net_zero 370 / 810.
  - Derivation: `research/ev_demand_basis.md`.
- **Allocation assumption.** Cells reach US vehicle lines in proportion to demand, so a shortfall in a cell stage stops the EV share of it.
- **Coefficients** per GWh of cell shortfall in resilience year *y* (`pm_vehicle_coef`, `R/portfolio/pm_outcomes.R`):
  - **Vehicles lost (thousand)** = cutoff years × `vehicle_lost_share` × `vehicles_k_per_unit_<y>`.
    - `vehicles_k_per_unit_<y>` = EV share of the stage's demand in *y* × 1000 / kWh per vehicle (75 NMC, 70 LFP; MHDV GWh counted as LDV-equivalents [J]).
  - **Value lost ($m)** = vehicles lost × value added per thousand vehicles ($19.1m) × `vehicle_social_share`.
- **Parameters** (`vehicles` block in `battery_chain.yml`):

  | Parameter | 1-year cutoff | 3-year cutoff | Basis |
  |---|---|---|---|
  | `lost_share` | 0.53 | 0.68 | 0.75 of the shortfall reaches output × (1 − catch-up); catch-up is netted here only |
  | `social_share` | 0.85 | 0.5 | 1 − share of labour and plant redeployed [J] |

  The product, 0.45 / 0.34, matches `research/ev_cutoff_value.md`.
- **Model** (`R/portfolio/pm_model.R`):
  - `vkept[cell stage]` ≤ trusted supply, with an upper bound of demand. Supply above demand keeps no extra vehicles.
  - Value kept = Σ coefficient × `vkept`. Value at risk = Σ coefficient × demand, i.e. the loss if no trusted cells reached EV lines.
  - The kept variables carry no cost, so they change nothing unless a scenario uses them:
    - `weights: {vehicle_value: w}`, in the weighted objective;
    - `epsilon: {vehicle_loss_max: $m}`;
    - `epsilon: {vehicle_loss_max_share: s}`, a share of value at risk.
- **Reporting** (`pm_vehicle_report`, `pm_flow_max` modes `vehicle` / `vehicle_baseline`):
  - The portfolio is held fixed and the floors are relaxed. Trusted inputs then go wherever they keep the most EV value, both as solved and with no new policy.
  - Columns in `outcomes.csv`: `ev_value_at_risk_usd_m`, `ev_vehicles_lost_k`, `ev_value_lost_usd_m`, the `_baseline_` versions, `ev_value_protected_usd_m` and `ev_value_lost_expected_usd_m_per_yr` (p × value lost).
  - This allocation can differ from `stage_coverage.csv`, which weights every flow equally. The climate report works the same way.
- **Scenarios** (template):
  - `EVVALUE_EXPECTED_2035`: weighted objective with fiscal 1 and vehicle value AUTO.
    - AUTO = annual cutoff probability (0.05) × the PV annuity over 2034–2052 at 3%, which is 0.60. The value kept is tested in 2035 for cutoffs in 2034–43 and in 2045 for 2044–52 (`vehicles.value_periods`), because allied purchases and stockpiles arrive in 2034 and ten-year purchases lapse after 2043.
    - Until 2026-12-22 the weight ran from 2031 (0.73) on the 2035 result alone, which credited protection before it existed and after purchases had lapsed.
  - `EVLOSS30/20/10_2035`: least federal cost with value lost ≤ 30 / 20 / 10% of value at risk.
- **Related changes:**
  - `deploy_avoided_mt_per_unit` (the climate term) is now derived from each year's EV/storage mix (`_2030` keys), instead of being fixed at the old EV shares.
  - The NMC cell plant was added to the uncertainty draws.
  - A jobs/emissions lookup that misaligned when a stage had no production-emissions value is fixed.
- **Not built:**
  - EV-earmarked stockpiles or offtake;
  - a partner §232 duty;
  - a vehicle floor (design b);
  - the duty corrections below.


The question is: what policy keeps US EV production running through a China supply cutoff, and what does it cost?

Today the battery chain stops at cells. EVs enter the model only as cell demand, plus a price response to tariffs.

**Research notes.** Each has an adversarial verification section, and its corrections override the note's own figures.
- `outputs/portfolio/pilot_us/battery_chain/research/ev_packs.md`
- `ev_vehicles.md`
- `ev_cutoff_value.md`

Tags: [S] sourced, [D] derived, [J] judgement.

## What the research says

1. **Packs are not a security bottleneck.**
   - Pack assembly is cheap and quick to build: about $15m/GWh (range 5–40), against $60–110m for cells.
   - It needs about 22 jobs/GWh and takes about 1.5 years to stand up [D/J, ICCT ID-255 Table 1; FEV].
   - It is captive: most pack GWh sits at a cell plant or a vehicle plant [D, NAATBatt Sep-2026 module-pack sheet].
   - The non-cell cost is about $26/kWh for BEV packs, 25% of pack cost [D, BNEF 2026: pack $104, cell $78].
   - In a cutoff, the constraint at pack level is cell supply and re-qualifying a new cell (1–2 years [J]), not pack lines.
   - **Implication:** a separate pack floor adds model size without changing answers. Packs belong in the model as a cost, jobs and credit adder on EV cells.
2. **US EV assembly is much smaller than the model's EV cell demand.**
   - US BEV production is about 1.0M vehicles a year, roughly 90 GWh [D: Cox sales − Comtrade 870380 imports + exports]. The Q3 2026 run-rate is about 95 GWh/yr.
   - Imports are about 34% of BEV sales (IEA: about 40% of BEV+PHEV).
   - The model's 2030 EV cell demand is 220 GWh. That is consistent with BNEF's 17% sales share (about 215 GWh of EV sales), but only if every EV sold is made in the US.
   - EV share is running at 6–6.5% since 30D ended on 30 Sep 2025. OEMs have taken about $70bn of EV write-downs and moved lines to ICE or hybrid.
   - **Implication:**
     - For a vehicle stage, demand should be **US-assembled** EVs: lower than sales, and falling short of 220 GWh unless the import share falls.
     - The current EV cell demand may also be high. This is a separate question for the demand inputs (see "Decisions").
3. **The binding constraint on US EV assembly today is demand and policy, not supply.**
   - A cutoff hits assembly mainly through cells and materials, which are already in the model.
   - The direct China link is small: GM's Fairfax Bolt runs on CATL cells, and that line is ending.
   - Other exposures are outside this scope: NdFeB magnets (Ford idled the Explorer line for a week in May 2025), power electronics and chips.
4. **Chinese finished EVs are zero supply, not a price-elastic source.**
   - Duties are 100% (301) plus 25% (232; the stacking is unverified).
   - The BIS connected-vehicle rule bars China/Russia-nexus OEMs from MY2027, even for US-built vehicles.
   - The trade lever that matters for vehicles is §232 on **partners**: 15% all-in for Japan, the EU and Korea; USMCA content is exempt. The trade module has no partner duty today.
5. **Valuing a lost vehicle.**
   - US value added is about $19,100 per electric car, range $10,000–21,000: assembler, parts makers and all other US suppliers. The low end counts only the assembler and parts makers. Source and method: [STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md). *Before 2026-12-23 this used the same figure as an upper bound, from industry value added divided by vehicles built.*
   - Social-loss share [J]: about 0.6 in year 1 and 0.3 in year 3, as lines convert to ICE or hybrid.
   - About 65% of buyers of a lost BEV buy ICE or a hybrid instead [J]. The emissions are already counted by the deployment module; do not count them twice.
   - Tax losses, layoffs and multipliers are transfers or secondary effects, so they are left out of national cost.
   - Conversion: 1 GWh ≈ 11,100 BEVs, or about 4 days of all US BEV output.
   - There is no observed estimate of vehicles lost per GWh of cells lost. The chip shortage (more than 2M US units lost in 2021–22; Fed FEDS note, Sep 2026) is the closest analogue. It shows scarce inputs going to high-margin trims first.
6. **Vehicle-stage policy levers are thin after OBBBA.**
   - 30D and 45W have ended.
   - **45X module credit:** $10/kWh, phasing out after 2032.
     - From 2027, stacking cell and module credits needs at least 65% US-made primary components integrated in the same facility, so packs made with allied cells lose the stacked credit by statute.
     - Captive OEM pack lines may not qualify at all, because the credit needs a sale [J].
   - **DOE conversion grants:** these now fund ICE and hybrid conversion.
   - **LPO loans:** Rivian cut to $4.5bn; BlueOval SK being reduced after the JV split.
   - **Instruments that act in a cutoff:** a cell or pack stockpile sized in days of assembly, and allied cell offtake earmarked for EV lines.

## Correction found in passing: the current duty stack

The pack research read the CBP forced-labour HTS list (23 Jul 2026). It found that **8507.60 is not in the general exemption (9903.05.86)**.
- The 12.5% forced-labour 301 therefore applies to Chinese storage and other Li-ion cells and packs (8507.60.0030/.0090), giving 40.9% in total.
- EV batteries (.0010) are under §232 and stay at 53.4% (3.4 MFN + 25 + 25). The 30.6% "collected" figure needs re-deriving.

| Regime | Duty | Model now | Research says |
|---|---|---|---|
| `current` | `cells_lfp` (mostly storage) | 0.284 | ≈ 0.409 |
| `excess_capacity` | proposal | +20 points on top of the forced-labour 301 | up to 20% *including* the 12.5% forced-labour 301, so about +7.5 points (not final) |

So `current` understates LFP cell duties and `excess_capacity` overstates them. The direction of the phase 2 finding (no tariffs is cheapest nationally) should hold, because a higher LFP duty raises the national cost of `current`. But the tables in BATTERY_CHAIN.md need a rerun.

Before changing the config, confirm against the current Chapter 99 annex (FR 2026-15181). The CIT challenge is pending.

## Design options

These come from the code read. File references are to `scripts/61_build_portfolio_battery_chain.R` and `R/portfolio/`.

- **(a) Pack stages with floors; vehicles as a tracked outcome.**
  - Pack stages `US_PACK_NMC` and `US_PACK_LFP` are linked to cells. Vehicles at risk = demand − trusted supply.
  - About 2–3 days of code.
  - Not recommended in this form: the research says packs do not bind.
- **(b) Vehicle-output floor fed by packs and cells (Leontief).** About 5–7 days. Two new model features:
  - **Domestic-only coverage**, so that imported vehicles do not count.
  - **Segment reservation**, so that a vehicle floor cannot take cells that the cell floor credited to storage.
  - Use this only if "X% of US EV output must survive" is itself the policy target.
- **(c) Vehicle output as a valued objective term.**
  - A new `pm_va_coef`, mirroring the transition-potential term: cutoff years × forgone share × value added × social share.
  - It is added to the weighted objective and as an epsilon row.
  - About 2–3 days on top of a tracked vehicle stage.

**Recommended [J]: (c) on a slim tracked vehicle stage, with packs folded into cells.**

1. **Vehicle stage.** `US_EV_LDV` in thousand vehicles:
   - demand = US-assembled EVs;
   - linked to NMC and LFP cells by kWh per vehicle and the year's chemistry share;
   - no floor; coverage counts domestic output only.
   - MHDV is a small line item: about 0.5–4 GWh/yr, far below LDV.
2. **Packs as an adder on EV cells.** These items attach to the EV share of the cell stages, not to a new stage:
   - the non-cell cost of $26/kWh;
   - pack jobs of about 22/GWh, less the share already in the 60/GWh cell figure;
   - 45X module credit options.
3. **Value term.** Value added at risk enters the objective as an expected loss. It uses the existing 5% annual cutoff probability, or an epsilon floor on vehicles lost.
4. **New levers:**
   - EV-earmarked cell and pack stockpiles, sized in assembly days;
   - allied cell offtake tied to EV lines;
   - flexible-line conversion grants, which turn lost EVs into ICE or hybrid output and so cut the social-loss share.
5. **Trade (later phase):**
   - a `partner_duty` by stage (§232 at 15% on Japan, Korea and EU packs and vehicles);
   - Chinese EVs treated as zero supply;
   - foreign rent made net of partner-duty revenue.

## Traps to handle

- **Segment reservation.** Today's cell floors credit storage and EV cells from one pool. Any vehicle measure must state which cells it draws, or "80% cells + vehicles" double counts.
- **Report-mode units.** `pm_flow_max` weights every flow by 1. A stage in thousand vehicles would win shared cells in reported coverage, so weight by 1/D.
- **No double counting:**
  - If vehicles carry avoided emissions, remove EV from the cell `deploy_avoided_mt_per_unit` values.
  - Pack jobs partly overlap the 60 jobs/GWh cell figure.
- **One kWh-per-vehicle value.** `trade.ev.pack_kwh` (89) must become the single source of truth.
- **Silent zeros.** A missing regime key means an untariffed stage. New stages must be added to every regime, the sensitivity cases and the uncertainty groups.
- **Checkpoint hashes.** Scripts 63, 64 and 65 hash a hard-coded file list; any new config or data file must be added. `graphite_demand.yml` is already missing.
- **YAML numbers.** `3e9` parses as character and `3000000000` as NA. Write `3.0e+9`.
- **Residual demand goes to the adversary.** For vehicles, set the import share explicitly as partner, or use domestic-only coverage.

## Data plan

| Need | Source | Licence | Status |
|---|---|---|---|
| Pack plants (owner, status, co-location) | NAATBatt Sep-2026 module-pack sheet (in `data/raw/naatbatt`, not yet ingested) | free with notice and credit | about 25 OEM rows need a manual clean |
| US EV production by plant / OEM | S&P, Wards | paywalled | gap; derive nationally from sales − imports + exports |
| EV and pack imports by origin (870380, 870360, 8507.60.0010) | Census API | public domain | needs a free Census API key |
| Value added and jobs, NAICS 3361/3363 | BEA GDP by industry, I-O tables; BLS | public domain | to extract |
| Pack cost adder, kWh per vehicle | BNEF press release; IEA GEVO 2026 | public press release; report CC BY 4.0, data under IEA terms | done |
| Cell buffer days, vehicles lost per GWh | none | – | judgement (3–30 days; 0.6–0.9 of a shortfall becomes lost vehicles in year 1) |
| MHDV kWh and volumes | ICCT HDV spotlight; CALSTART | licence to confirm | thin |

## Decisions needed before building

1. **Floor or value.** Should vehicles be a valued outcome (recommended) or a hard floor (design b)?
2. **EV demand basis.** Should cell demand stay at 220/270 GWh, or be rebased to US-assembled EVs under the post-credit outlook? This changes every existing result.
3. **Scope.** LDV only with an MHDV line item (recommended), or full MHDV?
