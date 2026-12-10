# Portfolio allocation model: repository audit and data readiness

Audit date 2026-12-09, against `origin/main` 443c53de. The audit was read-only: no existing data or methodology was changed.
The machine-readable gap lists come from `scripts/56_build_portfolio_pilot_us.R` and are written to `outputs/portfolio/pilot_us/`:
`data_gaps.csv`, `gap_catalogue.csv`, `capabilities_derived.csv` and `policy_baseline.csv`.

## 1. Where the inputs live

Paths are relative to the repo root unless they start with `osi-worktrees/`.

| Input | Path | Vintage | Tracked? |
|---|---|---|---|
| US strategy memo (narrative) | `dashboard/public/data/country/memo-USA.9a16e739.md` | Data as of 2 Dec 2026 | yes |
| US memo facts (machine-readable) | `dashboard/country-memos/USA/brief.facts.json`: 66 cells with layers. Fields: `choice, fence, need, siv, cp, share, china_share, trusted_share, coercive_*, substitutability, reconstitution, evidence, confidence, partners, aib_status, delivery` | posture 2026-12-02, AIB run 2026-11-26, commit 0c79f765 | yes |
| Strategic position table | `osi-worktrees/rebuild/data/rb/processed/outputs/strategic_position_tbl.csv` (14.5k × ~450) and `strategic_posture_layers_tbl.rds` | matches the 2 Dec release; a 7 Dec rerun is in `osi-worktrees/yao` | no (sibling worktrees) |
| Six-stage taxonomy and vocabulary | `config/supply_chain_stages.yml`, `data/reference/posture_node_attributes.csv`, `docs/strategic_position.md` | 2026-10-26 | yes |
| Federal spending ledgers | `outputs/federal_spending/*.csv.gz`. The five ledgers are appropriated, obligated, outlaid, loan face/subsidy, and tax expenditure; they are never summed | built 2026-12-07 | yes |
| IPS US policy records | `data/reference/industrial_policy/us_pilot/records.yml` (123 records), `dashboard/public/data/policy-strength/policy-strength.json` | methodology 0.9.0 | yes |
| Instrument vocabulary | `config/industrial_policy/instruments.csv` (32), the `fit_*` matrices, `config/partnership_instruments.csv` (20), `config/posture_policy_design.csv` | | yes |
| Trade measures in force | `data/dec4_2026_policy_snapshot.csv` (232, 301, MIP, AD/CVD) | 2026-12-04 | yes |
| AIB compacts | `dashboard/public/data/aib/compacts.*.json` (37 compacts) | 2026-11-25 | yes |
| AIB stress test, investment hosts, observed supply | `osi-worktrees/cib/data/processed/outputs/aib/`: `allied_trade_stress_test.csv`, `allied_investment_partnerships.csv`, `aib_observed_supply.csv`, `aib_compact_nodes.csv` | 2026-11-26 | no |
| Development partnerships | `dashboard/public/data/country/devpart-USA.*.json` | as_of 2026-10-30 | yes |
| Agreements and partner evidence | `data/reference/partnership_agreements/curated_agreements.csv`; `data/reference/partnership_evidence/policy_evidence.csv` (status: operating, under construction, announced, signed...) | | yes |
| Ownership and export controls | `data/reference/ownership/capacity_owner_shares.csv` (batteries only); `data/reference/export_controls/export_controls_ledger.csv` (64 rows) | 2026-12-01 | yes |
| Capacity (existing vs announced) | GCIM `data/raw/GCIM_Investment_Capacity_aggregated.xlsx`, sheet `mfg_ind_capacity` (operational / under construction / announced) | Q4-2025 data | raw (OneDrive) |
| US facility locations | `Electro-Industrial-Geos/data/raw/clean_investment_monitor_q3_2026/manufacturing_energy_and_industry_facility_metadata.csv` (status, capex, lat/long; no capacity) | 2026 Q2 | sibling repo |
| Clusters, prices, interconnection | `Electro-Industrial-Geos/outputs/cluster_index.csv`, EIA-861M, LBNL queue | 2024–2026 | sibling repo |
| Minerals | USGS MCS 2026 (`osi-worktrees/cib/data/raw/MCS2026_World_Data.csv`) | 2026 | no |
| Input-output | none: no BEA input-output tables in OSI | | gap |

## 2. Readiness by category

1. **Available and directly reusable**
   - AIB choices at step and layer level, fences, need, SIV, CP, supply shares, partners and evidence/confidence for every pilot capability except advanced manufacturing R&D.
   - Federal spending ledgers by tech × stage × archetype × FY.
   - IPS policy records for the existing-policy inventory.
   - The instrument vocabulary.
   - Trade measures in force.
   - AIB compact ids and members.
   - Export-control events.
2. **Available but needs a transformation or crosswalk**
   - Pilot capability → repo cell and layer (`config/portfolio/pilot_us/capability_map.csv`, done).
   - AIB `node_id` ↔ cell and layer (HS6 dictionary).
   - GCIM product → pilot capability.
   - IPS `instrument_archetype` → model `instruments`.
   - `posture_policy_design.csv`, whose instruments are free text, → instrument ids.
   - Spending tags of legally committed vs reformable lines.
3. **Can be estimated from existing data**
   - Baseline trusted, partner and adversary supply in physical units, from GCIM capacity, USGS and AIB observed supply.
   - Demand targets, from IEA pathways and deployment need.
   - Disruption survival factors, from the AIB stress-test coverage by shock.
   - Observed credit subsidy rates, from the LPO award ledger (subsidy cost ÷ face value).
   - Lead-time priors, from AIB `reconstitution`.
4. **Needs external empirical evidence**
   - Additionality and investment-response parameters (evidence register EV-LIT-ZWICK, CRISCUOLO, GERARDEN; EV-RESP-LOGIT).
   - Price paths and volatility for NdPr and graphite.
   - Plant capex and opex.
   - Tariff pass-through.
   - Lifecycle emissions intensities.
5. **Needs new project-level research**
   - Representative plant economics for each pilot capability.
   - Partner benefits and outside options.
   - Price-floor design and tail liabilities.
   - Interaction effects (for example GOES supply × transformer demand aggregation).
   - Ownership of graphite and rare-earth capacity outside the US.
6. **Needs explicit policymaker or expert judgement**
   - Resilience floors (the share of critical demand to protect).
   - Which disruption cases to stress.
   - The discount rate and excess burden.
   - Institutional delivery capacity.
   - Statutory authority: every `authority` entry is provisional until legal review.
   - Partner credibility thresholds.
   - Normative weights, if any.

## 3. Pilot status (2 Dec 2026 memo)

| Capability | Repo cell / layer | Choice (layer \| step) | Evidence | Caveat that matters for the model |
|---|---|---|---|---|
| REE separation | electric-vehicles-refining | Secure (step) | medium | The Wind refining layer `ree-separation` is Catch Up. REE and battery refining share a 94% China share (overlapping HS codes) |
| REE magnets | electric-vehicles-components / ree-magnets | Secure \| Preserve | medium | Named-layer vs parent-step conflict. The Wind-components magnets layer is Preserve |
| Graphite | batteries-refining / bess-anode | Secure \| Secure | medium | Cell shared with cathode and lithium chemicals, so spending and trade cannot be split by layer |
| Cathode | batteries-refining / bess-cathode | Catch Up \| Secure | medium | Named-layer vs parent-step conflict |
| Cells and packs | batteries-assembly / bess-cells | Preserve | medium | The firmware and comms layers in the same step are Secure |
| GOES | electric-grid-refining / goes | Secure \| Watch | high | Named-layer vs parent-step conflict |
| Large power transformers | electric-grid-assembly / grid-transformers | Preserve | medium | Basket includes switchgear and cables; just above the bar |
| Advanced nuclear manufacturing | nuclear-components / nuc-fuel-fab | Preserve | medium | No SMR id; boiler and turbine parts mixed in; weak capacity evidence |
| Storage deployment | batteries-deployment | Accelerate | medium | No stationary-storage AIB node |
| Transmission | electric-grid-deployment | Watch | none | Treated as a horizontal enabler; no transmission id |
| Advanced manufacturing R&D | none | none | none | No repo id |

Thirty-seven candidate packages are curated. They include Watch and Partner alternatives (sourcing from AUS, KOR, JPN), "no additional cell support" and a reallocation option. **None** of them yet has its core quantitative parameters: earliest start, lead time, life, gross capacity and additionality. The pilot therefore produces the capability table, the existing-policy baseline, the institutional feasibility table and the gap report, and runs **no** calibrated optimisation. This is deliberate. The model refuses to run on invented numbers.

## 4. Highest-value next data steps (ranked by effect on results)

1. **Physical demand and baseline supply by capability.** Sources: GCIM `mfg_ind_capacity` (US rows, by status), USGS MCS, AIB observed supply. Without these, no resilience floor can be evaluated.
2. **Representative plant economics for graphite, REE separation, magnets and GOES**, using DOE Liftoff reports and company filings. Run them through `pm_derive_intervention()` to get fiscal cost and additionality jointly.
3. **Observed federal credit subsidy rates and LPO terms**, from `awards_classified.csv.gz`: loan face vs subsidy cost by programme.
4. **Disruption survival by node**, from the AIB stress test. Map `shock_id × node` coverage to `disruptions` rows.
5. **Legal review of the authority column.** Start with DPA Title III price floors beyond rare earths, DFC eligibility for high-income partners, pooled transformer procurement and capacity reservation.
6. **Committed vs reformable tags** on the federal spending baseline, which enable budget-reallocation scenarios.
