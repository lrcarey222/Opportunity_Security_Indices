# Portfolio allocation model: prioritised research and data-acquisition backlog

Status 2026-12-10: P4 (observed credit subsidy rates) is done, and P1 (US graphite baseline) and P6 (graphite disruption coverage) are partly done. See [GRAPHITE_INPUTS.md](GRAPHITE_INPUTS.md).

The backlog is ordered by expected effect on what the model selects, divided by effort. Items P1–P3 are what would let the first calibrated US runs happen, covering graphite, REE separation and magnets, and GOES.

| # | Item | Why it matters | Source / method | Effort | Unblocks |
|---|---|---|---|---|---|
| P1 | Physical demand and baseline supply (domestic / trusted partner / adversary) for each pilot capability, 2027–2036 | Every resilience floor and gateway depends on it. The repo's trade shares are not capacity | GCIM `mfg_ind_capacity` (operational vs under construction vs announced), USGS MCS 2026, AIB `aib_observed_supply.csv`, IEA pathways | M | `capabilities` |
| P2 | Representative plant economics: capex, opex, utilisation, prices and price CV, for graphite anode, REE separation, NdFeB magnets, GOES and LPT | Turns packages into fiscal cost and additional capacity in one consistent step (`pm_derive_intervention`) | DOE Liftoff reports, company filings, technical studies; price data licence check | L | `interventions` (core) |
| P3 | Estimating the investment-response parameters (θ, σ, λ) | Additionality drives whether support is justified at all | Announced→operating conversion in CIM vs project NPV proxies; Zwick-Mahon and Criscuolo et al. as priors (verify) | L | additionality |
| P4 | Observed federal credit subsidy rates and loss experience | Turns loan and guarantee packages into budget cost | `outputs/federal_spending/awards_classified.csv.gz` (face vs subsidy cost), OMB Credit Supplement | S | loans/guarantees |
| P5 | Legal review of authorities (`authority_status`) | Institutional feasibility is a binding constraint, and is currently provisional | NEIS domestic policy research and counsel. Priority questions: DPA price floors beyond REE, DFC high-income eligibility, pooled transformer procurement, capacity reservation, the post-P.L. 119-21 state of LPO/45X/48E | M | institutional scenarios |
| P6 | Disruption survival factors by node and partner | Robust resilience requirements | AIB `allied_trade_stress_test.csv` coverage by `shock_id`; export-control ledger; ownership data | M | `disruptions` |
| P7 | Committed vs reformable tags on the spending baseline | Budget-reallocation scenarios need them | Federal spending tracker + statute (`legislation_provisions.csv`) | M | `policy_baseline`, reallocation |
| P8 | Ownership and upstream dependence of partner capacity (graphite, REE) | Partner options can fail under correlated disruptions | Extend `capacity_owner_shares.csv`; CM-FDI | M | partner survival |
| P9 | Partner benefits, fiscal contributions and outside options for compacts C05, C10, C12, C22 and C29 | Participation constraints and the interoperability dividend | AIB investment partnerships (host gains), partner budgets, `policy_evidence.csv` | L | dividend |
| P10 | Interaction evidence: GOES × transformer demand, transmission × graphite power cost, deployment × cell learning | Complementarities must be evidenced, not assumed | Project-level studies; Li et al. and Gerarden as analogues | L | `interactions` |
| P11 | Price paths and tail liabilities for NdPr and graphite floors | Price-floor expected cost and p95 exposure | Price history (licence) → `pm_price_floor()` | M | price floors |
| P12 | Downstream cost pass-through of tariffs (GOES → transformers; graphite → cells) | Conflict costs and affordability | Flaaen-Pierce and Fajgelbaum et al. (verify); BEA input-output tables (not yet in repo) | M | conflicts, afford_pv |
| P13 | Verify every literature entry in `config/portfolio/evidence_register.csv` against the original paper; extract effect sizes with their context | Citations are recalled, not yet verified | Library access | M | evidence quality |
| P14 | Capability definitions for transmission and advanced manufacturing R&D | No repo id; benefits are option value and spillovers | NEIS framework decision | S | enablers |
| P15 | Production-network layer: BEA input-output and import matrices, OECD ICIO | Network effects beyond explicit dependencies | BEA / OECD downloads | L | `network_dependencies` |
| P16 | Regional geography: clusters, interconnection headroom, workforce | Resource constraints (`resources`) | Electro-Industrial-Geos `cluster_index.csv`, LBNL queue, QCEW | M | `resources` |
| P17 | Historical backtest: 2022–2025 IRA/IIJA manufacturing support vs CIM outcomes | Validates investment response and additionality | CIM facility metadata + federal spending tracker | L | validation |
| P18 | US LFP demand: EV LFP share, storage GWh and duration, 2030–35 | LFP is about $14bn of the $16bn cost of 80% trusted cells; the EV share (20%/30%) and the 3.8 h duration are judgements | S&P / Benchmark NA chemistry outlook, EIA-860 storage, LBNL; a `--demand=low` run | S | battery chain demand |
| P19 | Electrolyte (LiPF6), separators, copper foil, Ni/Co sulphates and FePO4 as chain inputs | Possibly binding untraced Chinese inputs for partner and US cells | Comtrade + company capacity; add as `chain_links` rows. NAATBatt (2026-12-13, research/naatbatt.md): US liquid electrolyte is about 167 kt operating, all Korean- or Japanese-owned, and about 500 kt Chinese-owned is under construction or planned. LiPF6 salt is not covered. | M | chain links |
| P20 | Partner supply to the US by plant (Korean/Japanese/Canadian pCAM, NMC and LFP cathode to US cell plants) | Partner baselines are judgement (85 / 140 / 65 kt) | Company filings, US 3824.99 imports by partner, supply contracts. Canadian capacity from NAATBatt (NextStar 49.5 GWh, PowerCo, Vianode, NMG, Nemaska and other converters) needs a Canada-specific partner lever; see research/naatbatt.md | M | baselines |
| P21 | Cost of meeting the 45X material-assistance thresholds (60% → 85%) for US CfD plants | The model assumes compliant inputs at no extra cost | Treasury safe-harbour tables (due end-2026); input price premia | M | CfD strikes |
| P22 | Plant locations: county, commuting zone, prime-age employment rate, QCEW industry wage, grid factor | Bartik job benefits differ about 4x between booming and distressed places, and production emissions flip sign on coal-heavy grids | Coordinates for 80 of 85 pipeline plants now in research/naatbatt_locations.csv (scripts/62; 15 site conflicts to check), + ACS + QCEW + eGRID; site list for candidate plants | M | jobs and emissions outcomes |

Engineering backlog:
- **Solver availability:** add Rglpk, or the `highs` R package, to the CI package list so the solver tests run in CI.
- **Explorer export:** JSON export and a `/lab/portfolio` route (spec §12).
- **Scale-up:** move to a sparse model builder if instances grow past roughly 5,000 variables.
- **Uncertainty:** add Monte Carlo over parameters that have defensible distributions (price paths), and only those.
