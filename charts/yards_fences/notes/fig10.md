# Figure 10: Complementary allied industrial capabilities (exploratory): lithium-ion batteries

## Charts

- `fig10a_battery_allied_capabilities` (version A, heatmap). Headline: *Trusted partners mine most battery lithium and cobalt, but China refines most of both and holds 84% of cell capacity.* Economy x battery-chain node (11 AIB nodes grouped by the Explorer's six-stage labels: Extraction, Refining & processing, Components, Assembly). Rows: OSI's strategic choice for the US at each stage (top, yard-tinted); the US; every trusted-network partner with 10% or more of world supply of at least one node (Australia, Chile, DR Congo, Indonesia ‡, South Korea, Taiwan, Malaysia, Japan); supplier-group totals (trusted network incl. US, China, other potentially coercive, non-aligned, not attributed); the AIB residual gap if China's exports stop; and the measure each column reads.
  Caption: Share of world supply by battery-chain node (%), latest year: the US, trusted partners with 10% or more of a node, and supplier groups; OSI's strategic choice for the US at each stage.
  Source: NEIS Center analysis (OSI Allied Industrial Base model and strategic position) of UN Comtrade, IEA critical-minerals and Rhodium Group/MIT CEEPR Clean Investment Monitor data.
- `fig10b_battery_capacity_pipeline` (version B, what is being built). Headline: *Allied firms are building US cell plants, but China's cell capacity, built and planned, is 2.4 times the allied total.* Panel 1: Li-ion cell capacity (GWh/yr) for China, the US and the 27 trusted partners CIM tracks, stacked by status (operating 2025 / operating but ramping / under construction / announced, hollow). Panel 2: foreign-attributed capital in US battery plants by parent's home economy (Japan, Korea, China, Canada, Netherlands, other trusted), stacked built / under construction / announced.
  Caption: Li-ion cell manufacturing capacity by status (2025 operating; pipeline to 2030) for China, the US and its trusted partners (the allied total), and the foreign capital behind US battery plants.
  Source: NEIS Center analysis of Rhodium Group/MIT CEEPR Clean Investment Monitor (Global, 2026 release) and the OSI critical-minerals FDI project table (company announcements).

## Finding

- **Existing supply (A).** The battery industrial base available to the US is overwhelmingly a partner base: the US itself holds 6% or less of world supply in every node (cells 6%, cathode/foil/separator exports 3%, lithium chemicals and anode graphite 1% or less; not listed in the IEA mine listings). Trusted partners hold 60% of lithium ore (Australia 34%, Chile 17%) and 82% of cobalt ore (DR Congo 66%, Indonesia 15%); Korea, Japan, Taiwan and Malaysia hold the network's mid-chain strengths (Korea 51% of cathode exports; Taiwan 27%, Japan 11%, Malaysia 11% of foil/electrolyte exports; Korea 13% and Japan 11% of separators/parts). But China refines 74% of lithium chemicals and 76% of cobalt intermediates/chemicals, makes 94% of anode-grade synthetic graphite and 80% of natural graphite, and holds 84% of operating cell capacity. Re-routing all existing non-Chinese trade leaves the trusted network 51-62% short in natural graphite, lithium chemicals, anode graphite and cells if China's exports stop (AIB headline scenario).
- **Complementarity is real but has a hole in the middle.** Partners are complementary to the US upstream (ores) and in some mid-chain components (cathodes, foils, separators), but the coalition lacks capability in exactly the refining and anode steps that sit between them, and in cell scale. "Other potentially coercive" suppliers (outside China) matter only marginally (9% of lithium ore, 3% of nickel intermediates); dependence is on China specifically. Non-aligned suppliers are small everywhere except natural graphite (7%).
- **What is being built (B).** Operating cell capacity in China is 5.3 times that of the US and trusted partners combined; counting all capacity ramping, under construction or announced to 2030 the ratio falls to 2.4. US-sited capacity is being built largely by allied firms: Japanese and Korean parents account for 68% of the $69bn of foreign-attributed capital in US battery plants (50% of all foreign-attributed capital is already built; Japan mostly built, Korea mostly under construction). Chinese parents account for $9.6bn, mostly under construction.
- **Why it matters for the paper.** It supports the argument that allied capabilities shape US priorities rather than only supplying imports: OSI's own choice for the US is Partner at Extraction (partners already hold the ore), Preserve at Components and Assembly (where allied firms are building US capacity), and Secure (small yard) at Refining, the step neither the US nor the network can cover. The yard is set by where the coalition, not just the US, lacks capability.
- **Effect on the framework: qualifies.** It reinforces "the industrial base extends beyond US borders" for ores and some components, but it qualifies the proposed headline: for refining, anodes and cells the allied base does not yet exist at scale, so partners cannot substitute for building capacity there. Key upstream shares sit with DR Congo (cobalt ore) and Indonesia (nickel; ‡, potentially coercive under the OSI bloc rule), so "trusted" coverage of cobalt and nickel is weaker than the group row suggests.
- Strongest example: lithium. Partners mine 60% of lithium ore, but China refines 74% of lithium chemicals; re-routing leaves a 51% gap. The coalition has the rock, not the chemicals.

## Method

- Inputs (vintage register in `data/inputs_used/fig10.csv`):
  - `posture_outputs/aib/aib_inputs.rds` (exporter_metrics: 2024 world export shares by node; production: IEA 2025 mine/refinery output listings and CIM 2025 operating capacity shares), `aib_results.rds` (meta$demand_iso = the 64-economy demand scope) and `aib_node_classification.csv` (residual_gap, node_classification, data_quality, supply_chain) of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05; 2024 trade; 64-economy trusted network).
  - Cross-check: the Explorer's current-trade AIB run (`aib_current/aib_inputs.rds`, `aib_node_classification.csv`, Nov 2026).
  - `processed/geo_alignment_tbl.rds` and `processed/coalition_tbl.rds`; `config/aib_strategic_layer.yml` (`allied.treat_as_allied`).
  - `posture_outputs/strategic_position_tbl.rds` (US, Batteries: `strategic_choice`, `yard` by six-stage `supply_chain`; competitive position printed for QC only).
  - `raw/GCIM_Investment_Capacity_aggregated.xlsx` (sheet mfg_ind_capacity; CIM Global 2026 release, Q4 2025 data; Batteries / Cells, GWh).
  - `processed/cm_fdi_projects_tbl.rds` (destination USA, tech Batteries, index_use).
- Nodes: the 11 battery-chain nodes of the AIB electro-industrial dictionary from ores to Li-ion cells & packs. Six-stage labels are the AIB run's own `supply_chain` (the script stops if they differ). One measure per node so supplier-group rows add up: production listing where the AIB run has one (IEA 2025 mine output: lithium, cobalt, natural graphite; IEA 2025 refinery output: lithium chemicals, nickel, cobalt, synthetic graphite; CIM 2025 operating capacity: cells), otherwise 2024 world export share (cathode materials, foil/electrolyte, separators/parts). Cathode reads exports because CIM's EAM listing names only China, Korea and the US.
- Supplier groups (US perspective), precedence: USA > China (CHN, HKG, MAC) > trusted network (the run's 64-economy demand scope = coalition core + partner tiers + `treat_as_allied`; checked identical) > potentially coercive to the US (`sp_coercive_pairs()`: coercive powers CHN/HKG/MAC/RUS plus the opposite UN-voting bloc) > non-aligned (everything else). Trusted wins over the bloc rule (user decision 2026-11-25: the 64-economy network is allied everywhere); the four trusted members the bloc rule calls potentially coercive (ARE, IDN, OMN, VNM) are reported, and those with >= 10% of a node (Indonesia) are marked ‡.
- Partner rows: trusted-network members (excl. US) with >= 10% of world supply of at least one node, ordered by the chain position of their largest share. Display bins are ordinal classes of the continuous share; every cell prints the exact share.
- Missing: an economy absent from a partial IEA listing is "n/l" (unknown, bounded by the node's 'not attributed' share), never 0. Export shares and CIM listings are complete listings, where absence = 0.
- Gap row: AIB `residual_gap` = share of the trusted network's 2024 node imports not restored after optimised re-routing of all non-Chinese existing trade when China's exports stop (headline shock china_100); cobalt ores are INSUFFICIENT DATA (n/a).
- Choice row: OSI `strategic_choice` and `yard` for USA x Batteries x stage, mapped to nodes by the node's six-stage label.
- Chart B, capacity: CIM categories Current operational (operating 2025), Operational yet to come online (ramping), Under construction, Announced (each to 2030); Paused excluded. Country names -> ISO3 (countrycode with custom matches), grouped as above. New calculation: sums by group and status only.
- Chart B, capital: `capital_usd_m x attribution_weight` (foreign parent's share; JV shares with US partners are not foreign capital), statuses Completed/Operational = built, Under Construction, Announced; Cancelled and Paused excluded; 11 projects without disclosed capital are not counted. Top five parent economies shown; other trusted parents pooled.

## Caveats

- Mixed measures across columns (physical output, operating capacity, export share); columns are not comparable with each other, only rows within a column.
- Export-share columns (cathode, foil/electrolyte, separators) understate China where its output is consumed at home; China holds most cathode plant capacity.
- IEA listings name main producers only; 'not attributed' is 2-12% in the mining and refining columns.
- The trusted network includes DR Congo (66% of cobalt ore) and Indonesia (45% of nickel intermediates, 15% of cobalt ore), which the OSI bloc rule would class as potentially coercive (Indonesia) or whose ore flows mostly to Chinese refiners; the trusted-network share of those columns is sensitive to the classification.
- The gap row is a re-routing scenario on 2024 trade with no new capacity, not a forecast; it is a trade measure, so domestic production consumed at home is outside it.
- The OSI choice row is a different layer (technology x stage cell built on basket codes and the competitive-position / need / prize engine) from the AIB nodes; it is shown for orientation, not as a node-level verdict.
- Chart B: CIM tracks a fixed set of economies (27 trusted partners, the US and China have cell plants in it); it lists no plants in other potentially coercive or non-aligned economies, which is a coverage limit, not a measured zero. The 27 trusted partners include Indonesia and Vietnam (trusted members the OSI bloc rule would class as potentially coercive). Capacity is nameplate, not output; announced and under-construction capacity will not all be built. Capital is disclosed capital only. AESC is filed under China (parent Envision) and Stellantis under the Netherlands, as in the CM-FDI table.
- Single-year snapshot; no time dimension (see Figure 9 for how capabilities move).

## Discrepancies

- **Paper vs OSI: battery refining materials.** `yards_fences_assessments.csv` places cathode active materials (`bess-cathode`) and anode materials (`bess-anode`) in the **medium** yard; OSI's choice for the US in Batteries x Refining is **Secure (small yard)** in the canonical posture run. The heatmap supports the OSI concern for anode graphite (China 94%, gap 62%) more than for cathodes (trusted 73% of exports, gap 36%), but the cathode export measure understates China. Recorded, not resolved.
- **Paper vs OSI: cells.** Paper places battery cells (`bess-cells`) in the medium yard; OSI's US choice at Assembly is Preserve (medium yard). Consistent.
- **Posture run vs Explorer run (AIB residual gap, 2024 trade vs current trade):** cathode 36% vs 57%; natural graphite 51% vs 34%; lithium chemicals 51% vs 31%; anode graphite 62% vs 51%; foil/electrolyte 14% vs 28%; cells 60% vs 69%; separators 37% vs 38%; node classes identical. The chart uses the posture run (the pinned vintage); quoting a gap in text should name the run.
- **Competitive position percentile vs supply share.** OSI's six-stage `competitive_position_percentile` puts the US in the top 1-6% of 219 economies at every battery stage (Extraction 0.94, Refining 0.97, Components 0.99, Assembly 0.99) while the US holds 6% or less of world supply in every node. The percentile is a rank on a multi-family score, not a share; the chart therefore uses shares and does not plot the percentile.
- **Proposed headline.** The SPEC's "The industrial base available to the United States extends beyond its borders" holds for ores and some components, not for refining, anodes or cells; the published headline states both.

## QC

- Group rows sum to 100% for every node (script `stopifnot`, tolerance 1e-6); every economy cell equals the source listing value (`all.equal` against `fig10_node_shares()` output).
- CIM operating cell capacity shares recomputed from the workbook equal the AIB run's production listing for Li-ion cells (max abs difference < 1e-6).
- Trusted list from the AIB run (64) is identical to coalition core + partner + `treat_as_allied` from the config.
- Node six-stage labels checked against `aib_node_classification.csv`.
- FDI total ($69.1bn) checked against a direct sum of capital x attribution weight over the four statuses (difference < 1e-9).
- Headline and finding numbers are computed in the script from the plotted tables (84% = China cell row; 2.4 = all-status China / (US + trusted); 68% = (Japan + Korea) / total foreign-attributed capital).
- Both PNGs per chart inspected at 6.5 in on the white and navy grounds; stage header wrap ("Compo-nents") added so the one-column Components and Assembly headers do not collide; cobalt column relabelled "Cobalt interm." to stop label crowding.

## Status

Exploratory or follow-up research. Chart A is close to publication quality but rests on mixed measures and on the trusted-network classification of DR Congo and Indonesia, which NEIS should confirm before publication; Chart B's capacity panel depends on CIM's country coverage.

## Placement

Medium-yard section, as the evidence for "partner, not duplicate" (Extraction) and for the refining hole the coalition cannot fill; or a box on the allied industrial base. Chart B can follow it as the "what is being built" answer, or be dropped if space is short.
