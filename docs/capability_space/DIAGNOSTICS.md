# Diagnostics (brief Outputs A–I, plus J–L)

All outputs are descriptive. None is a score, an index or a recommendation. Each output folder under `outputs/capability_space/diagnostics/` has its own CSVs, PNGs and (A, C, D, E, F, G) a README with method notes and caveats. Run everything with `Rscript scripts/67_capability_space_diagnostics.R` after the fetchers, `scripts/50` and `scripts/66`.

| Output | Folder | Script | What it shows |
|---|---|---|---|
| A. Industrial transformation | `A_industrial_transformation/` | `diag_industry.R` | Output, labour productivity, hours, TFP and capital intensity for 3361/3362/3363 (plus 5-digit parts and comparators 3364, 3353, 3344 in tables); output = LP + hours decomposition by period; assemblies and utilization; FTE employment by SIC/NAICS edition kept as separate segments; real value added vs gross output; events marked. |
| B. Capability map | `B_capability_map/` | `diag_registry.R` | Activity × capability matrix for the 20 pilot activities: essentiality, ICE/EV relation, evidence strength and confidence per requirement. Curated mapping, not measured. |
| C. Occupational profile | `C_occupational_profile/` | `diag_occupations.R` | OEWS major-group mix and location quotients; ACS occupational history 2005–2024 in unspliced code windows; O*NET knowledge and job-zone profile; transferability read at occupation level (auto share of each capability's signature occupations; nothing summed to a capability); validation of the curated SOC codes against O*NET-scored concordance. |
| D. Innovation profile | `D_innovation_profile/` | `diag_networks.R` | USPTO grants by domain (vehicle, EV, battery, power electronics, ICE) and inventor country; innovation type inferred from CPC; co-classification with grid, battery and computing classes; citation sources and users. |
| E. Relatedness | `E_relatedness/` | `diag_occupations.R`, `diag_networks.R` | Seven methods kept separate (OEWS and ACS occupational composition, O*NET knowledge profile, patent co-classification, patent citation, I-O input similarity, county co-location) plus a method-agreement table (Spearman on shared sectors). No combined relatedness score. |
| F. Production network | `F_production_network/` | `diag_networks.R` | Upstream suppliers and import content of motor-vehicle manufacturing (detail 2017; summary 1997–2023), users of auto parts, industries' dependence on MV demand, Rasmussen backward linkages, industries sharing inputs with autos. |
| G. Competitive exposure | `G_competitive_exposure/` | `diag_industry.R` | Import penetration (three denominators kept separate: ASM, Economic Census, BEA gross output), partner shares of US imports by product group, Atlas world export share and RCA, curated history (VERs, transplants, market shares; G4 is local only because its rows are Ward's-derived and git-ignored, and it is skipped on a clone), foreign-owned affiliate employment, events marked. |
| H. Evidence inventory | `H_evidence_inventory/` | `diag_registry.R` | One row per literature relationship link (136 links, 58 studies) joined to the Evidence Base study, finding and estimate; summary by brief category × research design; conflicting findings flagged side by side. |
| I. Preservation matrix | `I_preservation_matrix/` | `diag_registry.R` | Capability × 10 dimensions, each cell an evidence status (measured / partially evidenced / contested / hypothesized / unknown) with its basis, links and studies. No scores; nothing summed across dimensions. |
| J. Anchor role | `J_anchor_role/` | `diag_anchor_customers.R`, `diag_anchor_regions.R`, `diag_option_value.R`, `diag_anchor_events.R`, `diag_anchor_rd.R`, `diag_anchor_capex.R` | How much the wider economy leans on US auto manufacturing, channel by channel:
- J1: supplier industries for which autos are the largest buyer of their intermediate sales (BEA 2017).
- J2: counties and 2020 commuting zones where autos are certainly, possibly or unknowably a large share of manufacturing jobs. County employment is bounded from CBP size classes because it is withheld in plant counties; 1998-2011 and 2014-2016 only. A sensitivity excludes 3362 (RVs, trailers).
- J3: overlap between other technologies' AI-drafted capability mappings and the auto pilot. This is largely built in, so read the unmapped needs.
- J4: descriptive event study of county outcomes around 14 assembly-plant closures and 10 openings, under five comparison designs (same-state; pre-trend-matched national and within-region; commuting zones; CZ-clean events) with a size-matched placebo. Total county employment falls a few points after closures, beyond the placebo range; spillover to other manufacturers is not detectable with this many events.
- J5: R&D anchor. Autos' share of US business R&D performed (NCSES BERD, 2008-2024, coverage break at 2018) and funded (BEA R&D investment, 1959-2025), kept apart; rank bounds among non-overlapping BERD rows, capped by published parent totals; R&D employment intensity.
- J6: buyer of production equipment. Autos' share of investment in BEA's metalworking-machinery asset type (partly modelled detail, 1947-2025), the 1997 capital flow table by equipment commodity, and Census ACES robotic equipment (2019-2022), set against J1's intermediate-sales shares.

No score; nothing causal. |
| K. Battery supply chain | `K_battery_supply_chain/` | `diag_battery_chain.R` | The lithium-ion battery chain in eight stages: mining, refining, components, cells, packs, end uses, recycling and production equipment.
- K0: what the module holds per stage (activities, capabilities, trade, industry and patent codes, facilities, minerals, events), with counts before the extension.
- K1: country shares of mining and refining for lithium, nickel, cobalt, graphite and manganese (IEA, USGS). IEA projections are in separate files.
- K2: US imports by stage, with the shares of China, the largest partners and FTA partners (Census, 2013-2025).
- K3: export RCA by stage for 25 countries (Atlas HS92; only codes with a meaningful HS92 equivalent).
- K4: US establishments, employment and shipments for battery-chain NAICS codes, all of them broader than their stage.
- K5: 135 US facility records by stage, status and owner headquarters.
- K6: US patent grants by stage and the US inventor share.
- K7: policy and market events by stage.

Packs and battery management have no trade or industry code of their own. Most trade codes are mixed or broad headings, so battery-specific codes are always shown separately. The stage tags are AI-drafted and unreviewed. |
| L. Auto spillovers | `L_auto_spillovers/` | `diag_spillover_carryover.R`, `diag_spillover_knowledge.R`, `diag_spillover_workers.R`, `diag_spillover_tfp.R`, `diag_spillover_postreview.R`, `diag_spillover_report.R` | Tests, fixed beforehand in `AUTO_SPILLOVER_TEST_PLAN.md`, of whether US auto capabilities carry over to batteries, grid storage, robotics or defense, and whether auto R&D helps other US industries. Every verdict under the plan is "mixed or unsettled".
- A1 (inventors): autos lead seven comparison industries for batteries (1.77) and defense (1.66), but not the four hardware industries (0.91, 0.98; checked after seeing results). About half of the battery movers appear only on patents held by carmakers or large suppliers.
- A2 (firms), A3 (workers) and B3 (productivity): too few cases or too little power to tell.
- B1 (use of auto knowledge): other US fields cite auto patents less than those of comparison industries (0.54). The plan makes this test necessary for the R&D claim, so that claim is not supported.
- B2 (2008-09 collapse): the first stage failed, so it is not a test.
- L7: checks chosen after the results were seen. They set no label.

Patent-based and descriptive; shop-floor know-how is not covered. |
| Extensibility (Phase 6) | `X_extensibility/` | `scripts/68` | Grid power-electronics capability reuse. Korea vs US export RCA and patent specialization. OECD STAN labour-productivity growth (C29, C29_30, C27, C26) and motor vehicles' share of manufacturing, labour share and investment rate against 14 OECD peers, as within-country ratios with no currency conversion (X3, X4). STAN does not publish C29 volumes for KOR or JPN (use the C29_30 panel) or GFCF by activity for KOR. `stan_ratio_coverage.csv` lists the gaps, and `stan_ratios_by_country.csv` flags ratios built from OECD estimates (`ingredient_status`). Architecture validation only. |

## Output I derivation rules

The matrix records what the registries say, and how. For each capability and dimension:

1. **Link-based dimensions** (direct productivity, knowledge spillovers, dependence on scale, recoverability, competition benefits and risks, international partnership access) take the relationship links whose `relationship_type` belongs to the dimension (`CS_PRESERVATION_RELATIONSHIPS` in `R/capability_space/cs_diag_registry.R`). A link tagged directly with the capability id takes precedence (`basis = capability_links`). All 117 links are tagged at family level. The draft file `data/capability_space/literature/link_capability_tags.csv` then resolves each (link, family) pair:
   - `specific`: the link reaches only the listed capabilities (`basis = capability_tags_draft`).
   - `family_general`, `family_tag_doubtful`, or no row: the link reaches every capability of the family (`basis = family_links`). Doubtful tags are kept until a reviewer removes the family from the link, and they are flagged on the review packet.

   The tags are AI-drafted and adversarially AI-checked (`tag_status`), not expert-reviewed. `I_preservation_matrix/preservation_tag_effect.csv` lists every cell they change against pure family inheritance.
2. **Competition benefits vs risks** split competition-type links by the Evidence Base finding's `effect_sign` (increase / mixed / no detectable effect for benefits; decrease / mixed / no detectable effect for risks; exit studies count only as risks). Sign meaning depends on the outcome, so this split is a reading aid, not a classification; the raw signs are in `effect_signs`.
3. **Status:** no links → `unknown`; any link with a curated `conflicts_with` → `contested`; any credible-causal, plausibly-causal or structural-model link → `partially_evidenced`; otherwise `hypothesized`. Opposing effect signs alone never make a cell contested (fewer defects is a "decrease").
4. **Mapping-based dimensions:** cross-sector transferability takes the ontology's curated `transferability` status; obsolescence exposure the pilot mapping's ICE/EV relations; dependence on domestic auto the ontology's application domains. Obsolescence exposure and dependence on domestic auto are mapping facts and stay `hypothesized` at most; cross-sector transferability carries the ontology's curated status as is (29 capabilities are `partially_evidenced`).
5. **`measured` is never derived.** It needs a curated override citing module observations. Overrides (`data/capability_space/curated/preservation_overrides.csv`, 9 cells) replace a derived cell, cite Evidence Base study ids, and keep the derived status in `derived_status` for audit.

## Reading across outputs

- Relatedness methods disagree often (E `agreement.csv`); many method pairs share only 3–9 sectors, so the correlations are fragile. That disagreement is a finding, not noise to be averaged away.
- The patent and trade series describe US grants and Atlas exports; neither measures capability directly. The capability map (B) is a curated hypothesis about which capabilities each activity needs; the diagnostics (A, C–G) describe industries and occupations, never capabilities (the module never assigns industry data to capability nodes).
