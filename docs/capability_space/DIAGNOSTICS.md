# Diagnostics (brief Outputs A–I, anchor role J, battery chain K, auto spillovers L)

All outputs are descriptive. None is a score, an index or a recommendation. Each output folder under `outputs/capability_space/diagnostics/` has its own CSVs, PNGs and (auto: A, C, D, E, F, G; grid: A, C, G, H) a README with method notes and caveats. Run everything with `Rscript scripts/67_capability_space_diagnostics.R` after the fetchers, `scripts/50` and `scripts/66`.

| Output | Folder | Script | What it shows |
|---|---|---|---|
| A. Industrial transformation | `A_industrial_transformation/` | `diag_industry.R` | Output, labour productivity, hours, TFP and capital intensity for 3361/3362/3363 (plus 5-digit parts and comparators 3364, 3353, 3344 in tables); output = LP + hours decomposition by period; assemblies and utilization; FTE employment by SIC/NAICS edition kept as separate segments; real value added vs gross output; events marked. Grid: `grid/A_industrial_transformation/`. |
| B. Capability map | `B_capability_map/` | `diag_registry.R` | Activity × capability matrix for the 20 pilot activities: essentiality, ICE/EV relation, evidence strength and confidence per requirement. Curated mapping, not measured. Grid: `grid/B_capability_map/`. |
| C. Occupational profile | `C_occupational_profile/` | `diag_occupations.R` | OEWS major-group mix and location quotients; ACS occupational history 2005–2024 in unspliced code windows; O*NET knowledge and job-zone profile; transferability read at occupation level (auto share of each capability's signature occupations; nothing summed to a capability); validation of the curated SOC codes against O*NET-scored concordance. |
| D. Innovation profile | `D_innovation_profile/` | `diag_networks.R` | USPTO grants by domain (vehicle, EV, battery, power electronics, ICE) and inventor country; innovation type inferred from CPC; co-classification with grid, battery and computing classes; citation sources and users. |
| E. Relatedness | `E_relatedness/` | `diag_occupations.R`, `diag_networks.R` | Seven methods kept separate (OEWS and ACS occupational composition, O*NET knowledge profile, patent co-classification, patent citation, I-O input similarity, county co-location) plus a method-agreement table (Spearman on shared sectors). No combined relatedness score. |
| F. Production network | `F_production_network/` | `diag_networks.R` | Upstream suppliers and import content of motor-vehicle manufacturing (detail 2017; summary 1997–2023), users of auto parts, industries' dependence on MV demand, Rasmussen backward linkages, industries sharing inputs with autos. |
| G. Competitive exposure | `G_competitive_exposure/` | `diag_industry.R` | Import penetration (three denominators kept separate: ASM, Economic Census, BEA gross output), partner shares of US imports by product group, Atlas world export share and RCA, curated history (VERs, transplants, market shares; G4 is local only because its rows are Ward's-derived and git-ignored, and it is skipped on a clone), foreign-owned affiliate employment, events marked. Grid: `grid/G_competitive_exposure/`, where G4 is producer prices and reported lead times. |
| H. Evidence inventory | `H_evidence_inventory/` | `diag_registry.R` | One row per literature relationship link (136 links, 58 studies) joined to the Evidence Base study, finding and estimate; summary by brief category × research design; conflicting findings flagged side by side. Grid: `grid/H_evidence_inventory/`, an explicit empty state (no grid links yet). |
| I. Preservation matrix | `I_preservation_matrix/` | `diag_registry.R` | Capability × 10 dimensions, each cell an evidence status (measured / partially evidenced / contested / hypothesized / unknown) with its basis, links and studies. No scores; nothing summed across dimensions. Grid: `grid/I_preservation_matrix/`. |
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
| Extensibility (Phase 6) | `X_extensibility/` | `scripts/68` | Grid power-electronics capability reuse. Korea vs US export RCA and patent specialization. OECD STAN labour-productivity growth (C29, C29_30, C27, C26) and motor vehicles' share of manufacturing, labour share and investment rate against 14 OECD peers, as within-country ratios with no currency conversion (X3, X4). STAN does not publish C29 volumes for KOR or JPN (use the C29_30 panel) or GFCF by activity for KOR. `stan_ratio_coverage.csv` lists the gaps, and `stan_ratios_by_country.csv` flags ratios built from OECD estimates (`ingredient_status`). Architecture validation only. Grid power-electronics data pilot (X5–X7, 2026-12-21): US industry structure, import penetration and partner shares of US imports; see below. |

## Grid power-electronics data pilot (X5–X7, 2026-12-21)

The grid extension's US industries and HS6 codes go through the same fetchers as the auto pilot. The output is descriptive only.

**Coverage and caveats** (printed on every chart):
- NAICS 335311 covers all transformers, 335313 switchgear, and 335999 all other electrical equipment, including static converters, inverters and UPS.
- HS 850440 and 854129 also serve EVs, data centres and consumer electronics.
- Trade is product-based (an HS-to-NAICS concordance), while shipments are establishment-based.
- The Census ASM ended with 2021, and 2017 is an Economic Census year with no ASM.

**Results:**

| Output | File | What it shows |
|---|---|---|
| X5 industry structure | `grid_industry_structure.csv` | 2021 shipments: switchgear $16.3bn, other electrical equipment $14.9bn, transformers $6.1bn. Switchgear and other equipment roughly doubled from 2002; transformers grew by half. Employment is about 20k (transformers), 37k (switchgear) and 40k (other). |
| X6 import penetration | `grid_import_penetration.csv` | Imports as a share of US consumption: transformers 31–39% and broadly flat; switchgear 59–67%; other electrical equipment 73–92%. The 2022 Economic Census points pair NAICS 2017 trade with NAICS 2022 shipments (`version_mismatch`). |
| X7 partner shares | `grid_partner_import_shares.csv` | See below. |

**X7, partner shares of US imports:**
- **Transformers** (850421–850431, including large power units): imports rose from $1.8bn (2018) to $8.1bn (2025).
  - Mexico remains the largest named source (29%).
  - Korea's share rose from 7% (2022) to 20% (2025). China fell to 5%.
- **Static converters** (850440): China's share fell from about 50% (2013–18) to 13% (2025), while imports nearly doubled to $17.8bn.
  - The replacement suppliers are Thailand (15%), Mexico (11%), Vietnam (10%), Taiwan (8%) and the EU (18%).
- **Parts** (850490): Mexico 28%, Thailand 15%, China down from 26% to 9%.
- **Power transistors** (854129): Japan 26% and the EU 27% in 2025.

**Concordance fix (2026-12-21).** `trade_census_cty_iso3.csv` had the string `NA` as the ISO3 code for 29 territories, which the World Bank WDI list omits. Those included Taiwan, Kosovo, the Palestinian territories and the French overseas departments. As a result, their Census trade was dropped as missing.
- **What changed:** the codes now come from ISO2 via `countrycode` (Kosovo XKX; Gaza and the West Bank PSE).
- **Effect on the auto pilot:** none. G2 uses Census world totals, so Taiwan sat in the "Other" residual, and no diagnostic reads the derived `import_share_partner` or `import_source_hhi`.
- **Grid chart:** Taiwan's line in X7 was zero before the fix.

## Grid pilot: Outputs B, H and I (2026-12-22)

`diag_registry.R --technology=grid` (or `scripts/67 --technology=grid`) reads `config/capability_space/technologies/grid/registry.yml` and writes to `diagnostics/grid/`. The auto run (`--technology=auto`, the default) reads `technologies/auto/registry.yml` and its code gives output byte-identical to the pre-grid code on the same tables; the tables themselves changed (next section). See `GRID_PILOT.md` for scope, activities and caveats.

- **B.** 38 capabilities (including manifestations) across 16 activities, from `tables/capability_matrix_grid.csv`. Colour is the `transition_relation` (legacy to modernized grid), using the palette roles in `module.yml` `technologies.grid.transition_values`. `capability_map.csv` names the column `transition_relations`.
- **H.** No grid literature link exists, so `evidence_inventory.csv` and `evidence_inventory_summary.csv` are header-only. A README states the empty state, and `candidate_studies.csv` lists government reports to screen. These are not linked and not in the Evidence Base. The auto links are not inherited.
- **I.** 46 capabilities and families (those the grid activities require, plus their base capabilities and families) × 10 dimensions, 460 cells. The focal-dependence dimension is `dependence_on_domestic_grid` against `technologies.grid.focal_domains`. Obsolescence comes from `tables/capability_transition_summary_grid.csv` (basis `pilot_mapping_transition`). With no links, every link-based cell is `unknown`. Among the mapping-based cells, 15 cross-sector transferability cells are `partially_evidenced` (from the ontology); the rest are `hypothesized` or `unknown`.
- Every grid chart carries the coverage caveat: manufacturing chain only; NAICS broader than grid; some HS codes shared with EVs and data centres.

## Changes to the auto outputs (2026-12-22, merged build 2026-12-23)

The grid pilot was merged with the anchor role (J) and the battery chain (K), and everything was rebuilt from cached raw files on 2026-12-23. Compared with the outputs committed on main before the merge, value by value (relative tolerance 1e-8), Outputs A, B, D, F, G, H, I, J1, J2, J4, J5, J6 and K have the same CSV values. The differences are in C, E and J3 and in the shared `tables/`:

- **Ontology additions.** The eight grid capabilities are in the shared `tables/`. They are left out of the auto Output I, C8 and the occupation validation (`technologies.auto.exclude_capabilities` in `module.yml`): no auto activity requires them, and in Output I they would inherit family-level links from automotive studies.
- **Demo mapping removed.** The grid pilot (`grid_activities.yml`, `GRD-*`) replaced the Phase 6 demo mapping (`GPE-*`: 3 activities, 11 requirement rows). Output B of the auto pilot shows `ACT-*` activities only and is the same as before. `tables/capability_matrix.csv` now holds the auto activities only (81 rows; it also held the extension mappings before); every mapping is in `tables/capability_applications.csv`.
- **OEWS refresh.** SOC 51-2090 (miscellaneous assemblers) was requested only for 3361, 3362 and 3363 before; it is now requested for the comparator industries too, and missing cells count as 0 in the similarity. OEWS similarities and the rank agreements that use them moved: auto_vehicles to aerospace from 0.12 to 0.32. The agreement between the OEWS and ACS methods went from -0.5 to 0.7 for auto_parts and from -0.5 to 0.9 for auto_vehicles (5 sectors each).
- **Mineral extraction in Output C.** C8 and the occupation validation gain rows for CAP-PRO-010 (mineral extraction and beneficiation, added with the battery chain): 13 rows and 1 row. Main's Output C had not been rerun after that capability was added; its Output I already had it. No auto activity requires it. The scored occupation concordance (`tables/capability_concordances_scored.csv`) gains 15 rows for it.
- **Capability id.** The grid pilot's electrical-steel capability is CAP-PRO-012 (and CAP-PRO-012-goes). It was CAP-PRO-010 on the pilot branch, an id main had already given to mineral extraction.
- **Output J3.** The grid row now comes from the pilot's 16 activities instead of the demo's 3. The registry also grew from 76 to 87 capabilities and manifestations (62 of them required by an auto activity, as before), because the grid pilot added 11. The class counts of the five draft extensions did not change.

| J3, grid row | Before (GPE demo) | After (GRD pilot) |
|---|---|---|
| Activities | 3 | 16 |
| Mapped requirements (essential) | 11 (8) | 82 (64) |
| Distinct capabilities | 10 | 38 |
| Same capability, essential to an auto activity | 8 (73%) | 37 (45%) |
| Same capability, auto uses it only as non-essential | 2 (18%) | 13 (16%) |
| Same base capability only | 1 (9%) | 2 (2%) |
| Not used by auto | 0 (0%) | 30 (37%) |
| Same capability or same base as auto | 11 (100%) | 52 (63%) |
| Unmapped requirements | not recorded | not recorded |

The lower overlap follows from the mapping, not from new data: the grid pilot added its own capabilities to the registry, so its needs can now land in `not_in_auto`. Compare it with the draft extensions with care, because only the battery extension added any of its own (one capability and seven sub-capabilities).

## Grid pilot: Outputs A and G (2026-12-22)

`diag_industry.R --technology=grid` reads `config/capability_space/technologies/grid/industry.yml` and writes to `diagnostics/grid/A_industrial_transformation/` and `diagnostics/grid/G_competitive_exposure/`. The auto CSVs are unchanged from the committed version. Each folder has a README with the full caveats.

**Coverage.** 3353 includes motors and industrial controls; 3359 includes batteries and wire; 335 adds lighting and appliances. BLS productivity stops at 4 digits. HS codes describe products, not end use.

**A. Output, labor productivity (LP) and hours**, % per year (log changes; output = LP + hours):

| Period | 3353 output | 3353 LP | 3353 hours | 3359 output | 3359 LP | 3359 hours |
|---|---|---|---|---|---|---|
| 1987-2000 | 1.6 | 3.0 | -1.4 | 3.1 | 3.3 | -0.3 |
| 2000-2007 | -0.9 | 3.5 | -4.4 | -4.5 | 0.4 | -4.9 |
| 2007-2019 | -2.1 | -1.4 | -0.6 | -0.9 | -1.4 | +0.5 |
| 2019-2025 | -1.3 | -2.9 | +1.6 | +0.7 | -1.1 | +1.9 |

- TFP is published to 2023. Over 2019-2023, LP and TFP fell at similar rates: 3353 -1.6 and -1.8; 3359 -1.4 and -1.4.
- For manufacturing (derived series), 2019-2025 output is -0.2, LP +0.2 and hours -0.5.

**G1. Import penetration** (BEA gross output as denominator):

| Industry | 2013 | 2022 | 2025 |
|---|---|---|---|
| 335311 transformers | 38% | 33% | 50% |
| 335313 switchgear | 63% | 69% | 78% |
| 335314 relays and controls | 46% | 70% | 65% |
| 335999 other (incl. converters) | 73% | 92% | 103% (scope mismatch: exports are total exports, probably including re-exports, and exceed BEA gross output) |
| 331110 steel mills (all steel) | 27% | 30% | 22% |

Imports in 33592 and 335929 (wire and cable) fall by half or more in 2022, when the HS was revised. A concordance break is likely but not verified, so do not compare across 2022.

**G2 and G3. Partners and exports:**
- **Liquid-dielectric transformers:** imports rose from $1.3bn (2018) to $7.5bn (2025). Mexico's share went from 39% to 29%, Korea's from 12% to 22%, the EU's from 29% to 16% and China's from 2% to 3-4%.
- **Static converters and inductors** (shared with EVs, UPS and data centres): $11.0bn to $21.2bn. China's share went from 50% to 13%.
- **Switchgear above 1 kV:** $0.9bn to $2.0bn, with Mexico at 41-42% in both years.
- **Electrical steel:** imports are small ($0.10bn in 2025) and partner shares swing from year to year. Korea was 41% in 2024 and 14% in 2025.
- **US world export share, 1995 to 2024:** switchgear above 1 kV 17% to 10%; parts of transformers and converters 20% to 6%; electrical steel 3% in both years.

**G4. Prices and lead times:**
- **Producer prices, 2019 to 2025:** power and distribution transformers +81%, switchgear +67%, other communication and energy wire +75%, relays and controls +45%, iron and steel mills +43%. From 2021 to 2025 the steel-mill index fell 14%.
- **Lead times** come from `curated/grid_lead_times_prices.csv` (30 lead-time and price statements, each checked against the cited document on 2026-12-22). For transformers they range from 12-16 weeks of factory time to 210 weeks for large power and generator step-up units. They are not a time series: definitions, samples and equipment differ.

**G5. Foreign ownership.** Majority-foreign-owned affiliates held about 19% of 3353 jobs in 2007, 54% in 2013 and 48% in 2024. Steps can reflect acquisitions or reclassification of whole affiliates. 3359 is withheld for 2008-2015.

**Events.** Seven US events are marked on the charts, each checked against the Federal Register or the statute. Since August 2025, Section 232 steel and aluminium duties have also reached transformers, cores and laminations as derivative products (`EVT-USA-GRID-232STL-2025`). The lines are for reference; no chart estimates an effect.

## Grid pilot: Output C (2026-12-22)

`diag_occupations.R --technology=grid` reads `technologies/grid/occupations.yml`. No occupational source isolates grid equipment: OEWS has 3353 and 3359, and ACS has only INDP 3490 (3351 + 3353 + 3359, a flagged proxy).

- **Mix (OEWS May 2025):** production is 49.9% of employment in 3353 and 50.9% in 3359. Architecture and engineering is 12.5% and 10.7%.
- **Main occupations:** electrical and electromechanical assemblers (51-2028) are 19.4% of 3353 employment and 15.7% of 3359. Coil winders (51-2021) are 3.0% and 0.6%.
- **ACS proxy, 2005 to 2024:** engineering share 10.3% to 12.8%; production share 41.7% to 34.2%. The series crosses occupation-code breaks in 2010, 2012 and 2018.
- **Gaps:** 234 of the 421 rows in C8 are missing because the 3353 cell is suppressed. Four grid manifestations have no O*NET elements, so they have no scored occupations.

## Grid pilot: Outputs D, E and F (2026-12-22)

`diag_networks.R --technology=grid` writes D, F and the network methods of E. The occupational methods of E come from `diag_occupations.R`. CPC domains include non-grid uses, and NAICS and BEA codes are broader than grid.

- **D. Innovation.** US-located inventors' share of US grants, 2015-2024: smart grid 51%, cables and insulation 46%, switchgear and protection 37%, grid power electronics 34%, transformers 28% (Japan 31%), electrical steel 11% (Japan 61%). US grants over-represent US inventors, so these are not world shares.
- **D. Co-classification.** The share of grid patents also classed in power conversion (H02M) rose from 2.6% (2005) to 8.4% (2024), and in EV propulsion and charging (B60L) from 0.7% to 7.6%.
- **E. Relatedness.** The sector nearest to grid equipment differs by method: motors and generators (co-location), general machinery (I-O inputs), electronic components or appliances (occupations), batteries and motors (patents). Agreement is weak and mixed (Spearman -0.78 to 0.85 on few shared sectors). Co-location for wire and cable rests on 28 counties; treat it as unreliable.
- **F. Capital demand.** Most transformers are bought as investment, so intermediate-use tables miss them. In the 2017 use table, investment takes 80% of transformers, 54% of other electrical equipment and 39% of switchgear. Construction takes 40% of wiring devices and 22% of wire and cable.
- **F. Inputs.** Import content of intermediate inputs (2017) runs from 13% (wire and cable) to 23% (335999). The largest direct inputs to transformers are copper rolling and drawing, then iron and steel mills.
- **F. Utility investment.** Electric-power investment in transmission and distribution equipment rose from $43.8bn (2019) to $70.9bn (2025) in current dollars, or from $42.6bn to $53.6bn in 2017 dollars. BEA rates these detailed industry-by-asset estimates as lower quality than its published aggregates.
- Summary I-O series (1997-2023) exist only for 335, which also covers lighting, appliances, motors and batteries.

## Output I derivation rules

The matrix records what the registries say, and how. For each capability and dimension:

1. **Link-based dimensions** (direct productivity, knowledge spillovers, dependence on scale, recoverability, competition benefits and risks, international partnership access) take the relationship links whose `relationship_type` belongs to the dimension (`CS_PRESERVATION_RELATIONSHIPS` in `R/capability_space/cs_diag_registry.R`). A link tagged directly with the capability id takes precedence (`basis = capability_links`). All 136 links are tagged at family level (auto pilot; the grid pilot has no links and no tag file). The draft file `data/capability_space/literature/link_capability_tags.csv` then resolves each (link, family) pair:
   - `specific`: the link reaches only the listed capabilities (`basis = capability_tags_draft`).
   - `family_general`, `family_tag_doubtful`, or no row: the link reaches every capability of the family (`basis = family_links`). Doubtful tags are kept until a reviewer removes the family from the link, and they are flagged on the review packet.

   The tags are AI-drafted and adversarially AI-checked (`tag_status`), not expert-reviewed. `I_preservation_matrix/preservation_tag_effect.csv` lists every cell they change against pure family inheritance.
2. **Competition benefits vs risks** split competition-type links by the Evidence Base finding's `effect_sign` (increase / mixed / no detectable effect for benefits; decrease / mixed / no detectable effect for risks; exit studies count only as risks). Sign meaning depends on the outcome, so this split is a reading aid, not a classification; the raw signs are in `effect_signs`.
3. **Status:** no links → `unknown`; any link with a curated `conflicts_with` → `contested`; any credible-causal, plausibly-causal or structural-model link → `partially_evidenced`; otherwise `hypothesized`. Opposing effect signs alone never make a cell contested (fewer defects is a "decrease").
4. **Mapping-based dimensions:** cross-sector transferability takes the ontology's curated `transferability` status; obsolescence exposure the pilot mapping's ICE/EV relations (grid: transition relations); dependence on domestic auto (grid: `dependence_on_domestic_grid`) the ontology's application domains outside the technology's `focal_domains`. Obsolescence exposure and dependence on domestic auto are mapping facts and stay `hypothesized` at most; cross-sector transferability carries the ontology's curated status as is (29 capabilities are `partially_evidenced`).
5. **`measured` is never derived.** It needs a curated override citing module observations. Overrides (`data/capability_space/curated/preservation_overrides.csv`, 9 auto cells; the `technology` column says which pilot a row belongs to, blank = auto) replace a derived cell, cite Evidence Base study ids, and keep the derived status in `derived_status` for audit.

## Reading across outputs

- Relatedness methods disagree often (E `agreement.csv`); many method pairs share only 3–9 sectors, so the correlations are fragile. That disagreement is a finding, not noise to be averaged away.
- The patent and trade series describe US grants and Atlas exports; neither measures capability directly. The capability map (B) is a curated hypothesis about which capabilities each activity needs; the diagnostics (A, C–G) describe industries and occupations, never capabilities (the module never assigns industry data to capability nodes).
