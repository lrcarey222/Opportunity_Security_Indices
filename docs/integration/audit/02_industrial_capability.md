# Audit 02: Industrial Capability Space

Date: 2026-12-22. Scope: what the module does, what it exports, what depends on it, and what is missing or wrong for connecting it to the portfolio allocation model (PAM), with US batteries as the demonstration.

**Where facts come from.** `[N]` = committed state of this worktree (`neisint`, HEAD eed175df). `[C]` = uncommitted battery extension in `C:/Users/LCarey/osi-worktrees/capspace` (HEAD d966a6ac plus 71 changed or new paths at 21:00 on 2026-12-22), still being edited by another session. `[I]` = my inference or arithmetic. Everything else was read directly in the file cited. No build or test was run.

## 1. What the module does

It records which capabilities an industrial activity needs, and what evidence exists on them. It has three layers:

1. An ontology: 12 families, 55 capabilities, 13 manifestations (narrower forms such as `CAP-PRO-004-cathode-synthesis`).
2. Requirement rows: activity x capability, with `need` (essential, complementary, substitutable), `nature`, `basis`, `confidence` and a sentence of evidence. 20 pilot activities, 81 requirements `[N]`.
3. Observations and literature: 467 indicators, 14.9m observations, 136 literature links, 17 events (build of 2026-12-21) `[N]`.

It gives no score, ranking or weight, and it does not assign industry statistics to capabilities. It therefore says what a stage needs, and separately what is observed about an industry. It does not say how much of a capability the US has.

The extension `[C]` adds 18 battery activities (BSC-01 to BSC-18, 74 requirements), 7 battery manifestations, capability CAP-PRO-010, 9 events, a 135-row facility register and diagnostics K0 to K7. It is marked DRAFT, AI-drafted and not reviewed.

**The extension is compiled in capspace only.** The other session rebuilt the tables there at 21:00 on 2026-12-22, while this audit was under way. `capability_matrix.csv` now has 285 rows, against 211 here. The 74 extra rows are the BSC requirements; no existing row was changed or removed. The committed copy in this worktree has 0 BSC rows. Nothing in capspace is committed yet, so the numbers can still move.

The rebuild does not carry the stage. The keys `stage`, `stage_coverage` and `unmapped_requirements` are ignored by the compiler by design (extension yml lines 17-18), so a consumer that needs the stage or the unmapped requirements must read the YAML. The observation store exists only in capspace, so the build cannot be repeated from this worktree.

## 2. Exports

| File | Content | Key fields | State |
|---|---|---|---|
| `data/capability_space/mappings/pilot_activities.yml` | 20 activities, requirements | id, naics, hs6, requirements | tracked |
| `data/capability_space/ontology/capabilities.yml`, `families.yml` | ontology | id, manifestations, transferability | tracked |
| `outputs/capability_space/tables/capability_matrix.csv` | compiled requirements (211 rows here, no BSC; 285 in capspace) | activity_id, capability_id, essentiality, requirement_nature, evidence_strength, basis, confidence | tracked |
| `outputs/capability_space/tables/{relationship_links,events,sources,indicators}.csv` | registries | ids | tracked |
| `data/capability_space/curated/us_battery_cell_plants_ownership.csv` | 37 cell plants | pipeline_plant_id, ownership_type, technology_source, chinese_link, chemistry, nameplate_gwh | tracked |
| `data/capability_space/curated/mfg_performance_facts.csv` | 56 cited facts | fact id, value, unit, source | tracked |
| `data/capability_space/curated/preservation_overrides.csv` | evidence status by capability | capability_id, dimension, status, confidence | tracked |
| `outputs/capability_space/diagnostics/X_extensibility/stan_ratios_by_country.csv` | labour productivity index, labour share | country, year | tracked |
| `data/evidence_base/curated/parameters.yml` | parameters with usage restrictions (Evidence Base, not this module) | parameter_id, central_estimate, usage_restrictions | tracked |
| capspace `mappings/extension_battery_supply_chain.yml` | BSC activities | id, stage, requirements | uncommitted |
| capspace `curated/us_battery_chain_facilities.csv` | 135 facilities | stage, status, owner HQ, capacity, unit, licence_class | uncommitted |
| capspace `concordances/battery_chain_hs6.csv` | HS6 to stage | hs6, stage, specificity | uncommitted |
| capspace `outputs/.../K_battery_supply_chain/K0-K7*.csv` | stage diagnostics | stage_id, year | uncommitted |
| `outputs/capability_space/observations/`, `normalized/` | raw observations | indicator_id, status, value | git-ignored, exist only in capspace |

**Dependents.** Only the module's own scripts (66-68), helpers and tests, the source register, some Evidence Base studies, a memo README and one paper section refer to it. No file in `R/portfolio`, `config/portfolio` or the PAM memo scripts mentions a CAP or ACT id. There is no link to PAM today.

## 3. Mapping PAM stages to activities

| PAM id | Module activity | Relation (module to PAM) | Note |
|---|---|---|---|
| US_LI_CHEM | BSC-04 (+BSC-01) | partial | PAM plant is an integrated brine/DLE plant; the module splits extraction from conversion |
| US_PCAM | BSC-08 | broader | one activity covers pCAM, NMC, LFP and LMO |
| US_CAM_NMC | BSC-08 | broader | same row |
| US_CAM_LFP | BSC-08 | broader | same row; LFP process knowledge is not separated |
| US_GRAPHITE | BSC-09 (+BSC-07 for the natural route) | partial | |
| US_CELLS_NMC, US_CELLS_LFP | ACT-09 (+ACT-19) | broader | no chemistry split |

PAM does not model: mining (BSC-01/02/03), nickel, cobalt and manganese refining (BSC-05/06), electrolyte (BSC-10), separators (BSC-11), foils (BSC-12), binders (BSC-13), cans (BSC-14), packs and BMS (ACT-10/11), recycling (BSC-15/16), equipment (BSC-17/18, ACT-15).

In committed state `[N]`, lithium, pCAM, cathode and graphite all fall under one activity, ACT-08, with one shared set of five requirements. The stage split exists only in `[C]`.

PAM's own `config/portfolio/pilot_us/capability_map.csv` uses US_GRAPHITE, US_CATHODE and US_CELLS, which do not match the model's seven ids.

### Capabilities by PAM stage

| Stage | Essential (confidence) | Complementary or substitutable |
|---|---|---|
| Lithium chemicals, BSC-04 `[C]` | lithium-conversion (high), PRO-004 (medium) | SCI-001, SCL-001 (medium), SCL-002 (low) |
| Lithium extraction, BSC-01 `[C]` | PRO-010 (high), OPS-001 (medium) | lithium-conversion, SCL-001 (medium) |
| pCAM, CAM NMC, CAM LFP, BSC-08 `[C]` | cathode-synthesis (high), SCI-001 (high), TST-002 (medium), MFG-004 (medium) | SCL-002 (low) |
| Graphite anode, BSC-09 `[C]` | graphite-anode (high), SCI-001 (medium) | SCL-001, TST-002 (medium) |
| Graphite purification, BSC-07 `[C]` | graphite-anode (high) | SCL-001 (medium), PRO-010 (low) |
| Cells, ACT-09 `[N]` | electrode-coating (high), PRO-003 (high), TST-002 (high), SCL-002 (medium) | SCI-001 (high), EQP-004 substitutable (medium) |

**Shared across the chain:** SCL-001 (project delivery and infrastructure), SCL-002 (launch and ramp-up), SCI-001 (electrochemistry), PRO-004 parent (chemical processing), TST-002 (testing), EQP-004 (equipment). **Specific to a stage:** lithium-conversion, cathode-synthesis, graphite-anode, electrode-coating, PRO-003, separator-film, foil, electrolyte, black-mass.

**Rows that look inconsistent.** SCL-002 is essential for cells, complementary at low confidence for lithium and cathode, and absent for graphite. The absence is a gap in the mapping, not a finding that graphite needs no ramp-up capability.

## 4. Evidence for PAM's parameters

| PAM assumption | Where | Verdict |
|---|---|---|
| Learning b = -0.113 per doubling of finished plants, cells | `battery_chain.yml:241`, `pm_ctx_learning` in `pm_build.R` (line 15 at eed175df) | Sign and size partly supported for cells. Units, scope and starting point are not. |
| Same b for lithium, pCAM, cathode, graphite | same | No usable evidence; the parameter's own restriction forbids it |
| b applied to variable cost as well as capex | `pm_ctx_learning`, `pm_learned_plant` (lines 18, 167 at eed175df) | No usable evidence for materials cost |
| Learning shared across sponsors | `pm_follow_on_rows` | Weakly contradicted |
| Variable cost falls 3% a year for 5 years | `battery_chain.yml:241`, `pm_econ.R:71-72` | No usable evidence |
| Investment response theta 0.05, sigma 0.1, risk premium 0.5 | `battery_chain.yml:240` | No usable evidence |
| Additionality P1 - P0 | derived from the response | No usable evidence for manufacturing |
| Plant lives 25 / 20 / 15 years | `battery_chain.yml:83-173` | No battery evidence; the order of magnitude is not contradicted |
| Competitive margin 10% | `battery_chain.yml:303` | A normative user decision, not an empirical claim |
| Constant output from the first operating year, in plant economics | `pm_econ.R:58` | In tension with SCL-002 being essential for cells |

**Learning.** The only battery estimate is Barwick et al. 2025 (NBER w33378, working paper, structural model, draft extraction). The elasticity is -0.113 (SE 0.052), or 7.5% per doubling of one supplier's cumulative output, on model-recovered battery cost, for global suppliers in 2013-2020. Rivals' output gives about 4.4% of the effect of own output, imprecisely estimated. The Evidence Base record P-learning_rate (`parameters.yml:97-116`) gives bounds of -0.215 to -0.011, is `not_reviewed`, and says "Do not substitute for aggregate industry learning curves or apply to other technologies". PAM counts finished plants from zero, across sponsors, and applies b to capex and to all variable cost. With eight finished plants the multiplier is 9^-0.113 = 0.78 `[I]`.

Chip fabs learn at about 3.4% per doubling and Chinese wind at 4.3%; these are comparators, not substitutes.

**Auto-assembly learning is not battery-plant learning.** Levitt et al. 2013 follow one auto assembly plant for 47 weeks. The elasticity of -0.284 (SE 0.008) is on defects, not cost, and is associational. Transfer to battery cost: low. It supports only the qualitative point that a plant improves quickly early on and that much of the gain sits in the plant's systems.

**The 3% annual fall.** The matching record, P-cost_trajectory, is a data gap. The fall reaches 14.1% by the sixth operating year and applies to purchased materials too. On NMC cells that is about $9.9/kWh, against about $13/kWh of non-material cost `[I]`. It may also count the same own-learning twice, because the Barwick estimate already covers a supplier's own output `[I]`. The BatPaC yield assumption (89% rising to 95%) would save at most about 6% of material per good cell, and it is a model input, not an observation.

**Additionality.** P-investment_additionality (51% inframarginal, 38-79) is for US solar, associational, and marked "Do not apply to manufacturing investment". P-capital_investment_elasticity (3.69, SE 0.53; Zwick and Mahon) is a credible US estimate, but for depreciation allowances, and is marked not for grants or loans. A German study finds that a one-point cut in the maximum grant rate lowered total plant investment by about 7.4%. None of these gives a value for theta.

**Lives.** BEA fixed assets (capspace only, git-ignored) give equipment depreciation over net stock of 12.2% for electrical equipment and 11.8% for chemicals in 2025. That is a broad industry rate, not a battery plant life.

**Not varied in PAM.** The 100-draw uncertainty run (`battery_chain.yml:396-441`) varies demand, cost, price and trade inputs. It does not vary b, the 3% fall, theta, sigma, the risk premium, lives or the margin.

**Not represented in PAM.** Forgetting when plants idle, and technology transfer through joint ventures or licences. The corpus has evidence on both from other sectors and none for US batteries.

PAM line numbers are for eed175df. `pm_build.R` has uncommitted edits in this worktree that make the contract length a setting. They shift the lines by one or two and do not change the learning code.

## 5. Observable US capability by stage

**The facility register is circular with PAM.** 85 of its 135 rows come from PAM's own `pipeline_plants.csv`. Only the 50 electrolyte, separator and foil rows are new. It cannot serve as independent evidence on PAM's baseline.

Nameplate capacity, status December 2026 (my tabulation; operating includes ramping):

| Stage | Operating | Under construction | Announced | Paused | Cancelled |
|---|---|---|---|---|---|
| Lithium, kt LCE | 5 / 41.3 | 3 / 47.4 | 14 / 470.7 | 1 / 26.4 | 1 / 66 |
| pCAM, kt | 0 | 0 | 0 | 1 / 27 | 0 |
| CAM NMC, kt | 2 / 102.5 | 2 / 70 | 0 | 3 / 220 | 1 / 0 |
| CAM LFP, kt | 0 | 0 | 4 / 140 | 0 | 1 / 30 |
| Graphite, kt | 1 / 11.25 | 2 / 32.5 | 4 / 131.5 | 2 / 50 | 0 |
| Cells NMC, GWh | 10 / 325 | 5 / 174 | 0 | 3 / 107 | 1 / 32 |
| Cells LFP, GWh | 9 / 160.1 | 3 / 68 | 1 / 5.5 | 3 / 22 | 3 / 40 |

Tesla's 100 kt dominates operating NMC cathode, and PAM gives it 40% utilisation as a judgement.

**Origin of process knowledge.** Of 37 cell plants, 14 are wholly foreign-owned, 10 are joint ventures and 13 are domestic. `technology_source` is Korean, Japanese or Chinese for most; US-origin technology appears only at Tesla 4680, ONE, Forge Nano and Microvast. About 40 GWh of operating LFP capacity has a Chinese ownership, licence or equipment link. Licence terms are not public.

**Trade (K2) uses the wrong US codes for cathode and pCAM.** K2 reads NMC cathode from HS 2841.90 ($239m in 2025, 2.7% from China) and pCAM from 2853.90 ($112m). PAM's own research (`china_content.md:54`) finds that US customs books Korean and Japanese cathode under 3824.99 ($6.0-7.9bn a year, a residual code) and says "Do not use US-reported 2841.90 to size partner CAM". It places pCAM in 2825.90. The extension file leaves 3824.99 out. The K2 cathode and pCAM values therefore miss most of the trade. PAM's 115 kt is the sum of exports declared by Japan (67.6 kt) and Korea (47.8 kt).

Other K2 values for 2025: cells and packs (8507.60) $19.7bn, 59% from China; artificial graphite (3801.10) $529m, 26.7%, down from 65.7% in 2024; lithium carbonate $160m, 0.1%. The shares record direct customs origin, not Chinese content arriving through Korea or Japan.

**Export strength (K3).** No revealed advantage figure exists for cells, packs, cathode or pCAM. The stage figures for S2 (0.14) and S3 (1.27) mix many codes.

**Patents (K6), US share of inventors, 2021-25.** S4 25.7%, S3 26.5%, S2 26.4%, S8 17.6%. By narrower scope `[I]`: LFP family 33.0%, graphite anodes 27.1%, NMC family 20.4%, cell construction 18.8%, assembly machines 10.4% (Korea 42.5%). These are USPTO grants, so they favour US inventors, and they show invention, not production know-how.

**Employment.** NAICS 335911 (storage batteries, all types): 229 establishments and 32,169 employees in 2023 (CBP). CES gives 52,400 for the wider 33591 in the same year. OEWS 2025 covers 3359 as a whole: 175,990 jobs, 50.9% production, 10.7% architecture and engineering, 4.8% maintenance. The last ASM year is 2021. No source separates PAM's stages.

## 6. Rules an integration must respect

- `config/capability_space/vocab.yml:12-13`: missing and suppressed values stay missing; never fill them with 0.
- `vocab.yml:36-37`: `evidence_status` is "Never a score". `need` and `confidence` have no numeric weights.
- Industry statistics are never assigned to a capability.
- Facility capacity is never summed across units, and no facility on record is not proof that none exists.
- IEA base-case projections (K1c, K1d) stay separate from observed data.
- Mappings with status `draft` need expert review before use in the Explorer.
- Licences: 57 facility records carry GCIM data with unsettled redistribution terms; NAATBatt rows need notice and credit; Ward's rows are git-ignored.

## 7. Faults and gaps

1. The committed tables lack the BSC activities; the capspace tables have them, without the stage field and uncommitted.
2. The facility register is built from PAM's pipeline.
3. Cathode and cells are not split by chemistry, although PAM decides on chemistry.
4. K2 uses the wrong US codes for cathode and pCAM.
5. ACT-09 (`capability_matrix.csv:170`) says "Cell plants show steep learning in yield and cost (Barwick et al. 2025)" with strength "strong". The study is at supplier level, finds 7.5% per doubling, uses model-recovered cost and does not measure yield.
6. ACT-09's ramp-up row (`:172`) rests on Northvolt, "to be evidenced in curated facts". No such fact is on file.
7. PAM applies the cell learning rate to five non-cell stages and to purchased materials, against the parameter's restriction.
8. Literature links are tagged to families, not capabilities, so they cannot be joined to a stage.
9. Some operator names and units in the NAATBatt rows are corrupted.

**No evidence at all on:** observed US cell yield or scrap; ramp-up time by stage; learning in lithium, pCAM, cathode or graphite plants; supplier qualification time (listed as unmapped for BSC-04 and BSC-08); forgetting in battery plants; technology transfer from battery joint ventures; whether a US battery capability persists after support ends.
