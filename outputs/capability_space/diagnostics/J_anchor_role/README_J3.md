# J3. Option value: how much of other technologies' requirements the US auto pilot's capabilities already name

**What is shown.**
- `J3_option_value_by_requirement.csv`: one row per requirement of each non-auto technology mapped onto the capability registry (activity x capability, from `grid_activities.yml` and `extension_*.yml` in `data/capability_space/mappings/`), plus one row per `unmapped_requirements` entry (`row_type = unmapped_requirement`, with the nearest existing capability and why it does not cover the need).
- Each mapped requirement is placed in one class, compared with the 20 auto pilot activities (`ACT-*` in `pilot_activities.yml`; other extensions never count as auto):
  - `auto_anchored_essential`: the exact capability id is required by at least one auto activity and is `essential` to at least one;
  - `same_capability`: the exact id is required by auto activities, but only as complementary or substitutable;
  - `same_base_capability`: only the base capability is shared (e.g. the technology needs `CAP-DES-003-grid-inverter`, auto needs `CAP-DES-003-ev-traction-inverter`);
  - `not_in_auto`: neither the id nor its base is required by any auto activity.
- Side columns: which auto activities require the id (`auto_same_in`), in which it is essential (`auto_essential_in`), base-only matches (`auto_base_only_in`, `n_auto_base_essential`), the ICE/EV relation of the capability in auto (`auto_ice_ev_relations`; `ice_declining` there means the overlap rests on a capability the pilot hypothesises will shrink in autos), and the mapping's own essentiality, confidence and basis.
- `J3_option_value_by_technology.csv`: counts per class, the same counts for the technology's essential requirements only, the number of unmapped requirements, and shares on two named denominators side by side: `share_of_mapped_*` (mapped requirements) and `share_of_listed_*` (mapped + unmapped). No composite or score.
- `J3_option_value.png`: requirement counts per technology by class, with unmapped requirements as a separate segment.

**Results (descriptive).**
- **Stationary storage (BES)**, status: DRAFT. AI-drafted (2026-12-20); NOT reviewed by a domain expert. Treat every row as a hypothesis. 4 activities, 27 mapped requirements (21 essential), 22 distinct capabilities. Same capability as an auto activity: 25 (93% of mapped), of which essential to at least one auto activity: 23 (85%). Same base capability only: 2 (7%). Registry capability not used by auto: 0 (0%). Unmapped requirements: 6 (18% of mapped + unmapped). Low-confidence mappings: 4.
- **Battery supply chain (BSC)**, status: DRAFT. AI-drafted (Claude, 2026-12-21); NOT reviewed by a domain expert. Treat every row as a hypothesis. 18 activities, 74 mapped requirements (38 essential), 32 distinct capabilities. Same capability as an auto activity: 56 (76% of mapped), of which essential to at least one auto activity: 48 (65%). Same base capability only: 13 (18%). Registry capability not used by auto: 5 (7%). Unmapped requirements: 9 (11% of mapped + unmapped). Low-confidence mappings: 8.
- **Defense ground vehicles (DGV)**, status: DRAFT. AI-drafted (Claude, 2026-12-20). NOT REVIEWED: every row needs expert review before use. 5 activities, 35 mapped requirements (28 essential), 33 distinct capabilities. Same capability as an auto activity: 34 (97% of mapped), of which essential to at least one auto activity: 29 (83%). Same base capability only: 1 (3%). Registry capability not used by auto: 0 (0%). Unmapped requirements: 11 (24% of mapped + unmapped). Low-confidence mappings: 7.
- **Grid equipment (GRD)**, status: AI-drafted from engineering literature and DOE/industry reports, NOT yet reviewed by a sector expert. 16 activities, 82 mapped requirements (64 essential), 38 distinct capabilities. Same capability as an auto activity: 50 (61% of mapped), of which essential to at least one auto activity: 37 (45%). Same base capability only: 2 (2%). Registry capability not used by auto: 30 (37%). Unmapped requirements: not recorded (the file has no unmapped_requirements list; unknown, not zero). Low-confidence mappings: 3.
- **Heat pumps (HPC)**, status: DRAFT. AI-drafted (Claude, 2026-12-20). NOT REVIEWED: needs expert review before any result built on it. 5 activities, 30 mapped requirements (23 essential), 23 distinct capabilities. Same capability as an auto activity: 28 (93% of mapped), of which essential to at least one auto activity: 26 (87%). Same base capability only: 2 (7%). Registry capability not used by auto: 0 (0%). Unmapped requirements: 4 (12% of mapped + unmapped). Low-confidence mappings: 4.
- **Industrial robotics (ROB)**, status: DRAFT. AI-drafted (Claude, 2026-12-20). NOT REVIEWED by a domain expert; do not cite. 5 activities, 27 mapped requirements (20 essential), 21 distinct capabilities. Same capability as an auto activity: 25 (93% of mapped), of which essential to at least one auto activity: 23 (85%). Same base capability only: 2 (7%). Registry capability not used by auto: 0 (0%). Unmapped requirements: 5 (16% of mapped + unmapped). Low-confidence mappings: 3.

Essential requirements only:
- BES: of 21 essential requirements, 18 name a capability essential to an auto activity, 1 a capability auto uses only as non-essential, 2 share only a base capability, 0 are not used by auto.
- BSC: of 38 essential requirements, 20 name a capability essential to an auto activity, 6 a capability auto uses only as non-essential, 9 share only a base capability, 3 are not used by auto.
- DGV: of 28 essential requirements, 24 name a capability essential to an auto activity, 3 a capability auto uses only as non-essential, 1 share only a base capability, 0 are not used by auto.
- GRD: of 64 essential requirements, 30 name a capability essential to an auto activity, 6 a capability auto uses only as non-essential, 2 share only a base capability, 26 are not used by auto.
- HPC: of 23 essential requirements, 21 name a capability essential to an auto activity, 0 a capability auto uses only as non-essential, 2 share only a base capability, 0 are not used by auto.
- ROB: of 20 essential requirements, 18 name a capability essential to an auto activity, 0 a capability auto uses only as non-essential, 2 share only a base capability, 0 are not used by auto.

Capabilities most often behind `auto_anchored_essential` requirements:
- CAP-TST-002 Electrical, electrochemical and power-device testing: 16 requirements (BES, BSC, DGV, GRD, HPC)
- CAP-MFG-003 Electrical and electromechanical assembly: 11 requirements (BES, DGV, GRD, HPC, ROB)
- CAP-SCL-001 Industrial facility design and construction: 11 requirements (BSC, GRD)
- CAP-MFG-004 Manufacturing quality management: 9 requirements (BES, BSC, DGV, GRD, HPC, ROB)
- CAP-EQP-003 Industrial automation and robotics integration: 8 requirements (BES, BSC, DGV, GRD, HPC, ROB)
- CAP-PRO-009 Joining process engineering (welding, bonding, fastening): 8 requirements (BES, DGV, GRD, HPC, ROB)
- CAP-PRO-004 Metallurgical and chemical refining process engineering: 7 requirements (BSC)
- CAP-PRO-007 Electric machine and magnetics manufacturing process engineering: 7 requirements (GRD, HPC, ROB)
- CAP-SCI-001 Electrochemistry and electrochemical materials science: 7 requirements (BES, BSC)
- CAP-DES-001 Mechanical and structural design: 6 requirements (BES, DGV, GRD, HPC, ROB)

Registry capabilities these technologies need that no auto activity requires (`not_in_auto`):
- CAP-DES-009 High-voltage insulation and dielectric systems engineering: 8 requirements (GRD)
- CAP-TST-005 High-voltage and high-power testing: 7 requirements (GRD)
- CAP-PRO-010 Mineral extraction and beneficiation process engineering: 5 requirements (BSC)
- CAP-PRO-011 Wire and cable manufacturing process engineering: 3 requirements (GRD)
- CAP-DES-011 Current interruption and switching apparatus design: 2 requirements (GRD)
- CAP-PRO-012 Flat-rolled specialty and electrical steel process engineering: 2 requirements (GRD)
- CAP-SYS-004 Power-system engineering and grid integration: 2 requirements (GRD)
- CAP-DES-010 Static electromagnetic apparatus (transformer and reactor) design: 1 requirements (GRD)
- CAP-DES-011-sf6-free SF6-free switchgear design: 1 requirements (GRD)
- CAP-EQP-005 Semiconductor and electronics process equipment: 1 requirements (GRD)
- CAP-ORG-002 Technology commercialization and licensing: 1 requirements (GRD)
- CAP-PRO-012-goes Grain-oriented electrical steel (GOES) production: 1 requirements (GRD)
- CAP-SFT-005 Operational-technology (OT and ICS) cybersecurity: 1 requirements (GRD)

**What this does not show.**
- **High overlap is largely built in.** The capability registry was written for the auto pilot: 62 of its 87 capabilities and manifestations are required by at least one auto activity, and 74 share a base capability with one. A requirement can only land in `not_in_auto` if it uses one of the other 25, so near-total overlap of mapped requirements is expected and is not by itself evidence of an anchor role. The informative counts are the `unmapped_requirements` (needs the registry, and hence the auto-derived capability set, does not describe) and the split between `auto_anchored_essential` and the weaker classes.
- **The mappings are hypotheses.** Every technology was AI-drafted in December 2026 and has not been reviewed by a domain expert (`mapping_status`). The grid equipment pilot (GRD) added new capabilities to the registry where none fitted, instead of listing unmapped requirements, so its unmapped count is `not recorded` (NA), not zero, and its needs outside the auto set appear as `not_in_auto`.
- **Unweighted counts.** Every requirement row counts once, whatever its cost, scarcity or importance; the module assigns no importance weights. A technology with many rows on a few broad capabilities (e.g. CAP-TST-002, CAP-MFG-003) can show high overlap for that reason.
- **Overlap is potential, not feasibility.** A shared capability id says the same kind of capability is named on both sides. It does not say US auto firms, plants or workers have it at the level, scale or certification another industry needs, that they could switch, or at what cost. It says nothing about US capability levels at all.
- **Granularity.** Capabilities are registry-level categories. A same-id match can hide differences inside the category (several drafters flagged partial fits as low confidence); `same_base_capability` is weaker still.
- **Unmapped requirements are a lower bound of the gap.** They are the needs each drafter judged no registry capability covers; a different drafter or a reviewer may list more or fewer. Their essentiality is not recorded consistently, so they are counted, not classed.
- **Auto includes ICE.** The comparison set is the whole auto pilot, including ICE-only activities; check `auto_ice_ev_relations` before reading overlap with a declining capability as durable.
- No causal claim: this is a description of the mapping files, not evidence that the auto industry created or sustains any capability another industry uses.

Built by `scripts/capability_space/diag_option_value.R` from the mapping YAMLs directly (extension_battery_supply_chain.yml, extension_defense_ground_vehicles.yml, extension_heat_pumps.yml, extension_industrial_robotics.yml, extension_stationary_storage.yml, grid_activities.yml, pilot_activities.yml) and `capabilities.csv`; it does not need a `scripts/66` rebuild. Pure helpers: `R/capability_space/cs_option_value.R`.
