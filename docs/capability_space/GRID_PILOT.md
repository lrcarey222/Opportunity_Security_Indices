# Grid equipment pilot (technology `grid`)

The second pilot of the Industrial Capability Space, after US auto/EV. It maps the US grid equipment manufacturing chain to capabilities and runs the same descriptive diagnostics (Outputs A–I) on it. The code paths are shared with the auto pilot; a technology is selected with `--technology=grid`. The shared code reproduces the auto outputs from the same inputs. The committed auto outputs did change where shared inputs changed: Outputs B, C, E (OEWS occupational method) and I, and the ontology tables. See "Changes to the auto outputs" in `DIAGNOSTICS.md`.

**Merged with main 2026-12-23.** Rebuilt together with the anchor role (J) and the battery chain (K). Every grid CSV keeps its values from the 2026-12-22 build. The only change is the electrical-steel capability id, now CAP-PRO-012 and CAP-PRO-012-goes (CAP-PRO-010 is mineral extraction, from the battery chain).

**Status (2026-12-22):** research draft. The activity mapping and the eight new capabilities are AI-drafted from engineering literature and DOE/industry reports. No sector expert has reviewed them yet, and confidence is set conservatively. Descriptive only: no scores, no rankings, no recommendations.

## Scope decision (2026-12-21)

- **In scope:** the manufacturing chain from electrical steel to high-voltage testing. That covers core materials, transformers and their components, insulators and arresters, cables and conductors, switchgear, protection relays, grid power electronics, grid-grade power semiconductors and HV test infrastructure.
- **Out of scope:** substation EPC and O&M, grid operations software (EMS/ADMS) and meters. These are services or software, or have no distinct HS6 code or AIB node, so the trade outputs could not cover them. Their draft ids, GRD-16 to GRD-18, are left unused so the ids stay stable if the scope is widened later.
- **Transition axis:** legacy to modernized grid equipment. "Modernized" means inverter-based resources, HVDC, SF6-free and digital (IEC 61850) equipment. Each requirement carries a `transition_relation` (`shared`, `modernization_increasing`, `modernization_new`, `legacy_declining`, `not_grid_specific`), the counterpart of `ice_ev_relation` in the auto pilot. These relations are research hypotheses. The palette, labels and focal domains are in `config/capability_space/module.yml` under `technologies.grid`.

## The 16 activities

Mapping file: `data/capability_space/mappings/grid_activities.yml` (top-level `technology: grid`). It has 82 requirement rows:
- **Transition relation:** 55 shared, 20 modernization_increasing, 7 modernization_new. No row is `legacy_declining`.
- **Need:** 64 essential, 14 complementary, 4 substitutable.
- **Confidence:** 36 high, 43 medium, 3 low.

| Id | Activity | Requirements |
|---|---|---|
| GRD-01 | Grain-oriented electrical steel (GOES) production | 6 |
| GRD-02 | Amorphous and nanocrystalline core alloys (ribbon) and amorphous cores | 4 |
| GRD-03 | Transformer core manufacturing (slitting, cutting, step-lap stacking, wound cores) | 5 |
| GRD-04 | Transformer windings and insulation system | 5 |
| GRD-05 | Large power transformer design and engineering (GSU, autotransformer, HVDC converter transformer) | 5 |
| GRD-06 | Large power transformer manufacturing and factory acceptance testing | 7 |
| GRD-07 | Distribution transformer manufacturing (pad-mount, pole-mount, dry-type) | 6 |
| GRD-08 | Bushings, on-load tap changers and transformer accessories | 5 |
| GRD-09 | Line and station insulators and surge arresters | 4 |
| GRD-10 | HV/EHV and submarine power cable and accessories | 6 |
| GRD-11 | Overhead conductors (ACSR, AAAC, advanced composite-core) and conductor wire | 3 |
| GRD-12 | MV/HV switchgear and circuit breakers (AIS, GIS, vacuum, SF6-free) | 6 |
| GRD-13 | Protection relays, IEDs and substation automation (IEC 61850) | 5 |
| GRD-14 | Grid power electronics systems (HVDC LCC/VSC, FACTS/STATCOM, grid-forming PCS) | 7 |
| GRD-15 | Grid-grade power semiconductor modules (press-pack IGBT, HV SiC, thyristors) | 4 |
| GRD-19 | Grid equipment testing and certification infrastructure (high-power, impulse, type-test labs) | 4 |

The mapping reuses 26 existing capabilities, the CAP-DES-003-grid-inverter manifestation from the earlier power-electronics demo, and the new capabilities and manifestations below.

## New capabilities (granularity rules G1, G2, G3 in `ONTOLOGY.md`)

The definitions are in `data/capability_space/ontology/capabilities.yml` under "Grid pilot additions". G1 asks for two or more uses and an observable signature. G2 asks for a difference from existing capabilities in both signature and likely transferability. All eight have `transferability: hypothesized`.

| Id | Capability | G1: uses and signature | G2: why not an existing capability | Confidence |
|---|---|---|---|---|
| CAP-PRO-012 | Flat-rolled specialty and electrical steel process engineering | GOES (transformers), non-oriented steel (motors, including EV traction motors), advanced high-strength steel. NAICS 331110/331221; SOC 51-4021/51-4023/17-2131; CPC C21D8/12, H01F1/147. | CAP-PRO-004 is chemical refining (reactors, solvent extraction). Rolling and annealing lines differ in equipment and occupations, and transfer differently. | High on the need; medium on scope (whether amorphous ribbon belongs here) |
| CAP-PRO-011 | Wire and cable manufacturing process engineering | Power cable, building wire, magnet wire, automotive harness wire, telecom. NAICS 335929/331420/331318/332618; CPC H01B13, B21C1. | CAP-PRO-002 is coating and film processing; drawing, stranding and extrusion lines are different equipment. | Medium |
| CAP-DES-009 | High-voltage insulation and dielectric systems engineering | Transformers, cables, GIS, bushings, HV rotating machines, HVDC, rail traction. CPC H01B3/17/19, H01F27/32, H02G; NAICS 335311/335929/335932/327110; partial-discharge and impulse labs. | CAP-SYS-003 covers vehicle systems at 1 kV or below. kV-to-MV dielectric design uses different tools and labs and has not been shown to transfer from 800 V vehicles. | Medium-high; the main doubt is the family (DES or SCI) |
| CAP-DES-010 | Static electromagnetic apparatus (transformer and reactor) design | Power, distribution, converter and traction transformers; reactors. CPC H01F27/H01F30/H01F38; NAICS 335311. | CAP-DES-004 covers rotating machines (H02K, NAICS 335312). Patent groups and design tools differ, and short-circuit-force and stray-loss know-how is specific to static apparatus. | Medium; see Q4 |
| CAP-DES-011 | Current interruption and switching apparatus design | HV/MV and LV breakers, tap-changer diverters, DC breakers and contactors for EVs and storage, rail. CPC H01H33/H01H9/H01H71, H02B; NAICS 335313/335314. | No existing capability covers arc physics. | Medium |
| CAP-SYS-004 | Power-system engineering and grid integration | Utilities, equipment makers, HVDC/BESS/PV plants, data centres, industrial power systems. SOC 17-2071; CPC H02H, H02J3; NAICS 541330/221121. | CAP-DES-003 is converter hardware and CAP-SFT-001 embedded functional safety; neither covers network-level analysis. | High on the need; medium on the SYS family |
| CAP-SFT-005 | Operational-technology (OT and ICS) cybersecurity | Grid, water, pipelines, manufacturing. SOC 15-1212; CPC H04L63, H04L9. | CAP-SFT-003 (PLC/SCADA/MES programming) has different occupations and transferability. | Medium; weak observability in classifications |
| CAP-TST-005 | High-voltage and high-power testing | Transformers, switchgear, cables, insulators, HVDC valves, rotating machines. NAICS 541380; specialised labs; G01R31 (shared with CAP-TST-002). | CAP-TST-002 needs only bench equipment. HV labs need multi-MV impulse generators and short-circuit generators, which are scarce shared assets that transfer differently. | Medium-high; observing it in data mostly needs a facility list (G1 signature weakest) |

**Manifestations (G3, now worded for any technology):**
- **CAP-PRO-007-transformer-core.** Step-lap stacking and burr control. It could also stay within CAP-PRO-007.
- **CAP-PRO-012-goes.** One US producer, a historically licensed process, and a transformer bottleneck.
- **CAP-DES-011-sf6-free.** Required as the EU F-gas Regulation 2024/573 phases out SF6.

**Considered and not proposed:**
- **Technical ceramics forming and firing.** G1 plausibly holds, but the grid use is thin (Q7).
- **SF6 gas handling.** Declining, with no positive signature beyond handling certification (Q6).

## Open questions for a sector-expert reviewer

1. **Large power transformer design (Q4).** Should CAP-DES-010 be its own capability, or a manifestation of CAP-DES-004 (rotating machines)? This is the most judgement-heavy split.
2. **Amorphous ribbon (Q5).** Should it be its own activity (GRD-02) or part of GRD-01? Does planar-flow casting belong in CAP-PRO-012? Ribbon has no HS6 code or AIB node, so the trade outputs are empty for GRD-02, and its NAICS placement (331110) is uncertain.
3. **SF6 (Q6).** Should the declining SF6-handling requirement be represented at all? The mapping currently has no `legacy_declining` row. The draft placeholder that mapped SF6 handling to CAP-SFT-001 was dropped as wrong.
4. **Family fit (Q7).** CAP-SCL-001 (dry rooms, cleanrooms), CAP-TST-004 (FMVSS/EPA/UNECE homologation) and CAP-SYS-003 (vehicle HV systems) are written in vehicle or battery terms. The grid mapping uses SCL-001 for large power transformer and cable plants (GRD-06, GRD-10) and TST-004 for test and certification (GRD-19), both loosely; SYS-003 is not used. Should their definitions be broadened, or should these rows move? A technical-ceramics capability is a related open point.
5. **Scope of services (Q10).** Should substation EPC and O&M, grid software and meters come into scope? They would need a services and software evidence base, because neither trade nor manufacturing statistics cover them.
6. **Other points:**
   - **AIB node membership (Q3).** Where do 854411/854419 (winding wire), 853590 (tap changers), 853540 (arresters) and 854130 (HVDC thyristors) sit?
   - **Relays.** HS 853641/853649 are outside the OSI/dictionary basket. The grid trade basket tags them `ambiguous` and links them to GRD-13.
   - **Claims to verify before any confidence is raised (Q8):**
     - DOE figures on the import share of large power transformers (GRD-06);
     - the outcome of the DOE 2024 distribution-transformer rule for amorphous versus GOES cores (GRD-02);
     - the EU 2024/573 stage dates (GRD-12);
     - US high-power lab capacity (GRD-19);
     - supplier concentration in on-load tap changers and bushings (GRD-05/08);
     - the 2023–2025 expansion announcements (GRD-07).

## Data coverage and limits

All coverage notes are printed on the grid charts.

- **Industries.** NAICS codes are broader than grid equipment, and the statistics cannot separate the grid share:
  - 335311 covers all transformers, including specialty units.
  - 335313 covers all switchgear, including industrial.
  - 335999 covers static converters, inverters and UPS.
  - 331110 covers all iron and steel; electrical steel is a small part.
  - 327110 includes pottery and plumbing fixtures.
  - 334515 covers all electrical test instruments.
  - The grid industries have `role: extension` in `module.yml`. 3353, 335311 and 335313 are shared with the auto pilot's comparators; 335999 and 334515 are listed once, under `role: battery_chain`.
- **Trade** (`concordances/grid_trade_hs6.csv`: 46 HS6 codes in 16 product groups; derived groups `basket:grid:<group>`):
  - **Shared codes.** 850440 (static converters), 850490 (parts) and 854129 (power transistors) also serve EVs, data centres and consumer electronics. Generators 850161–850164 are context only.
  - **Ambiguous codes.** Relays 853641/853649 are tagged `ambiguous`.
  - **Atlas.** Some grid HS6 codes have no HS92 code of their own and map to a broader one (e.g. 722511 and 722611 to 722510).
  - **Census.** The new Census calls are in the 2026-12-21 vintage; the rest are read from the 2026-12-18 cache.
- **Patents.** Seven grid domains: grid_transformers, grid_switchgear_protection, grid_cables_insulation, grid_power_electronics, smart_grid, electrical_steel and grid_steel_alloys_broad.
  - **Matching.** The CPC scope rows (`GRD-` ids) belong to the `core` scope set and are matched in their own layer, separate from the auto layer and from the battery-stage overlay (`BSC-` ids). A patent counts at most once per domain, but it can count in both a grid and an auto domain.
  - **Steel alloys.** C22C38 covers all steel alloys, so it has its own broad domain.
  - **Source.** US grants only, so expect home bias.
- **Prices** (`bls_ppi_via_fred`, new source). 29 FRED producer-price series, including transformers, switchgear, energy wire and steel mills.
  - BLS publishes no electrical-steel PPI. Cold-rolled sheet and strip is used as a labelled proxy.
  - Each series keeps its own base period, so compare changes, not levels.
  - PCU3353113353111 ends in 2023-02 and PCU335921 in 2025-06.
- **Occupations** (OEWS). Phase C adds SOC 51-2028 (electrical and electronic equipment assemblers) for the focal and priority industries and 335900. At 335900, 87 detailed cells are published and 113 are not.
- **County structure** (CBP). From 2017 Census publishes few detailed-industry county cells: in 2023, 335311 has 10 county cells covering 43 of 234 establishments. County detail for the grid codes is usable for 1998–2016 only. Before NAICS 2012, 331110 is pieced together from 331111 and 331112.
- **Literature.** No grid relationship link exists yet. Output H is an explicit empty state, and every link-based cell of Output I is `unknown`. The auto pilot's literature links are not reused, because they come from automotive and general-manufacturing studies. `grid/H_evidence_inventory/candidate_studies.csv` lists government reports a reviewer could screen. They are not screened and not linked.
- **Preservation matrix.** The grid version keeps only the capabilities the grid activities require, their base capabilities and their families: 46 rows. The focal-dependence dimension is `dependence_on_domestic_grid`, measured against `focal_domains` (grid_equipment, power_electronics, renewable_inverters). The obsolescence note comes from `tables/capability_transition_summary_grid.csv`. No grid curated overrides exist yet; to add one, put a row with `technology` = `grid` in `curated/preservation_overrides.csv`.

## How to run

```
# 1. Acquire or refresh (cached by vintage; pin dates with OPSI_CS_VINTAGE)
Rscript scripts/capability_space/fetch_trade.R --only=basket,hs        # --reuse-vintage=<older vintage> reads its files first
Rscript scripts/capability_space/fetch_trade.R --only=naics
Rscript scripts/capability_space/fetch_trade.R --only=atlas
Rscript scripts/capability_space/fetch_patents.R                       # build stage; grid CPC rows are a separate layer
Rscript scripts/capability_space/fetch_productivity.R                  # includes the ppi part
Rscript scripts/capability_space/fetch_occupations.R                   # OPSI_CS_BASE_VINTAGE reads an earlier cache first
Rscript scripts/capability_space/fetch_census_structure.R
# 2. Compile (writes tables/capability_matrix_grid.csv and capability_transition_summary_grid.csv)
Rscript scripts/50_build_evidence_base.R
Rscript scripts/66_build_capability_space.R --strict
# 3. Diagnostics for the grid pilot (or --technology=all for auto then grid)
Rscript scripts/67_capability_space_diagnostics.R --technology=grid
Rscript scripts/capability_space/diag_registry.R --technology=grid     # B, H, I only
```

- **Outputs:** `outputs/capability_space/diagnostics/grid/<letter>_<name>/`. The auto outputs stay at the top level of `diagnostics/`.
- **Specs:** per-diagnostic settings are in `config/capability_space/technologies/grid/<step>.yml`, read with `cs_tech_spec()`. The registry spec, `registry.yml`, holds the matrix tables, the relation column, the chart text and coverage caveat, the preservation settings and the candidate studies.
