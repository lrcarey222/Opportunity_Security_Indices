# Industrial Policy Strength: implementation note (review before build, 2026-11-25)

This note records what the repository review found before the Industrial Policy Strength module was
built: the existing architecture it plugs into, what it reuses, the taxonomy problems it has to work
around, the data gaps, and where the module lives. The methodology itself is in
`docs/industrial-policy-strength-methodology.md`; the developer guide is in
`docs/industrial_policy_strength_dev.md`.

## 1. Relevant existing architecture

| Area | Where | What it gives this module |
|---|---|---|
| Six supply-chain stages | `config/supply_chain_stages.yml`, `R/utils/supply_chain_stages.R` (`SUPPLY_CHAIN_STAGES`) | The canonical stage ids: Extraction, Refining, Components, Assembly, Deployment, Recovery. Labels: Extraction / Refining & Processing / Component Manufacturing / Final Assembly & Equipment / Deployment & Use / Recovery & Recycling. Stage is relative to the technology. |
| Technologies | `config/strategic_position.yml` `headline_techs`; `data/reference/energy_hs6_master.csv` | The 11 headline technologies (Batteries, Coal, Electric Grid, Electric Vehicles, Gas, Geothermal, Green Hydrogen, Nuclear, Oil, Solar, Wind); Semiconductors also appear in the HS6 master and the AIB electro-industrial scope. |
| Decision framework | `docs/strategic_position.md`, `R/strategic_position/` | Need -> Prize -> Position -> Choice -> Policy alignment, per country x technology x stage. Hard rule: observed policy never enters Need, Prize, Position or Choice. Strategic need is `supply_chain_need` (producing stages, within-cell percentile 0-1) and `deployment_need` (Deployment & Use, 0-1). |
| Observed policy today | `R/categories/policy/nipo_stage_policy.R`, `R/strategic_position/policy_priority.R`, `R/categories/policy/iea_policy_index.R` | NIPO measures attributed to cells by HS6 (stock/flow counts, support/protection split, subsidy USD, trade covered); IEA PAMS records tagged to stages by keywords; Revealed Policy Priority (a within-country percentile of attention). Attention, not strength: nothing compares the force of policy across countries. |
| Instrument families | `config/nipo_instrument_posture.csv` | Every GTA intervention type mapped to a family with support / protection flags. Reused as the starting point of the NIPO -> archetype map. |
| Prescriptive policy | `R/strategic_position/policy_design.R`, `config/posture_policy_design.csv` | What a posture calls for (fence, gate, build). Kept separate: this module scores what exists, not what is recommended. |
| US-only policy measures | `R/strategic_position/trade_restrictiveness.R` (TRI), `data/reference/trade_fence_explainer/fence_tools/` | Tariff rates by technology x stage; a future materiality input for trade instruments. |
| Curated, sourced policy evidence | `data/reference/partnership_evidence/policy_evidence.csv` | 569 verified/partial evidence rows with institution, amount, stage, URL and claim. The illustrative US records cite these ids. |
| Dashboard | `dashboard/` (React 19, react-router 7, Vite, Vitest) | Lazy route chunks; JSON data under `public/data/`. `/review` is a precedent for an internal place with no top-level tab. |
| Conventions | `AGENTS.md` | Pure functions in `R/`, IO only in `scripts/`, no hard-coded paths, no secrets. |

## 2. Components reused

- Stage ids and order from `SUPPLY_CHAIN_STAGES`; technology names exactly as in `headline_techs`.
- The GTA intervention types and families of `config/nipo_instrument_posture.csv` (the NIPO adapter maps
  each type to an instrument archetype and keeps the raw fields).
- The repo bootstrap (`scripts/utils/bootstrap.R`, `repo_root`) for paths.
- Sourced US evidence (`policy_evidence.csv`) for the illustrative records, cited by `evidence_id`.
- The NEIS source material, used to derive the ontology:
  - *The Indian Handbook of Energy Transition Policies* (R. Jain, May 2026): the 21 problems in five
    clusters, the five problem types, the eight diagnostic questions, the 198-instrument index, Section B
    on bundles, gateway versus downstream constraints and three sequencing rules.
  - *GABRIEL Framework Playbook* (March 2026): the S-curve stage taxonomy with best-fit tools and common
    mistakes, CATF's nine systemic bankability risks, design-quality items (conditionality, monitoring,
    durability), the weakness-tag library.
  - *Master policy S-curve components (audited)* workbook: 47 country x component rows with sector and
    component S-curve stages, existing and missing policies and risk severities. It is the closest thing
    to a need profile in the source material, and it is used as evidence for the illustrative profiles.
  - Not found locally: separate "policy sequencing" and "How to Do Industrial Strategy" documents. The
    handbook's Section B covers sequencing; the NYCW "Energy Industrial Strategy Playbook" docx exists
    under Convenings but was not used.

## 3. Taxonomy issues

1. **Battery cells are Assembly, not Components.** In the HS6 master `Battery Cells` sit in
   Batteries | Assembly (the module follows the master). Solar cells appear in both Components and
   Assembly; polysilicon and wafers in both Refining and Components. Need profiles are keyed by
   (technology, stage) as the master defines them and say which physical products they mean.
2. **Shared physical nodes.** Rare-earth compounds, metals and magnets are filed under both Electric
   Vehicles and Wind; transformers under Electric Grid and Solar. A policy record maps once to several
   (technology, stage) cells; it is never duplicated.
3. **"Critical Minerals" is not a technology.** IEA PAMS uses it as a tag; the AIB does not. Mineral
   policies map to the Extraction / Refining stages of the technologies that use the mineral.
4. **Three maturity scales.** The playbook (6 stages: R&D ... decline), the workbook (Stage 1 Solution
   Search ... Stage 5 Market Expansion) and the handbook (pre-commercial, early deployment, scale-up,
   mature, sunset) differ. The module adopts the playbook's six stages as canonical and maps the other two
   onto it (`config/industrial_policy/maturity_stages.csv`).
5. **TRL is not industrial maturity.** `R/categories/technological_readiness/` holds IEA ETP TRLs by
   technology x stage, global. They bound maturity (a TRL below 7 cannot be a mature industry) but do not
   give a country's industrial maturity.
6. **Legacy three-stage labels survive** in the old NIPO Domestic Intervention Score and the Sector
   export. The module accepts only the six stages and rejects Upstream / Midstream / Downstream.

## 4. Data gaps

- **No structured design evidence at scale.** NIPO gives instrument type, dates, HS6 codes, subsidy and
  trade values, and a title and URL. It does not give the binding constraint addressed, conditionality,
  monitoring, the implementing capacity or exit logic. Those must come from reading the measure
  (analyst or LLM extraction into structured evidence, then rules).
- **Materiality denominators.** Cell market size, cost gaps and unit costs are not stored per cell.
  Fiscal intensity and price wedges need them.
- **Country-specific industrial maturity** does not exist in the repo; only global TRLs.
- **Need profiles** (constraint weights per technology x stage) do not exist; the workbook's risk fields
  are the nearest evidence, for 47 components in a few countries.
- **Deployment-stage policy** is covered only by IEA PAMS text; NIPO has no Deployment evidence.
- **Completeness of the record set** is unknown for any cell: an empty cell means "no records", not
  "no policy".

## 5. Proposed module location

| Piece | Location |
|---|---|
| Ontology, fit matrices, need profiles, methodology parameters, version lock | `config/industrial_policy/` |
| Pure R engine (no IO) | `R/industrial_policy/` (`ips_*` functions) |
| IO: load config, score, export | `scripts/utils/industrial_policy_io.R`, `scripts/44_build_industrial_policy_strength.R` |
| Illustrative records, contexts, pilot review store | `data/reference/industrial_policy/` |
| Outputs | `data/processed/industrial_policy/` (gitignored), `dashboard/public/data/policy-strength/` |
| Tests | `tests/testthat/test-industrial-policy-strength.R` |
| Prototype view | `dashboard/src/policyLab/` at `/lab/policy-strength` (no tab, like `/review`) |
| Docs | `docs/industrial-policy-strength-methodology.md`, `docs/industrial_policy_strength_dev.md` |

The score is computed in R (one engine, deterministic, versioned) and exported as a fully decomposed
JSON bundle; the prototype only displays it. A TypeScript port for live what-if editing is a later option.
