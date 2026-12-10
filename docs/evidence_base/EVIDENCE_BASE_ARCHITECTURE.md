# NEIS Industrial Policy Evidence Base: architecture

Version 0.1.0 (schema `config/evidence_base/vocab.yml` `schema_version`), December 2026. Status: minimum viable
evidence base. Every quality judgement and extraction in it is **AI-provisional** until a named researcher reviews it.

## 1. What the Evidence Base is for

The central question: **which industrial policy instruments work, against which investment barriers, under which
conditions, in which combinations, and with what economic, strategic and international consequences?**

The Evidence Base is research infrastructure for testing industrial-policy claims, including NEIS's own. It is built
so that it can say an instrument failed, that a claim is unsupported, or that the evidence is too thin to say anything.
It does not compute policy scores and it does not rank instruments.

## 2. Place in the NEIS analytical architecture

| Product | Question | Relationship to the Evidence Base |
|---|---|---|
| Opportunity and Security Indices | Where are the opportunities and vulnerabilities? | Supplies the technology x stage cells the evidence is indexed against (`technologies.csv` -> `neis_tech`; six stages in `vocab.supply_chain_nodes`). No data flows back. |
| Yards & Fences / AIB decision framework | Which strategic objective and posture applies to each capability? | Findings are tagged with the strategic choices they inform (`secure`, `preserve`, `catch_up`, `partner`, `accelerate`, `watch`). Claims from Y&F enter the claim registry. |
| AIB Explorer | What capabilities exist, where, and how should countries cooperate? | Interoperability evidence (`interoperability_cases`) and claim C13/C14 assessments. A future evidence-adjusted policy layer (section 8). |
| NEIS policy framework / IPS ontology (`config/industrial_policy/`) | Which instruments could address diagnosed barriers? | **The Evidence Base reuses its instrument and constraint ids** through crosswalks (`POLICY_TAXONOMY_CROSSWALKS.md`). |
| Industrial Policy Strength (`scripts/44`, methodology 0.9.0) | How well do policies correspond to identified constraints? | IPS is ex-ante fit and strength. Its section "Effectiveness (not scored)" is an empty interface; the Evidence Base is the evidence that interface was waiting for. It is **not** multiplied into IPS scores. |
| Federal spending tracker (`scripts/47-49`) | How much public support is deployed? | Intensity, not effectiveness. Supplies `policy_intensity` context for US cases only. |
| **Industrial Policy Evidence Base** | What evidence exists that interventions work? | This module. |
| Portfolio Allocation Model | Which combination of interventions under resource constraints? | Consumes `pam_export.json`: approved parameters with uncertainty, and data-gap flags. No PAM code exists in the repository yet (`osi-worktrees/portfolio` holds an empty branch), so the export is specified first (`PAM_EXPORT_SPECIFICATION.md`). |

The six concepts are kept apart everywhere in the schema and interface:

| Concept | Where it lives |
|---|---|
| Policy presence | NIPO, IEA PAMS, IPS records (not here) |
| Policy fit | IPS fit matrices (not here); the Evidence Base tests whether fit predicts effect |
| Policy intensity | IPS intensity, spending tracker; `policy_cases.policy_intensity` records the studied programme's intensity |
| Policy effectiveness | `findings` with `assessment` relative to the policy objective |
| Additionality | `findings.outcome_id = investment_additionality` and the additionality theme; never inferred from activity outcomes |
| Net economic and strategic benefit | `findings` on `social_return`, `net_fiscal_cost`, welfare; separate from activity outcomes |

## 3. Repository audit (December 2026)

| Asset | Location | What the Evidence Base reuses | Gap it leaves |
|---|---|---|---|
| IPS ontology: 30 instrument archetypes, 26 constraints in 9 families, 6 maturity stages, 5 competitive positions, 3 fit matrices, 5 sequencing rules, 23 planned effectiveness metrics | `config/industrial_policy/` | Instrument and constraint ids (crosswalks); maturity ids (`maturity_phases.csv` -> `ips_maturity_id`); sequencing rules become hypotheses to test in `POLICY_SEQUENCING_REVIEW.md` | Fit ratings (0-3) are expert judgements from the Jain handbook and the GABRIEL playbook, not evidence. No R&D tax credit, consumer subsidy or international-coordination archetype. Only 102 of 832 fit pairs rated. |
| GABRIEL Framework Playbook | External (cited in IPS methodology; not in repo) | Its six S-curve stages via IPS `maturity_stages.csv` | The playbook's "best-fit tools" per stage are untested claims: recorded in the claim registry (C06). |
| Partnership policy evidence | `data/reference/partnership_evidence/policy_evidence.csv` (568 rows) | Its provenance convention (claim, source, url, verification) informed the finding schema | It is evidence that policies *exist* (agreements, programmes), not that they work. Not imported. |
| Paper bibliography | `paper/references.bib` (125 entries) | Bib-key convention for `study_id` (`surname2020word`); 4 keys reused (`juhasz2024new`, `grossman2023supply` and others where they match) | Mostly index-construction and trade-data sources, not policy-evaluation literature. |
| Yards & Fences / strategic choices | `docs/yards_fences.md`, `R/strategic_position/` | The six choice ids | Y&F claims (narrow fences beat self-sufficiency) had no evidence register. |
| Six-stage supply chain, 11 technologies | `R/utils/supply_chain_stages.R`, IPS need profiles | Stage names and technology names | None. |
| Policy module sandbox | `/lab/policy-module`, `R/policy_module/` | None directly | Reads IPS scores as strength; makes no effectiveness claim. |
| Federal spending tracker | `outputs/federal_spending/` | Intensity context only | None. |
| Clusters and corridors research | No dedicated module found in the repository | Cluster archetypes therefore are not crosswalked yet; place-based evidence is indexed by instrument (`industrial_park_sez`, `place_based_incentive`, `cluster_coordination`, `regional_development_program`) | Add a crosswalk when the cluster archetypes are committed. |
| Country strategy memos | `docs/country_briefs.md`, `scripts/92` | Claims C01-C14 draw on them and on the AIB methodology | Memos cite policy evidence descriptively; none cite effect sizes. |
| Data-quality conventions | `docs/source_register.csv` approach, IPS `unknown != 0`, version lock | Unknown is never zero; provenance on every row; human-only statuses | — |

Methodological gaps found (not changed in the existing products; flagged for NEIS):

1. IPS fit ratings and sequencing rules are expert priors with no evidence links. The Evidence Base supplies evidence
   per instrument x barrier pair (`gap_map.csv` marks which IPS-rated pairs have any empirical evidence).
2. IPS treats deployment and consumer credits as `investment_tax_credit`; the evidence distinguishes consumer subsidies
   (pass-through, network effects) from factory investment credits. Proposed extension: `consumer_purchase_subsidy`.
3. No instrument family for international coordination exists anywhere in the repository; proposed extension
   `international_coordination` (11 subtypes, `instrument_crosswalk.csv`).
4. Effectiveness metrics in IPS are planned but empty. The Evidence Base outcome taxonomy (`outcomes.csv`, 65 outcomes,
   with an `activity_measure` flag) is a superset that can populate them.

## 4. Data model

The **finding**, not the paper, is the unit of evidence.

```
studies 1--n policy_cases 1--n findings 1--n effect_estimates
   |                |               \
   |                |                n--n claim_registry (via claim_evidence, with stance)
   |                n--n instruments (policy_case_instruments) -> IPS archetypes (crosswalk)
   |                n--n barriers (policy_case_barriers)      -> IPS constraints (crosswalk)
   1--n quality_assessments (11 dimensions + US applicability), bias_assessments (11 risks)
   1--n study_designs

curated cross-study tables (cite finding_ids / study_ids):
   policy_interactions, sequencing_cases, institutional_cases, interoperability_cases,
   claim_registry, claim_evidence, parameter_registry (cites estimate_ids)
```

Storage: one YAML file per study (`data/evidence_base/studies/<study_id>.yml`, format in `STUDY_TEMPLATE.yml`), so
records can be authored, reviewed and diffed one study at a time. Curated tables are YAML lists in
`data/evidence_base/curated/`. `scripts/50` compiles everything into normalised CSV tables
(`outputs/evidence_base/tables/`) and refuses to export if validation fails. Column definitions:
`docs/evidence_base/DATA_DICTIONARY.md`.

Identifiers: `study_id` follows the `paper/references.bib` convention; children are `<study_id>-pc<n>`,
`-f<n>`, `-e<n>`. Curated ids: `INT-nnn`, `SEQ-nnn`, `INST-nnn`, `IOP-nnn`, `C01-C14` (NEIS claims), `P-<mechanism>`.

## 5. Code layout

| Path | Role |
|---|---|
| `config/evidence_base/` | Vocabularies and crosswalks (`vocab.yml`, 8 CSVs), `search_protocol.yml` |
| `R/evidence_base/eb_compile.R` | YAML records -> relational tables (pure) |
| `R/evidence_base/eb_validate.R` | 10 validation families (pure) |
| `R/evidence_base/eb_synthesis.R` | Evidence map, instrument x outcome categories, gap map, claim summary, query engine (pure) |
| `R/evidence_base/eb_export.R` | PAM export with the verification gate; explorer bundle (pure) |
| `R/evidence_base/eb_discovery.R` | OpenAlex/Crossref URL building, parsing, dedupe, version detection, first screen (pure) |
| `scripts/utils/evidence_base_io.R` | All file IO |
| `scripts/50_build_evidence_base.R` | Compile, validate, synthesise, export (`--check` validates only) |
| `scripts/51_discover_literature.R` | Run the search protocol, append the search log, screen candidates |
| `scripts/52_build_evidence_explorer.R` | Self-contained HTML research interface from `evidence_base.json` |
| `scripts/53_query_evidence.R` | Command-line evidence query (section 23 questions) |
| `tests/testthat/test-evidence-base.R` | Validation, synthesis, export-gate and benchmark tests |

Only `yaml`, `jsonlite` and `curl` are required (no pipeline bootstrap), as in `scripts/44`.

## 6. Verification pipeline

`discovered -> screened -> abstract_reviewed -> full_text_reviewed -> draft_extraction -> source_checked ->
researcher_verified -> approved_for_model_calibration`

* AI agents may set statuses up to `draft_extraction`. An independent AI second pass may set `source_checked` with
  `verified_by: ai_second_pass` (the validator records who checked; the interface shows it). `researcher_verified` and
  `approved_for_model_calibration` require a named human in `verified_by`; the validator rejects anything else.
* Synthesis counts findings at `draft_extraction` or above and always reports how many were source-checked.
* Model export requires `approved_for_model_calibration` on every source estimate **and** human approval of the
  parameter. In version 0.1.0 no parameter meets that bar, so the PAM export carries data-gap and blocked flags only.

## 7. Integration contracts

* **PAM**: `outputs/evidence_base/pam_export.json`, schema `neis-evidence-base-pam/0.1.0`
  (`PAM_EXPORT_SPECIFICATION.md`). Values appear only for model-ready parameters.
* **Explorer / research interface**: `outputs/evidence_base/evidence_base.json`
  (`neis-evidence-base-explorer/0.1.0`), rendered by `scripts/52` into `outputs/evidence_base/explorer.html`.
* **IPS / AIB policy-strength**: read-only. The proposed evidence-adjusted layer (section 8) is a separate table keyed
  by IPS `instrument_id` x `constraint_id`; it does not modify `scripts/44` or any production score.

## 8. Proposed evidence-adjusted layer for the AIB policy-strength module (not implemented in production)

For each IPS cell x record, report beside (never multiplied into) the strength score:

| Field | Source |
|---|---|
| `targets_constraint` | IPS fit (existing) |
| `evidence_category` | Evidence Base category for the instrument x barrier (and instrument x outcome) in comparable maturity |
| `evidence_n_studies`, `evidence_n_causal` | Evidence map |
| `complements_present` / `complements_missing` | `policy_interactions` with type `necessary_prerequisite` or `positive_complementarity`, checked against the cell's other records |
| `documented_conflicts` | `policy_interactions` with type `negative_interaction` (e.g. tariffs on inputs of a supported downstream stage) |
| `capacity_demand` | `institutional_cases` on administrative requirements of the instrument |
| `international_spillover_flag` | `interoperability_cases` |

Where evidence is missing the layer reports `evidence_gap`; it never raises or lowers a country's score.

## 9. Principles enforced in code

| Principle | Enforcement |
|---|---|
| Finding, not paper, as the unit | Separate tables; validator requires findings per study |
| Activity is not success | `outcomes.activity_measure`; validator warns when an activity finding is described in productivity/competitiveness/welfare terms |
| Designs are not interchangeable | `causal_design_requirements` and `estimate_type_by_designation` checked |
| No single quality score | Quality stored as 11 dimensions + 11 bias risks + separate US applicability; no total is computed anywhere |
| Unverified findings stay out of models | PAM export gate; human-only statuses |
| No invented coefficients | `data_gap` parameters cannot carry values (validator error) |
| No universal rankings | Synthesis categories are per instrument x barrier / outcome; no cross-instrument ordering is produced |
| Contradictions surface | Synthesis category `mixed` whenever findings disagree; claim registry lists contradicting findings first |
