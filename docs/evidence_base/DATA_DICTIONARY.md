# Evidence Base data dictionary

Compiled tables are written by `scripts/50` to `outputs/evidence_base/tables/`. Multi-valued fields are pipe-joined
(`a|b`) in the wide tables and also available as long link tables. Controlled vocabularies are in
`config/evidence_base/`. Source format: `data/evidence_base/STUDY_TEMPLATE.yml` (study records) and
`data/evidence_base/curated/*.yml` (cross-study tables).

## studies
| Column | Description |
|---|---|
| study_id | `surname2020word` (bib-key convention) |
| title, authors, year, journal_or_publisher | Bibliographic details verified against Crossref/OpenAlex |
| doi, working_paper_id, url | Identifiers; `url` is the version actually read |
| publication_status, peer_review_status | `vocab.yml` |
| related_versions | Other versions (WP vs published): `relation :: label :: doi :: url` |
| summary | Original analytical summary |
| research_designs, primary_design | `research_designs.csv` |
| pillars, themes | sectors / tools / institutions; cross-cutting themes |
| countries, technologies, study_period | Scope (ISO3; `technologies.csv`) |
| funding_conflicts | As disclosed |
| full_text_availability | open_access / open_working_paper_version / paywalled_not_read / abstract_only / book_not_read |
| sources_consulted | Every URL read |
| review_status | Verification ladder |
| extracted_by, extraction_date, verified_by | Provenance of the record |

## policy_cases
| Column | Description |
|---|---|
| policy_case_id | `<study_id>-pc<n>` |
| program, objective | The intervention and its stated objective |
| legislation | Enabling law and provision where relevant (e.g. `IRA 45X`, `IIJA NEVI`, `CHIPS Act`, `ARP SLFRF`); used to filter recent US policy evidence |
| instrument_ids | `instrument_crosswalk.csv` (link table `policy_case_instruments`) |
| rationales, rationale_evidence | Public rationale(s) and whether the study establishes them |
| barriers | Private investment barriers (link table `policy_case_barriers`) |
| country, geographic_scale, technologies, supply_chain_nodes | Context |
| technical_maturity, commercial_maturity, industrial_maturity | `maturity_phases.csv` |
| trl, mrl, global_vs_domestic_maturity | Where reported |
| implementation_period, policy_intensity, eligibility, conditionality | Design and scale |
| design_features | `vocab.design_features` |
| complementary_policies, institutional_arrangements | Free text |

## findings
| Column | Description |
|---|---|
| finding_id | `<study_id>-f<n>` |
| policy_case_id | Blank for purely theoretical findings |
| research_question, pillar | The NEIS question it bears on |
| outcome_id | `outcomes.csv` |
| effect_sign | increase / decrease / no_detectable_effect / mixed / not_applicable |
| assessment | favourable / adverse / "null" / mixed / mechanism_only, relative to the policy objective |
| causal_designation | See `vocab.causal_designation`; must match the study's designs |
| principal_result, mechanism, conditions, limitations | Text |
| design_features_tested | `feature: result` pairs |
| source_location | Page / table / figure / section |
| strategic_choices | Y&F choices the finding informs |
| relevance | high / medium / low |
| verification_status, verified_by, check_note | Verification ladder and who checked |

## effect_estimates
estimate_id (`<study_id>-e<n>`), finding_id, outcome_measure, treatment_measure, estimate, unit (original),
estimate_type (observed_causal / observed_associational / modelled_counterfactual / calibrated_simulation /
descriptive_statistic / pooled_estimate), normalized_estimate + normalized_unit (only where defensible),
standard_error, ci_lower, ci_upper, ci_level, significance, sample_size, estimation_method, specification,
time_horizon, baseline, geography, technology, transferability, source_location, verification_status, verified_by,
check_note.

## quality_assessments / bias_assessments
One row per study x dimension (11 credibility dimensions + `us_applicability`) with rating and note; one row per study x
bias risk (11) with level and note. `assessed_by = ai_provisional` until reviewed.

## Curated tables (`data/evidence_base/curated/`)
| Table | Key fields |
|---|---|
| policy_interactions | interaction_id, intervention_a, intervention_b, additional_interventions, interaction_type, evidence_basis, outcome_affected, description, interaction_effect, necessary_conditions, timing, context, evidence_quality, source_finding_ids, source_study_ids |
| sequencing_cases | sequence_id, sequencing_type, earlier, later, gateway_condition, evidence_basis, finding, counter_evidence, conditions, source_finding_ids |
| institutional_cases | case_id, arrangement, country, governance_structure, implementing_agencies, decision_authority, coordination_mechanism, capacity_requirements, accountability, outcomes, successes_failures, us_transferability, evidence_type, source_study_ids, source_finding_ids |
| interoperability_cases | case_id, countries, sector, instruments, mechanism, evidence_kind (trade_integration / active_coordination), reciprocal_commitments, rationale, benefits, distribution, burden_sharing, trade_investment_effects, resilience_effects, costs_barriers, evidence_quality, source_study_ids, source_finding_ids |
| claim_registry | claim_id, statement, pillar, product, confidence, qualifications, boundary_conditions, evidence_gaps, revised_formulation, methodology_implications, research_priorities, last_review_date, review_status, history |
| claim_evidence | claim_id, finding_id, stance (supports / contradicts / qualifies / context), note |
| parameter_registry | see `PAM_EXPORT_SPECIFICATION.md` |

## Discovery (`data/evidence_base/discovery/`)
`search_log.csv` (append-only query log), `candidates.csv` (screened candidates of the latest run),
`citation_leads.csv` (leads from extraction, with the reason found).
