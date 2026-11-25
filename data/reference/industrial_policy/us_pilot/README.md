# US pilot inputs (draft, not reviewed)

`contexts.csv`: the 18 Batteries / Solar / Electric Grid x six-stage cells of the US pilot, each with an
industrial-maturity call (the maturity of the US capability or market, not of the technology), its confidence,
rationale and evidence ids (`data/reference/partnership_evidence/policy_evidence.csv`), and the cell's
objectives.

Objectives follow the AIB strategic choice for the US cell (`strategic_position_tbl`, scripts/26), so they are not
a new judgement: Secure and Partner -> security; Preserve and Catch Up -> competitiveness and security;
Accelerate and Watch -> deployment (Watch since NEIS decision F5); not assessed -> blank (the objective sub-score then cannot check the match
and lowers its confidence).

The need profiles for the same cells are in `config/industrial_policy/need_profiles.csv` (profile ids
`batteries_*`, `solar_*`, `grid_*`). No policy records are scored against these cells yet; open judgements are in
`docs/industrial_policy_strength_decision_sheet.md`.

Score once records exist:
`OPSI_IPS_CONTEXTS=data/reference/industrial_policy/us_pilot/contexts.csv Rscript scripts/44_build_industrial_policy_strength.R`
