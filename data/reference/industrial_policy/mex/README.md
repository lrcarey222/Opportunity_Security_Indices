# Mexico inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (2 programmes added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_8set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Mexico's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 12 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 31 Mexico NIPO measures linked to these cells (December 2026 extract): 17 folded, 14 excluded. |
| `pams_screen.csv` | All 74 IEA PAMS candidates: 13 folded, 61 excluded. |

Most IEA PAMS candidates predate the 2013 and 2025 electricity reforms and are excluded as superseded; the 2025 electricity law restores CFE dominance, so private renewables score low.

Rebuild: extract with `OPSI_IPS_ISO3=MEX` / `OPSI_IPS_PAMS_COUNTRY="Mexico"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_mex_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/mex`.
Positions: `Rscript scripts/utils/ips_assign_positions.R mex`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set mex`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set mex --tag mex`.
