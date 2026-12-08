# Argentina inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (2 programmes added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_8set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Argentina's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 13 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 46 Argentina NIPO measures linked to these cells (December 2026 extract): 24 folded, 22 excluded. |
| `pams_screen.csv` | All 27 IEA PAMS candidates: 6 folded, 21 excluded. |

No IEA PAMS records for Argentina are in force beyond those listed; most current support runs through the 2024 RIGI large-investment regime and the mining investment law. CAREM construction was halted in 2024.

Rebuild: extract with `OPSI_IPS_ISO3=ARG` / `OPSI_IPS_PAMS_COUNTRY="Argentina"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_arg_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/arg`.
Positions: `Rscript scripts/utils/ips_assign_positions.R arg`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set arg`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set arg --tag arg`.
