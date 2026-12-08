# Saudi Arabia inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (nothing missing), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_8set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Saudi Arabia's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 15 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 21 Saudi Arabia NIPO measures linked to these cells (December 2026 extract): 16 folded, 5 excluded. |
| `pams_screen.csv` | All 6 IEA PAMS candidates: 3 folded, 3 excluded. |

Only six PAMS candidates exist; most records come from statute and PIF announcements (many marked verify). Manara Minerals (mining assets abroad) is excluded.

Rebuild: extract with `OPSI_IPS_ISO3=SAU` / `OPSI_IPS_PAMS_COUNTRY="Saudi Arabia"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_sau_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/sau`.
Positions: `Rscript scripts/utils/ips_assign_positions.R sau`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set sau`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set sau --tag sau`.
