# India inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (3 programmes added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_4set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of India's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 40 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 268 India NIPO measures linked to these cells (December 2026 extract): 104 folded, 164 excluded. |
| `pams_screen.csv` | All 102 IEA PAMS candidates: 51 folded, 51 excluded. |

About 50 railway and metro tenders with local-content preferences are excluded (rail works, not these cells), as are semiconductor and defence measures. India's coal cells are called mature, not transition: output and new coal plants are still growing.

Rebuild: extract with `OPSI_IPS_ISO3=IND` / `OPSI_IPS_PAMS_COUNTRY="India"` and the 11-technology
`OPSI_IPS_TECHS` (see `../us_pilot/README.md`), then `python scripts/utils/ips_ind_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/ind`.
Positions: `Rscript scripts/utils/ips_assign_positions.R ind`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set ind`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set ind --tag ind`.
