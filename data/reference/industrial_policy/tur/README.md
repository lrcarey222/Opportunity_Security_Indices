# Turkiye inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (1 programme added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_8set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Turkiye's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 19 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 76 Turkiye NIPO measures linked to these cells (December 2026 extract): 57 folded, 19 excluded. |
| `pams_screen.csv` | All 41 IEA PAMS candidates: 10 folded, 31 excluded. |

Project-based incentives and the HIT-30 calls carry the factory cells; YEKA auctions add manufacturing commitments; import licensing and EV duties protect assembly.

Rebuild: extract with `OPSI_IPS_ISO3=TUR` / `OPSI_IPS_PAMS_COUNTRY="Republic of Turkiye"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_tur_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/tur`.
Positions: `Rscript scripts/utils/ips_assign_positions.R tur`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set tur`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set tur --tag tur`.
