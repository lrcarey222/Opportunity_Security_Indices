# Australia inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (1 programme added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_4set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Australia's capability, not the technology, all low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 44 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 236 Australia NIPO measures linked to these cells (December 2026 extract): 127 folded, 109 excluded. |
| `pams_screen.csv` | All 130 IEA PAMS candidates: 53 folded, 77 excluded. |

Tariff Concession Orders (removing duty where no Australian substitute exists) are excluded as liberalising; old CEFC project loans are folded into one CEFC record. Nuclear power is prohibited: recorded as a no-mapping record with negative spillovers.

Rebuild the screens (extract with `OPSI_IPS_ISO3=AUS` / `OPSI_IPS_PAMS_COUNTRY=Australia` and the 11-technology `OPSI_IPS_TECHS`; see
`../us_pilot/README.md`), then `python scripts/utils/ips_aus_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/aus`.
Positions: `Rscript scripts/utils/ips_assign_positions.R aus`. Score with `Rscript scripts/44_build_industrial_policy_strength.R --set aus`;
review pack `scripts/45_build_us_pilot_review_pack.R --set aus --tag aus`.
