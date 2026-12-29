# Canada inputs: 11 headline technologies x six stages (methodology 0.9.0; reviewed 2026-12-08)

**Review status (2026-12-08): reviewed.** Every "verify" fact was checked against sources
(`fact_checks.csv`), the subsidy-value ledger was
crosswalked against the records (2 programmes added), and every maturity and competitive-position call was reviewed. NEIS accepted every
proposed change the same day; they are listed in `docs/industrial_policy_strength_decision_sheet_4set.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

**Corrections (2026-12-28): not yet reviewed.** The changes of that date were checked at source by AI agents, not by a researcher.

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Canada's capability, not the technology, all low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 49 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`), and 46 records corrected or annotated 2026-12-28 (AI source checks; `docs/industrial_policy_strength_can_corrections.md`). |
| `nipo_screen.csv` | All 190 Canada NIPO measures linked to these cells (January 2027 extract): 106 folded, 84 excluded. |
| `pams_screen.csv` | All 131 IEA PAMS candidates: 52 folded, 79 excluded. |

Northvolt, Umicore's Ontario plant and Lion Electric are excluded as failed or paused; EDC finance for Canadian investors abroad is excluded as outward investment.

Rebuild the screens (extract with `OPSI_IPS_ISO3=CAN` / `OPSI_IPS_PAMS_COUNTRY=Canada` and the 11-technology `OPSI_IPS_TECHS`; see
`../us_pilot/README.md`), then `python scripts/utils/ips_can_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/can`.
Positions: `Rscript scripts/utils/ips_assign_positions.R can`. Score with `Rscript scripts/44_build_industrial_policy_strength.R --set can`;
review pack `scripts/45_build_us_pilot_review_pack.R --set can --tag can`.
