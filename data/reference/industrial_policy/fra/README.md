# France inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** Every "verify" fact was checked against sources
(`fact_checks.csv`; the shared EU-* records were checked once for Germany, France and Italy), the subsidy-value ledger was
crosswalked against the records (1 programme added), and every maturity and competitive-position call was reviewed. Proposed changes
are applied and listed for NEIS sign-off in `docs/industrial_policy_strength_decision_sheet_eu3.md` (cells overridden there
carry `position_source = analyst` and the item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of France's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 53 policy records from GTA NIPO, IEA PAMS, statute and the subsidy-value ledger; facts source-checked 2026-12-08 (`fact_checks.csv`). |
| `nipo_screen.csv` | All 35 France NIPO measures linked to these cells (December 2026 extract): 26 folded, 9 excluded. |
| `pams_screen.csv` | All 84 IEA PAMS candidates: 32 folded, 52 excluded. |
| `eu_nipo_screen.csv` | All 2,278 EU-level (EUU) NIPO rows linked to these cells (December 2026 extract): 801 folded, 1477 excluded (mostly per-member-state duplicates of trade remedies on products outside the 11 technologies, tariff suspensions, and grants to projects in other member states). |
| `eu_pams_screen.csv` | All 129 EU-level IEA PAMS candidates: 33 folded, 96 excluded. |

EU-level instruments (records with ids starting EU-) are screened from the EU candidates in `eu_nipo_screen.csv` and `eu_pams_screen.csv` (shared logic in `scripts/utils/ips_eu_screen.py`); EU grants and loans count only for the member state where the project is.

Rebuild: extract with `OPSI_IPS_ISO3=FRA` / `OPSI_IPS_PAMS_COUNTRY="France"` (and EUU / "European Union" for the EU candidates) and the 11-technology
`OPSI_IPS_TECHS` (see `../us_pilot/README.md`), then `python scripts/utils/ips_fra_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> data/reference/industrial_policy/fra`.
Positions: `Rscript scripts/utils/ips_assign_positions.R fra`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set fra`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set fra --tag fra`.
