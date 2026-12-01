# Germany inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Germany's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 54 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 114 Germany NIPO measures linked to these cells (December 2026 extract): 62 folded, 52 excluded. |
| `pams_screen.csv` | All 84 IEA PAMS candidates: 34 folded, 50 excluded. |
| `eu_nipo_screen.csv` | All 2,278 EU-level (EUU) NIPO rows linked to these cells (December 2026 extract): 801 folded, 1477 excluded (mostly per-member-state duplicates of trade remedies on products outside the 11 technologies, tariff suspensions, and grants to projects in other member states). |
| `eu_pams_screen.csv` | All 129 EU-level IEA PAMS candidates: 33 folded, 96 excluded. |

EU-level instruments (records with ids starting EU-) are screened from the EU candidates in `eu_nipo_screen.csv` and `eu_pams_screen.csv` (shared logic in `scripts/utils/ips_eu_screen.py`); EU grants and loans count only for the member state where the project is. Northvolt Heide is excluded (paused 2025); the nuclear phase-out is a no-mapping context record.

Rebuild: extract with `OPSI_IPS_ISO3=DEU` / `OPSI_IPS_PAMS_COUNTRY="Germany"` (and EUU / "European Union" for the EU candidates) and the 11-technology
`OPSI_IPS_TECHS` (see `../us_pilot/README.md`), then `python scripts/utils/ips_deu_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> data/reference/industrial_policy/deu`.
Positions: `Rscript scripts/utils/ips_assign_positions.R deu`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set deu`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set deu --tag deu`.
