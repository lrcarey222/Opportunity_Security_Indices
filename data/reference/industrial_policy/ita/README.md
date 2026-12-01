# Italy inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Italy's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 51 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 53 Italy NIPO measures linked to these cells (December 2026 extract): 31 folded, 22 excluded. |
| `pams_screen.csv` | All 88 IEA PAMS candidates: 36 folded, 52 excluded. |
| `eu_nipo_screen.csv` | All 2,278 EU-level (EUU) NIPO rows linked to these cells (December 2026 extract): 788 folded, 1490 excluded. |
| `eu_pams_screen.csv` | All 129 EU-level IEA PAMS candidates: 33 folded, 96 excluded. |

EU-level instruments (records with ids starting EU-) are screened from the EU candidates in `eu_nipo_screen.csv` and `eu_pams_screen.csv` (shared logic in `scripts/utils/ips_eu_screen.py`); EU grants count only for projects in Italy (Enel 3Sun, Futurasun). The draft law on returning to nuclear power is scored as an announcement.

Rebuild: extract with `OPSI_IPS_ISO3=ITA` / `OPSI_IPS_PAMS_COUNTRY="Italy"` (and EUU / "European Union" for the EU candidates) and the 11-technology
`OPSI_IPS_TECHS` (see `../us_pilot/README.md`), then `python scripts/utils/ips_ita_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> data/reference/industrial_policy/ita`.
Positions: `Rscript scripts/utils/ips_assign_positions.R ita`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set ita`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set ita --tag ita`.
