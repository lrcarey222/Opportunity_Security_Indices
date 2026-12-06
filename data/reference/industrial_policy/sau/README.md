# Saudi Arabia inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Saudi Arabia's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 15 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 21 Saudi Arabia NIPO measures linked to these cells (December 2026 extract): 16 folded, 5 excluded. |
| `pams_screen.csv` | All 6 IEA PAMS candidates: 3 folded, 3 excluded. |

Only six PAMS candidates exist; most records come from statute and PIF announcements (many marked verify). Manara Minerals (mining assets abroad) is excluded.

Rebuild: extract with `OPSI_IPS_ISO3=SAU` / `OPSI_IPS_PAMS_COUNTRY="Saudi Arabia"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_sau_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/sau`.
Positions: `Rscript scripts/utils/ips_assign_positions.R sau`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set sau`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set sau --tag sau`.
