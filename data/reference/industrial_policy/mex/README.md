# Mexico inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Mexico's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 10 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 31 Mexico NIPO measures linked to these cells (December 2026 extract): 17 folded, 14 excluded. |
| `pams_screen.csv` | All 74 IEA PAMS candidates: 13 folded, 61 excluded. |

Most IEA PAMS candidates predate the 2013 and 2025 electricity reforms and are excluded as superseded; the 2025 electricity law restores CFE dominance, so private renewables score low.

Rebuild: extract with `OPSI_IPS_ISO3=MEX` / `OPSI_IPS_PAMS_COUNTRY="Mexico"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_mex_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/mex`.
Positions: `Rscript scripts/utils/ips_assign_positions.R mex`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set mex`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set mex --tag mex`.
