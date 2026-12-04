# South Africa inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of South Africa's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 15 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 40 South Africa NIPO measures linked to these cells (December 2026 extract): 28 folded, 12 excluded. |
| `pams_screen.csv` | All 34 IEA PAMS candidates: 5 folded, 29 excluded. |

REIPPPP and BESIPPPP carry Deployment; Eskom debt relief is recorded as support for the coal-heavy utility.

Rebuild: extract with `OPSI_IPS_ISO3=ZAF` / `OPSI_IPS_PAMS_COUNTRY="South Africa"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_zaf_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/zaf`.
Positions: `Rscript scripts/utils/ips_assign_positions.R zaf`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set zaf`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set zaf --tag zaf`.
