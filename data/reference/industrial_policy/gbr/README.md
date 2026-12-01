# United Kingdom inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of United Kingdom's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 27 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 114 United Kingdom NIPO measures linked to these cells (December 2026 extract): 53 folded, 61 excluded. |
| `pams_screen.csv` | All 91 IEA PAMS candidates: 33 folded, 58 excluded. |

Biomethane awards (Green Gas Support Scheme) are excluded as renewable gas; Britishvolt is excluded (administration 2023). The end of coal power is a no-mapping context record.

Rebuild: extract with `OPSI_IPS_ISO3=GBR` / `OPSI_IPS_PAMS_COUNTRY="United Kingdom"` and the 11-technology
`OPSI_IPS_TECHS` (see `../us_pilot/README.md`), then `python scripts/utils/ips_gbr_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/gbr`.
Positions: `Rscript scripts/utils/ips_assign_positions.R gbr`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set gbr`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set gbr --tag gbr`.
