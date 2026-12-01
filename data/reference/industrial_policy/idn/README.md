# Indonesia inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Indonesia's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 16 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 45 Indonesia NIPO measures linked to these cells (December 2026 extract): 27 folded, 18 excluded. |
| `pams_screen.csv` | All 44 IEA PAMS candidates: 18 folded, 26 excluded. |

Mineral export bans and smelter tax holidays drive the battery and grid refining cells; the carbon-pricing record is intensity-based and weak.

Rebuild: extract with `OPSI_IPS_ISO3=IDN` / `OPSI_IPS_PAMS_COUNTRY="Indonesia"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_idn_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/idn`.
Positions: `Rscript scripts/utils/ips_assign_positions.R idn`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set idn`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set idn --tag idn`.
