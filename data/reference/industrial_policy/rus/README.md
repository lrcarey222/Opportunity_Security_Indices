# Russia inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Russia's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 15 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 83 Russia NIPO measures linked to these cells (December 2026 extract): 51 folded, 32 excluded. |
| `pams_screen.csv` | All 15 IEA PAMS candidates: 2 folded, 13 excluded. |

Rosatom is recorded as one state-ownership record across the nuclear chain plus an export-finance record. Sanctions measures are excluded; they are not support instruments.

Rebuild: extract with `OPSI_IPS_ISO3=RUS` / `OPSI_IPS_PAMS_COUNTRY="Russian Federation"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_rus_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/rus`.
Positions: `Rscript scripts/utils/ips_assign_positions.R rus`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set rus`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set rus --tag rus`.
