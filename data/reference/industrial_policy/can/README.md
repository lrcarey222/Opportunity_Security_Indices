# Canada inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Canada's capability, not the technology, all low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 45 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 193 Canada NIPO measures linked to these cells (December 2026 extract): 107 folded, 86 excluded. |
| `pams_screen.csv` | All 131 IEA PAMS candidates: 52 folded, 79 excluded. |

Northvolt, Umicore's Ontario plant and Lion Electric are excluded as failed or paused; EDC finance for Canadian investors abroad is excluded as outward investment.

Rebuild the screens (extract with `OPSI_IPS_ISO3=CAN` / `OPSI_IPS_PAMS_COUNTRY=Canada` and the 11-technology `OPSI_IPS_TECHS`; see
`../us_pilot/README.md`), then `python scripts/utils/ips_can_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/can`.
Positions: `Rscript scripts/utils/ips_assign_positions.R can`. Score with `Rscript scripts/44_build_industrial_policy_strength.R --set can`;
review pack `scripts/45_build_us_pilot_review_pack.R --set can --tag can`.
