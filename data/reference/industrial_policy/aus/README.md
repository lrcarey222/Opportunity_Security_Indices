# Australia inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Australia's capability, not the technology, all low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 42 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 236 Australia NIPO measures linked to these cells (December 2026 extract): 127 folded, 109 excluded. |
| `pams_screen.csv` | All 130 IEA PAMS candidates: 53 folded, 77 excluded. |

Tariff Concession Orders (removing duty where no Australian substitute exists) are excluded as liberalising; old CEFC project loans are folded into one CEFC record. Nuclear power is prohibited: recorded as a no-mapping record with negative spillovers.

Rebuild the screens (extract with `OPSI_IPS_ISO3=AUS` / `OPSI_IPS_PAMS_COUNTRY=Australia` and the 11-technology `OPSI_IPS_TECHS`; see
`../us_pilot/README.md`), then `python scripts/utils/ips_aus_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/aus`.
Positions: `Rscript scripts/utils/ips_assign_positions.R aus`. Score with `Rscript scripts/44_build_industrial_policy_strength.R --set aus`;
review pack `scripts/45_build_us_pilot_review_pack.R --set aus --tag aus`.
