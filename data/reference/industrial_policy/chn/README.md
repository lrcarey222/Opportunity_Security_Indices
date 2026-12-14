# China inputs: 11 headline technologies x six stages (methodology 0.8.0; draft, unreviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of China's capability, low confidence), rationale, objectives from the AIB strategic choice, competitive position (derived) and demand base (producing stages). |
| `records.yml` | 30 policy records from GTA NIPO, IEA PAMS and statute, generated from compact definitions; "verify" marks facts not in the repo's evidence. |
| `nipo_screen.csv` | All 458 China NIPO measures linked to these cells (December 2026 extract): 256 folded, 202 excluded. |
| `pams_screen.csv` | All 127 IEA PAMS candidates: 53 folded, 74 excluded. |

308 of the 425 NIPO entries are annual government grants disclosed by listed companies; they are grouped into eight sector records by company (title regexes in the screen) and firms outside these cells (appliances, semiconductors, steel structures) are excluded. These grants understate China's support: land, cheap credit, local-government equity and procurement are largely unrecorded, so a statute-level policy-bank credit record is added.

Rebuild: extract with `OPSI_IPS_ISO3=CHN` / `OPSI_IPS_PAMS_COUNTRY="People's Republic of China"` and the 11-technology `OPSI_IPS_TECHS` (see
`../us_pilot/README.md`), then `python scripts/utils/ips_chn_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/chn`.
Positions: `Rscript scripts/utils/ips_assign_positions.R chn`. Score: `Rscript scripts/44_build_industrial_policy_strength.R --set chn`;
review pack: `scripts/45_build_us_pilot_review_pack.R --set chn --tag chn`.
