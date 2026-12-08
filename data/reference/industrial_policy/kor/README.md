# Korea inputs: 11 headline technologies x six stages (methodology 0.9.0; analyst-reviewed 2026-12-08, awaiting NEIS)

**Review status (2026-12-08): analyst-reviewed, awaiting NEIS.** The first sets taken beyond the US pilot. Every "verify"
fact was checked against sources (`fact_checks.csv`: claim, verdict, source and date per row; no "verify" flags remain),
the subsidy-value ledger was crosswalked against the records, and every maturity, competitive-position and demand-base
call was reviewed. Proposed changes are applied and listed for NEIS sign-off in
`docs/industrial_policy_strength_decision_sheet_jpn_kor.md` (cells overridden there carry `position_source = analyst` and the
item number in `context_note`).

| File | What it holds |
|---|---|
| `contexts.csv` | 66 cells: maturity call (of Korea's capability, not the technology), confidence, rationale, objectives from the AIB strategic choice (`strategic_position_tbl`). Where Korea has no domestic production (minerals, oil, gas, coal), the capability is overseas equity and offtake and is called mature. |
| `records.yml` | 37 policy records from GTA NIPO, IEA PAMS and statute (4 added 2026-11-26 after the competitiveness-gap review). |
| `nipo_screen.csv` | All 80 Korea NIPO measures linked to these cells (December 2026 extract): 30 folded, 50 excluded (finance for plants abroad including the 2025 US investment fund, semiconductors, general tariff changes). |
| `pams_screen.csv` | All 83 IEA PAMS candidates: 33 folded, 50 excluded (strategies, FTAs, efficiency measures, ended programmes). |

Rebuild the screens (extract with `OPSI_IPS_ISO3=KOR` / `OPSI_IPS_PAMS_COUNTRY=Korea` and the 11-technology `OPSI_IPS_TECHS`; see
`../us_pilot/README.md`), then `python scripts/utils/ips_kor_screen.py <nipo.csv> <pams.csv> data/reference/industrial_policy/kor`.
Score with `Rscript scripts/44_build_industrial_policy_strength.R --set kor`; review pack `scripts/45_build_us_pilot_review_pack.R --set kor --tag kor`.

Coverage is still thinner than the US set (123 records), so cross-country comparisons are not yet like for like.

**Competitive position (since 0.6.0).** `contexts.csv` also carries `competitive_position`, `position_source`, `position_ratio` (mean of
`position_cp_ratio` and `position_export_ratio`, each relative to the cell leader) and `position_momentum`, written from the AIB strategic position table by
`OPSI_IPS_NEED_TABLE=<stages>/data/processed/outputs/strategic_position_tbl.csv Rscript scripts/utils/ips_assign_positions.R kor`.
Set `position_source` to `analyst` to override a cell; reruns keep overrides.

**Demand base (since 0.7.0).** Producing cells carry `demand_base` (established / partial / blank) and `demand_base_rationale`: a draft call on whether buyers already exist, which reweights the global need profile (see the methodology, section 6).
