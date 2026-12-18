# US inputs: 11 headline technologies x six stages (methodology 0.8.0; policy scores not yet reviewed)

The folder keeps its `us_pilot` name (scripts/44 `--set us_pilot`). The first 18 cells (Batteries, Solar, Electric Grid)
were the NEIS-reviewed pilot; the other 48 cells and their records were added on 2026-11-25 and are drafts.

| File | What it holds |
|---|---|
| `contexts.csv` | The 66 cells (11 technologies x six stages): industrial-maturity call (of the US capability or market, not the technology), confidence, rationale, evidence ids, objectives. The 18 Batteries / Solar / Grid calls were accepted by NEIS 2026-11-25; the other 48 are drafts. |
| `records.yml` | 123 US policy records (60 from the pilot, 63 added for the other eight technologies, 7 of them oil and gas instruments that NIPO and PAMS do not log: tax preferences, SPR purchases, trade-deal purchase pledges, pipeline certificates and permitting; pilot battery-chain, permitting, RPS and transmission records also map to the new cells) (programmes or instruments), each with mappings to cells and structured evidence citing `policy_evidence.csv` ids, `adcvd_orders.csv`, GTA NIPO entry ids or statute, or IEA PAMS record ids (`pams_ids`). Unknown design features are left out. Facts from statute that are not in the repo's evidence say "verify". |
| `nipo_screen.csv` | Every US NIPO measure (counted, in force, January 2027 extract, entries to 2026-12-14) that the six-stage NIPO layer links to these cells (582): 333 folded into a programme record (`record_id`), 233 excluded with a reason (semiconductor measures linked through chip HS codes, unrelated products sharing an HS code, technologies outside the 11, pre-2017 firm-specific state packages, expired or unverified measures). |
| `pams_screen.csv` | Every in-force US IEA PAMS record tagged to the Deployment cell of one of the 11 technologies or matching a deployment-gateway keyword (296): 115 folded into records, 181 excluded with a reason (CCS, oil and gas or air permits matched by keyword, building codes, efficiency obligations, trade agreements, EVs, other technologies, and measures not in force such as the American Jobs Plan, Clean Power Plan and the expired Section 201 extension). |

Objectives follow the AIB strategic choice for the US cell (`strategic_position_tbl`, scripts/26): Secure and Partner ->
security; Preserve and Catch Up -> competitiveness and security; Accelerate and Watch -> deployment (Watch since NEIS
decision F5); not assessed -> blank.

**How the records were assembled.** NIPO itemises programmes award by award (DOE grants and loans, 48C allocations, DoD
awards, state packages, AD/CVD orders). Each programme is one record listing its NIPO entries (`nipo_ids`), with the summed
award value as `financial_value_usd` (programme-level appropriation entries excluded). Records the NIPO layer does not see
(deployment credits, grid programmes, FERC Order 1920, Section 232 polysilicon) come from the repo's evidence or statute.
No NIPO entry is scored on its own.

**Restrictions are not coverage.** A policy that works against a cell (the 2025 withdrawal of offshore wind leasing,
cost-raising trade remedies, carbon pricing on coal and gas) is recorded as a `spillovers` entry with direction negative,
or as a record with no mappings (US-WIND-FEDERAL-RESTRICTIONS). Strength measures how well the instruments in force cover
the cell's needs; it is not netted against hostile measures, so read Wind | Deployment with the spillovers beside it.

**Rebuild the screen** (needs the GTA extract and the stages NIPO tables):

```
OPSI_NIPO_PROCESSED_DIR=<stages>/data/processed OPSI_NIPO_RAW="<raw>/GTA NIPO - January 2027.xlsx" OPSI_NIPO_TITLES_OUT=<tmp>/titles.csv OPSI_IPS_TECHS="Batteries;Solar;Electric Grid;Electric Vehicles;Wind;Nuclear;Gas;Oil;Coal;Geothermal;Green Hydrogen" Rscript scripts/utils/ips_us_pilot_nipo_extract.R
python scripts/utils/ips_us_pilot_nipo_screen.py <tmp>/titles.csv data/reference/industrial_policy/us_pilot/nipo_screen.csv
```

**Rebuild the PAMS screen** (needs `policy_outputs.rds` from scripts/10):

```
OPSI_IPS_TECHS=<same list> OPSI_PAMS_POLICY_OUTPUTS=<stages>/data/processed/policy_outputs.rds OPSI_PAMS_CANDIDATES_OUT=<tmp>/pams.csv Rscript scripts/utils/ips_us_pilot_pams_extract.R
python scripts/utils/ips_us_pilot_pams_screen.py <tmp>/pams.csv data/reference/industrial_policy/us_pilot/pams_screen.csv
```

PAMS limits: stages come from keyword tagging (hence the false positives screened out), in-force status lags (2025 changes
are only partly reflected), and the US extract has no storage procurement mandates, capacity or resource-adequacy market
rules, FERC Order 1920 or Order 2023. Those Deployment gaps need a state utility-commission source.

**Score** (writes `data/processed/industrial_policy/us_pilot/` and the `/lab/policy-strength` bundle):

```
OPSI_IPS_NEED_TABLE=<stages>/data/processed/outputs/strategic_position_tbl.csv Rscript scripts/44_build_industrial_policy_strength.R --set us_pilot
```

The review sheet for experts is `data/processed/industrial_policy/us_pilot/review_template.csv`.

**Competitive position (since 0.6.0).** `contexts.csv` also carries `competitive_position`, `position_source`, `position_ratio` (mean of
`position_cp_ratio` and `position_export_ratio`, each relative to the cell leader) and `position_momentum`, written from the AIB strategic position table by
`OPSI_IPS_NEED_TABLE=<stages>/data/processed/outputs/strategic_position_tbl.csv Rscript scripts/utils/ips_assign_positions.R us_pilot`.
Set `position_source` to `analyst` to override a cell; reruns keep overrides.

**Demand base (since 0.7.0).** Producing cells carry `demand_base` (established / partial / blank) and `demand_base_rationale`: a draft call on whether buyers already exist, which reweights the global need profile (see the methodology, section 6).
