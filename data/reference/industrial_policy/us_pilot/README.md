# US pilot inputs (methodology 0.3.0; policy scores not yet reviewed)

| File | What it holds |
|---|---|
| `contexts.csv` | The 18 Batteries / Solar / Electric Grid x six-stage cells: industrial-maturity call (of the US capability or market, not the technology), confidence, rationale, evidence ids, objectives. Accepted by NEIS 2026-11-25. |
| `records.yml` | 43 US policy records (programmes or instruments), each with mappings to cells and structured evidence citing `policy_evidence.csv` ids, `adcvd_orders.csv`, GTA NIPO entry ids or statute. Unknown design features are left out. Facts from statute that are not in the repo's evidence say "verify". |
| `nipo_screen.csv` | Every US NIPO measure (counted, in force, Oct 2026 extract) that the six-stage NIPO layer links to these cells: 176 folded into a programme record (`record_id`), 150 excluded with a reason (semiconductor measures linked through chip HS codes, unrelated products sharing an HS code, other technologies, expired or unverified measures). |

Objectives follow the AIB strategic choice for the US cell (`strategic_position_tbl`, scripts/26): Secure and Partner ->
security; Preserve and Catch Up -> competitiveness and security; Accelerate and Watch -> deployment (Watch since NEIS
decision F5); not assessed -> blank.

**How the records were assembled.** NIPO itemises programmes award by award (DOE grants and loans, 48C allocations, DoD
awards, state packages, AD/CVD orders). Each programme is one record listing its NIPO entries (`nipo_ids`), with the summed
award value as `financial_value_usd` (programme-level appropriation entries excluded). Records the NIPO layer does not see
(deployment credits, grid programmes, FERC Order 1920, Section 232 polysilicon) come from the repo's evidence or statute.
No NIPO entry is scored on its own.

**Rebuild the screen** (needs the GTA extract and the stages NIPO tables):

```
OPSI_NIPO_PROCESSED_DIR=<stages>/data/processed OPSI_NIPO_RAW="<raw>/GTA NIPO - October 2026.xlsx" OPSI_NIPO_TITLES_OUT=<tmp>/titles.csv Rscript scripts/utils/ips_us_pilot_nipo_extract.R
python scripts/utils/ips_us_pilot_nipo_screen.py <tmp>/titles.csv data/reference/industrial_policy/us_pilot/nipo_screen.csv
```

**Score** (writes `data/processed/industrial_policy/us_pilot/` and the `/lab/policy-strength` bundle):

```
OPSI_IPS_NEED_TABLE=<stages>/data/processed/outputs/strategic_position_tbl.csv Rscript scripts/44_build_industrial_policy_strength.R --set us_pilot
```

The review sheet for experts is `data/processed/industrial_policy/us_pilot/review_template.csv`.
